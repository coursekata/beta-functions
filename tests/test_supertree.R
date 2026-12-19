# Run from the repository root:
# Rscript tests/test_supertree.R
# Requires the rpart and ranger packages.

source("supertree.R")
stopifnot(requireNamespace("rpart", quietly = TRUE),
          requireNamespace("ranger", quietly = TRUE))

# Four groups with different 0/1 outcome proportions, with quantitative
# predictors and a known two-level partition.
dat <- expand.grid(study_hours = c(4, 12), prior_gpa = c(2, 4),
                   student = seq_len(20))
dat$passed <- with(dat, as.integer(student <=
  ifelse(study_hours == 4, ifelse(prior_gpa == 2, 2, 8),
         ifelse(prior_gpa == 2, 12, 18))))

read_stat <- function(output, label) {
  line <- grep(paste0("^[[:space:]]*", label), output, value = TRUE)
  stopifnot(length(line) == 1)
  as.numeric(trimws(sub(paste0("^[[:space:]]*", label), "", line)))
}
close_to <- function(a, b) stopifnot(abs(a - b) < 1e-5)
expect_error <- function(expr, message) {
  result <- tryCatch(force(expr), error = function(e) e)
  stopifnot(inherits(result, "error"),
            grepl(message, conditionMessage(result), fixed = TRUE))
}

# rpart retains its original display, argument order, and model statistics.
rp <- rpart::rpart(passed ~ study_hours + prior_gpa, data = dat,
                   method = "anova",
                   control = rpart::rpart.control(cp = 0, maxdepth = 2))
rp_output <- capture.output(supertree(rp, Inf, 6))
stopifnot(any(grepl("DECISION TREE: passed ~ study_hours + prior_gpa",
                   rp_output, fixed = TRUE)))
close_to(read_stat(rp_output, "SSE:"),
         sum((dat$passed - predict(rp, newdata = dat))^2))
close_to(read_stat(rp_output, "SST:"), rp$frame$dev[1])
close_to(read_stat(rp_output, "Terminal nodes:"),
         sum(rp$frame$var == "<leaf>"))
rp_shallow <- capture.output(supertree(rp, 1, 6))
close_to(read_stat(rp_shallow, "Terminal nodes:"), 2)
stopifnot(identical(capture.output(supertree(rp)),
                    capture.output(supertree(rp, data = dat))))

# Full-data ranger tree with two quantitative predictors.
rg <- suppressWarnings(ranger::ranger(
  passed ~ study_hours + prior_gpa, data = dat,
  num.trees = 1, mtry = 2, replace = FALSE, sample.fraction = 1,
  max.depth = 2, seed = 42, keep.inbag = TRUE
))
output <- capture.output(supertree(rg, digits = 6))
stopifnot(identical(output, capture.output(supertree(rg, data = dat, digits = 6))))
info <- ranger::treeInfo(rg)
sse <- sum((dat$passed - predict(rg, data = dat)$predictions)^2)
sst <- sum((dat$passed - mean(dat$passed))^2)
stopifnot(any(grepl(" <= ", output, fixed = TRUE)),
          any(grepl("n = 80", output, fixed = TRUE)),
          sum(grepl("  *", output, fixed = TRUE)) == sum(info$terminal))
close_to(read_stat(output, "Terminal nodes:"), sum(info$terminal))
close_to(read_stat(output, "SST:"), sst)
close_to(read_stat(output, "SSE:"), sse)
close_to(read_stat(output, "Brier:"), sse / nrow(dat))
close_to(read_stat(output, "PRE:"), 1 - sse / sst)

# At depth 1, calculate statistics independently from the root split.
left <- dat[[info$splitvarName[1]]] <= info$splitval[1]
shallow_sse <- sum((dat$passed - ave(dat$passed, left))^2)
shallow <- capture.output(supertree(rg, depth = 1, digits = 6))
stopifnot(identical(shallow, capture.output(supertree(rg, depth = 1, digits = 6, data = dat))))
close_to(read_stat(shallow, "Terminal nodes:"), 2)
close_to(read_stat(shallow, "SSE:"), shallow_sse)
close_to(read_stat(shallow, "PRE:"), 1 - shallow_sse / sst)

# A tree that never splits still displays the empty-model statistics.
stump <- suppressWarnings(ranger::ranger(
  passed ~ study_hours + prior_gpa, data = dat,
  num.trees = 1, replace = FALSE, sample.fraction = 1,
  min.node.size = nrow(dat) + 1, seed = 42
))
root <- capture.output(supertree(stump, data = dat, digits = 6))
close_to(read_stat(root, "Terminal nodes:"), 1)
close_to(read_stat(root, "SSE:"), sst)
close_to(read_stat(root, "PRE:"), 0)

# Omitting either of the full-sample arguments is an error, not a silent
# calculation from the wrong set of observations.
boot <- suppressWarnings(ranger::ranger(
  passed ~ study_hours, data = dat, num.trees = 1, seed = 42
))
subsample <- suppressWarnings(ranger::ranger(
  passed ~ study_hours, data = dat, num.trees = 1, replace = FALSE, seed = 42
))
replacement <- suppressWarnings(ranger::ranger(
  passed ~ study_hours, data = dat, num.trees = 1, sample.fraction = 1, seed = 42
))
for (m in list(boot, subsample, replacement)) {
  expect_error(supertree(m, data = dat), "replace = FALSE, sample.fraction = 1")
}
forest <- suppressWarnings(ranger::ranger(
  passed ~ study_hours, data = dat, num.trees = 2, seed = 42
))
expect_error(supertree(forest, data = dat), "num.trees = 1")
# Data lookup uses the caller's environment, not just the global one.
local({
  local_training <- dat
  local_model <- suppressWarnings(ranger::ranger(
    passed ~ study_hours + prior_gpa, data = local_training,
    num.trees = 1, mtry = 2, replace = FALSE, sample.fraction = 1,
    max.depth = 2, seed = 42
  ))
  local_output <- capture.output(supertree(local_model))
  stopifnot(identical(local_output,
                      capture.output(supertree(local_model, data = local_training))))
  rm(local_training)
  expect_error(supertree(local_model), "original training data")
  stopifnot(identical(local_output,
                      capture.output(supertree(local_model, data = dat))))
})

# Do not repeat arbitrary expressions from a stored model call.
expression_model <- suppressWarnings(ranger::ranger(
  passed ~ study_hours + prior_gpa, data = dat[, ],
  num.trees = 1, mtry = 2, replace = FALSE, sample.fraction = 1,
  max.depth = 2, seed = 42
))
expect_error(supertree(expression_model), "original training data")
stopifnot(identical(output,
                    capture.output(supertree(expression_model, data = dat, digits = 6))))
expect_error(supertree(rg, data = dat[-1, ]), "original training data")
changed <- dat
changed$passed <- 1L - changed$passed
expect_error(supertree(rg, data = changed), "do not match")
local({
  original_data <- dat
  dat <- changed
  expect_error(supertree(rg), "do not match")
  # Explicit data overrides the now-changed named object.
  stopifnot(identical(output, capture.output(supertree(rg, digits = 6,
                                                       data = original_data))))
})
missing <- dat
missing$study_hours[1] <- NA_real_
expect_error(supertree(rg, data = missing), "no missing or infinite values")
categorical <- dat
categorical$prior_gpa <- factor(categorical$prior_gpa)
factor_tree <- suppressWarnings(ranger::ranger(
  passed ~ study_hours + prior_gpa, data = categorical,
  num.trees = 1, replace = FALSE, sample.fraction = 1, seed = 42
))
expect_error(supertree(factor_tree, data = categorical), "quantitative ranger predictors")

cat("supertree tests passed.\n")
