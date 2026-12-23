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
# Ensembles use existing OOB predictions instead of reconstructing trees.
# Independent reference calculations for the same OOB-eligible cases.
check_binary_ensemble <- function(model, data, output) {
  pred <- model$predictions
  keep <- !is.na(pred)
  expected <- mean((data$passed[keep] - pred[keep])^2)
  baseline <- mean((data$passed[keep] - mean(data$passed))^2)
  close_to(read_stat(output, "Empty model Brier:"), baseline)
  close_to(read_stat(output, "OOB Brier:"), expected)
  close_to(read_stat(output, "OOB PRE:"), 1 - expected / baseline)
  close_to(expected, model$prediction.error)
  stopifnot(any(grepl("Individual tree structures are not shown.", output,
                      fixed = TRUE)),
            !any(grepl("Terminal nodes:", output, fixed = TRUE)))
}

# With very few trees, some learners may lack OOB predictions entirely.
two_tree_output <- capture.output(supertree(forest, data = dat, digits = 6))
check_binary_ensemble(forest, dat, two_tree_output)
stopifnot(any(grepl("BAGGED TREES: passed ~ study_hours", two_tree_output,
                    fixed = TRUE)))

# Bagging and random forests for numeric binary outcomes.
bagged <- ranger::ranger(passed ~ study_hours + prior_gpa, data = dat,
                         num.trees = 100, mtry = 2, seed = 32)
random_forest <- ranger::ranger(passed ~ study_hours + prior_gpa, data = dat,
                                num.trees = 100, mtry = 1, seed = 32)
for (m in list(bagged, random_forest)) {
  ensemble_output <- capture.output(supertree(m, digits = 6))
  check_binary_ensemble(m, dat, ensemble_output)
  stopifnot(identical(ensemble_output,
                      capture.output(supertree(m, digits = 6, data = dat))))
}
stopifnot(any(grepl("RANDOM FOREST: passed ~ study_hours + prior_gpa",
                    capture.output(supertree(random_forest)), fixed = TRUE)))
stopifnot(any(grepl("depth argument applies only",
                    capture.output(supertree(random_forest, depth = 1)),
                    fixed = TRUE)))

# Probability forests with three levels, deliberately using a nonalphabetic
# factor level order. The independent reference calculation below loops over
# real categories rather than relying on the implementation's indicator matrix.
categorical_data <- dat
categorical_data$grade_outcome <- factor(
  with(dat, ifelse(passed == 0, "Fail",
                   ifelse(student <= 6, "A", "Pass (not A)"))),
  levels = c("Pass (not A)", "Fail", "A")
)
probability_model <- ranger::ranger(
  grade_outcome ~ study_hours + prior_gpa, data = categorical_data,
  probability = TRUE, num.trees = 100, mtry = 1, seed = 32
)
check_multicategory <- function(model, data, output) {
  p <- model$predictions
  y <- as.character(data$grade_outcome)
  keep <- complete.cases(p)
  expected <- mean(vapply(which(keep), function(i) {
    sum(vapply(colnames(p), function(k) {
      (as.integer(y[i] == k) - p[i, k])^2
    }, numeric(1)))
  }, numeric(1)))
  baseline <- mean(vapply(which(keep), function(i) {
    sum(vapply(colnames(p), function(k) {
      (as.integer(y[i] == k) - mean(y == k))^2
    }, numeric(1)))
  }, numeric(1)))
  close_to(read_stat(output, "Empty model Brier:"), baseline)
  close_to(read_stat(output, "OOB Brier:"), expected)
  close_to(read_stat(output, "OOB PRE:"), 1 - expected / baseline)
  stopifnot(any(grepl("across all outcome categories", output, fixed = TRUE)))
}
p_output <- capture.output(supertree(probability_model, digits = 6))
check_multicategory(probability_model, categorical_data, p_output)

# Ensemble summaries default to three places; single-tree displays retain
# two, and callers can still explicitly choose a different precision.
stopifnot(
  identical(capture.output(supertree(rp)),
            capture.output(supertree(rp, digits = 2))),
  identical(capture.output(supertree(rg)),
            capture.output(supertree(rg, digits = 2))),
  identical(capture.output(supertree(bagged)),
            capture.output(supertree(bagged, digits = 3))),
  identical(capture.output(supertree(probability_model)),
            capture.output(supertree(probability_model, digits = 3))),
  !identical(capture.output(supertree(probability_model)),
             capture.output(supertree(probability_model, digits = 2)))
)


# Notebook packages can mask base R arithmetic helpers. Source the
# function into an environment that simulates the incompatible outer()
# seen in CourseKata, and verify the summary is unaffected.
masked_env <- new.env(parent = globalenv())
masked_env$outer <- function(x, y) stop("Masked outer() must not be called")
for (name in c("mean", "rowSums", "colMeans", "sweep")) {
  masked_env[[name]] <- function(...) stop("Masked arithmetic helper must not be called")
}
sys.source("supertree.R", envir = masked_env)
stopifnot(identical(p_output, capture.output(
  masked_env$supertree(probability_model, digits = 6))))
stopifnot(abs(read_stat(p_output, "OOB Brier:") -
              probability_model$prediction.error) > 1e-5)
stopifnot(identical(p_output, capture.output(
  supertree(probability_model, data = categorical_data, digits = 6))))
# Correct label matching even if either the factor level order or
# the order of the prediction columns changes.
reordered <- probability_model
reordered$predictions <- reordered$predictions[, c(3, 1, 2), drop = FALSE]
relevelled <- categorical_data
relevelled$grade_outcome <- factor(as.character(relevelled$grade_outcome))
stopifnot(identical(p_output, capture.output(
  supertree(reordered, data = relevelled, digits = 6))))

# Missing OOB predictions must not be replaced by in-sample predictions.
partial <- probability_model
partial$predictions[1:5, ] <- NA_real_
partial_output <- capture.output(
  supertree(partial, data = categorical_data, digits = 6))
check_multicategory(partial, categorical_data, partial_output)
stopifnot(any(grepl("OOB observations: 75 of 80", partial_output, fixed = TRUE)))
no_oob <- probability_model
no_oob$predictions[,] <- NA_real_
no_oob_output <- capture.output(supertree(no_oob, data = categorical_data))
stopifnot(any(grepl("No OOB predictions are available", no_oob_output,
                    fixed = TRUE)),
          any(grepl("OOB Brier:.*Unavailable", no_oob_output)),
          any(grepl("OOB PRE:.*Unavailable", no_oob_output)))
disabled <- ranger::ranger(
  passed ~ study_hours, data = dat, num.trees = 10,
  oob.error = FALSE, seed = 32
)
stopifnot(any(grepl("No OOB predictions are available",
                    capture.output(supertree(disabled)), fixed = TRUE)))

# Two-class probability forest uses a single-indicator Brier score,
# not a sum that would double the earlier notebooks' Brier values.
binary_probability_data <- dat
binary_probability_data$passed_factor <- factor(
  ifelse(dat$passed == 1, "yes", "no")
)
binary_probability_model <- ranger::ranger(
  passed_factor ~ study_hours + prior_gpa, data = binary_probability_data,
  probability = TRUE, num.trees = 100, seed = 32
)
bp_output <- capture.output(supertree(binary_probability_model, digits = 6))
bp_pred <- binary_probability_model$predictions[, "yes"]
bp_keep <- !is.na(bp_pred)
bp_expected <- mean((dat$passed[bp_keep] - bp_pred[bp_keep])^2)
bp_baseline <- mean((dat$passed[bp_keep] - mean(dat$passed))^2)
close_to(read_stat(bp_output, "OOB Brier:"), bp_expected)
close_to(read_stat(bp_output, "Empty model Brier:"), bp_baseline)
close_to(read_stat(bp_output, "OOB PRE:"), 1 - bp_expected / bp_baseline)
close_to(bp_expected, binary_probability_model$prediction.error)

# The same general calculation must work with more than three categories.
four_class_data <- categorical_data
four_class_data$grade_outcome <- factor(ifelse(
  four_class_data$grade_outcome == "Fail" & four_class_data$student %% 2 == 0,
  "Withdraw", as.character(four_class_data$grade_outcome)))
four_class_model <- ranger::ranger(
  grade_outcome ~ study_hours + prior_gpa, data = four_class_data,
  probability = TRUE, num.trees = 100, seed = 32
)
check_multicategory(four_class_model, four_class_data,
                    capture.output(supertree(four_class_model, digits = 6)))

# Invalid training data and malformed probability predictions fail clearly.
expect_error(supertree(probability_model, data = categorical_data[-1, ]),
             "original training data")
wrong_categories <- categorical_data
wrong_categories$grade_outcome <- as.character(wrong_categories$grade_outcome)
wrong_categories$grade_outcome[1] <- "Unknown"
expect_error(supertree(probability_model, data = wrong_categories),
             "outcome categories")
bad_probability <- probability_model
bad_probability$predictions[1, 1] <- NA_real_
expect_error(supertree(bad_probability, data = categorical_data),
             "missing categories")
bad_probability <- probability_model
bad_probability$predictions[1, ] <- 2
expect_error(supertree(bad_probability, data = categorical_data),
             "valid category probabilities")
classification_model <- ranger::ranger(
  grade_outcome ~ study_hours, data = categorical_data,
  num.trees = 10, seed = 32
)
expect_error(supertree(classification_model), "probability = TRUE")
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

# Optional integration checks against the actual notebook data.
# Set COLLEGE_SUCCESS_CSV to a local copy of data/college_success.csv
# from jimstigler/categorical-outcome-notebooks before running this script.
csv <- Sys.getenv("COLLEGE_SUCCESS_CSV")
if (nzchar(csv)) {
  college_success <- read.csv(csv)
  college_success$grade_outcome <- factor(college_success$grade_outcome,
                                         levels = c("Fail", "Pass (not A)", "A"))
  stopifnot(nrow(college_success) == 400)
  # Notebook 5's unbagged, full-data two-predictor tree.
  tree_model <- suppressWarnings(ranger::ranger(
    passed ~ study_hours + prior_gpa, data = college_success,
    num.trees = 1, mtry = 2, replace = FALSE, sample.fraction = 1,
    max.depth = 2, seed = 42
  ))
  tree_output <- capture.output(supertree(tree_model, digits = 6))
  actual <- college_success$passed
  expected_sse <- sum((actual - predict(tree_model, data = college_success)$predictions)^2)
  expected_sst <- sum((actual - mean(actual))^2)
  close_to(read_stat(tree_output, "SSE:"), expected_sse)
  close_to(read_stat(tree_output, "SST:"), expected_sst)
  close_to(read_stat(tree_output, "PRE:"), 1 - expected_sse / expected_sst)
  # Notebook 4b final bagged model and Notebook 5 comparisons.
  bagged_one <- ranger::ranger(
    passed ~ study_hours, data = college_success, num.trees = 500,
    mtry = 1, min.node.size = 30, seed = 32
  )
  bagged_two <- ranger::ranger(
    passed ~ study_hours + prior_gpa, data = college_success, num.trees = 500,
    mtry = 2, min.node.size = 30, seed = 32
  )
  forest_two <- ranger::ranger(
    passed ~ study_hours + prior_gpa, data = college_success, num.trees = 500,
    mtry = 1, min.node.size = 30, seed = 32
  )
  for (m in list(bagged_one, bagged_two, forest_two)) {
    check_binary_ensemble(m, college_success,
                          capture.output(supertree(m, digits = 6)))
  }
  # Notebook 4b's initial training/test split, if rsample is installed.
  if (requireNamespace("rsample", quietly = TRUE)) {
    set.seed(157)
    college_split <- rsample::initial_split(
      college_success, prop = .75, strata = passed
    )
    training_data <- rsample::training(college_split)
    bagged_model <- ranger::ranger(
      passed ~ study_hours, data = training_data, num.trees = 500,
      min.node.size = 30, seed = 32
    )
    check_binary_ensemble(bagged_model, training_data,
                          capture.output(supertree(bagged_model, digits = 6)))
  }
  # Notebook 6: compare to direct three-indicator squared-error calculations.
  for (predictors in list(
    grade_outcome ~ study_hours,
    grade_outcome ~ study_hours + prior_gpa
  )) {
    if (length(all.vars(predictors)) == 2) {
      grade_model <- ranger::ranger(
        grade_outcome ~ study_hours, data = college_success,
        probability = TRUE, num.trees = 500, mtry = 1,
        min.node.size = 30, seed = 32
      )
    } else {
      grade_model <- ranger::ranger(
        grade_outcome ~ study_hours + prior_gpa, data = college_success,
        probability = TRUE, num.trees = 500, mtry = 1,
        min.node.size = 30, seed = 32
      )
    }
    grade_output <- capture.output(supertree(grade_model, digits = 6))
    check_multicategory(grade_model, college_success, grade_output)
    actual <- college_success$grade_outcome
    p <- grade_model$predictions
    notebook_error <- mean(
      ((actual == "Fail") - p[, "Fail"])^2 +
      ((actual == "Pass (not A)") - p[, "Pass (not A)"])^2 +
      ((actual == "A") - p[, "A"])^2
    )
    close_to(read_stat(grade_output, "OOB Brier:"), notebook_error)
  }
  cat("College-success notebook integration checks passed.\n")
}

cat("supertree tests passed.\n")
