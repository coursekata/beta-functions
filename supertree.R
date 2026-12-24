# supertree()
#
# Display a single rpart regression tree or ranger regression/probability
# tree, or summarize a ranger tree ensemble, in a format
# designed to make the connection between decision trees and
# DATA = MODEL + ERROR explicit.
#
# supertree() does NOT fit a decision tree. Fit the model first with
# rpart() or ranger(), then pass the fitted model to supertree().
#
# Example:
#
#   tree_model <- rpart(
#     passed ~ study_hours,
#     data = college_success
#   )
#
#   supertree(tree_model)
#
# For ranger, fit one tree using the entire dataset:
#
#   tree_model <- ranger::ranger(
#     passed ~ study_hours + prior_gpa,
#     data = college_success,
#     num.trees = 1, mtry = 2,
#     replace = FALSE, sample.fraction = 1
#   )
#   supertree(tree_model)
#
# For a bagged model or random forest:
#
#   supertree(forest_model)
#
# The ensemble summary uses the stored OOB predictions to calculate
# empty-model Brier, OOB Brier, and OOB PRE. Multicategory probability
# forests use all category residuals; binary outcomes retain the
# single-indicator convention. No individual tree is displayed.
#
# The original training data are looked up by name from the model call.
# If unavailable, supply them explicitly: supertree(tree_model, data = college_success).
#
# For a numeric 0/1 outcome, p-hat is the mean of the outcome in each
# terminal node. For a ranger probability tree, each category receives
# its own predicted probability (the proportion in the node).
# SSE sums squared residuals within each displayed terminal node.
# Multicategory Brier sums the squared residuals across all categories;
# for two categories we retain the single-indicator binary convention.
#
# The MODEL summary reports:
#
#   - the number of terminal nodes
#   - SST, the error from the empty model
#   - SSE, the error from the tree model
#   - Brier, the mean squared prediction error (SSE / n)
#   - PRE, the proportional reduction in error from SST to SSE
#
# The optional `depth` argument can be used to examine only the first
# levels of a larger tree:
#
#   supertree(tree_model, depth = 1)
#   supertree(tree_model, depth = 2)
#
# When depth is specified, groups at the displayed boundary are treated
# as terminal nodes for purposes of calculating p-hat, SSE, Brier,
# and PRE. Thus supertree(model, depth = 1) shows the prediction
# function and error that would result if the tree stopped after its
# first split.
#
# Arguments:
#
#   model   An rpart model fit using the regression ("anova") method,
#           a single full-data ranger regression (numeric 0/1) or
#           probability tree with quantitative finite predictors, or a ranger ensemble
#           fitted to a numeric 0/1 outcome or with probability = TRUE.
#
#   depth   Maximum depth of the tree to display. The root split is
#           depth = 1. The default (Inf) displays the complete tree.
#
#   digits  Number of decimal places used for p-hat, SST, SSE, Brier,
#           and PRE. Default = 2 for single trees (3 for the Brier and
#           PRE of probability trees), 3 for ensembles.
#
#   data    Optional original training data for ranger. If omitted,
#           look up a named dataset from the model call in the caller's
#           environment. Not used for rpart.
#
# An asterisk (*) identifies a terminal node in the tree being shown.
#
# NOTE: Individual ranger tree displays require quantitative predictors. Ensembles need no split reconstruction and
# can include categorical predictors. All ranger summaries require the
# exact training rows in their original order.

supertree <- function(model, depth = Inf, digits = 2, data = NULL) {
  is_ranger <- inherits(model, "ranger")
  probability_tree <- FALSE
  score_digits <- digits

  if (!inherits(model, "rpart") && !is_ranger) {
    stop("supertree() requires a model created by rpart() or ranger().")
  }

  if (!is_ranger && model$method != "anova") {
    stop(paste0(
      "supertree() currently requires an rpart regression tree ",
      "(method = 'anova')."
    ))
  }

  if (!is.numeric(depth) || length(depth) != 1 || is.na(depth) || depth < 1) {
    stop("depth must be a positive number.")
  }

  # An ensemble is summarized from its already-averaged OOB predictions.
  # No individual tree is reconstructed and no new predictions are made.
  if (is_ranger && isTRUE(model$num.trees > 1)) {
    # Ensembles emphasize error comparisons; preserve the existing
    # two-place single-tree display and honor explicit digits values.
    if (missing(digits)) digits <- 3
    if (!model$treetype %in% c("Regression", "Probability estimation")) {
      stop("For categorical outcomes, fit ranger with probability = TRUE.",
           call. = FALSE)
    }
    if (!requireNamespace("ranger", quietly = TRUE)) {
      stop("Install the ranger package to summarize a ranger model.", call. = FALSE)
    }
    fit_call <- match.call(definition = ranger::ranger, call = model$call)
    if (!is.null(fit_call$holdout) && !identical(fit_call$holdout, FALSE)) {
      stop("supertree() does not currently summarize ranger holdout models.",
           call. = FALSE)
    }

    # Retrieve the original data by name, without re-evaluating expressions.
    if (is.null(data) && is.symbol(fit_call$data)) {
      data <- get0(as.character(fit_call$data),
                   envir = parent.frame(), inherits = TRUE)
    }
    response <- model$dependent.variable.name
    if (is.null(response) &&
        is.call(fit_call$formula) &&
        identical(fit_call$formula[[1]], as.name("~")) &&
        is.symbol(fit_call$formula[[2]])) {
      response <- as.character(fit_call$formula[[2]])
    }
    if (!is.data.frame(data) || length(response) != 1 ||
        !response %in% names(data) || nrow(data) != model$num.samples) {
      stop(paste0(
        "supertree() needs the original training data, in their original row order. ",
        "Use supertree(model, data = your_training_data)."
      ), call. = FALSE)
    }
    y <- data[[response]]
    n <- nrow(data)
    if (!is.null(dim(y)) || anyNA(y)) {
      stop("The original outcome must be a vector with no missing values.",
           call. = FALSE)
    }

    pred <- model$predictions
    probability_forest <- identical(model$treetype, "Probability estimation")
    # OOB predictions can be absent, e.g., if oob.error = FALSE or
    # sampling uses the full dataset without replacement.
    no_predictions <- is.null(pred) || length(pred) == 0

    if (probability_forest) {
      if (!is.factor(y) && !is.character(y)) {
        stop("A ranger probability forest requires a categorical outcome.",
             call. = FALSE)
      }
      y <- as.character(y)
      classes <- if (!no_predictions && is.matrix(pred)) colnames(pred) else NULL
      if (is.null(classes)) {
        if (!no_predictions) {
          stop("The ranger OOB predictions must have named category columns.",
               call. = FALSE)
        }
        classes <- sort(unique(y))
      }
      if (length(classes) < 2 || anyNA(classes) || anyDuplicated(classes) ||
          !all(y %in% classes)) {
        stop("The outcome categories do not match the ranger model's predictions.",
             call. = FALSE)
      }
      # One 0/1 indicator per category, matched by label rather than factor order.
      # Packages used in notebooks can mask outer(); use base R explicitly.
      observed <- base::outer(y, classes, FUN = "==") * 1
      p0 <- base::colMeans(observed)
      # Preserve the single-indicator binary convention used in earlier notebooks.
      scale <- if (length(classes) == 2) 2 else 1
      empty_errors <- base::rowSums(base::sweep(observed, 2, p0, "-")^2) / scale
      oob_errors <- rep(NA_real_, n)

      if (!no_predictions) {
        if (!is.numeric(pred) || !is.matrix(pred) || nrow(pred) != n ||
            ncol(pred) != length(classes)) {
          stop("The OOB prediction matrix does not match the original training data.",
               call. = FALSE)
        }
        missing <- base::rowSums(is.na(pred))
        if (any(missing > 0 & missing < length(classes))) {
          stop("Some OOB probability vectors have missing categories.", call. = FALSE)
        }
        available <- missing == 0
        p <- pred[available, , drop = FALSE]
        if (any(!is.finite(p)) || any(p < -1e-8 | p > 1 + 1e-8) ||
            any(abs(base::rowSums(p) - 1) > 1e-8)) {
          stop("The OOB predictions must be valid category probabilities.",
               call. = FALSE)
        }
        oob_errors[available] <-
          base::rowSums((observed[available, , drop = FALSE] - p)^2) / scale
      }
      multicategory <- length(classes) > 2
    } else {
      if (!is.numeric(y) || !all(y %in% c(0, 1))) {
        stop("supertree() requires a numeric 0/1 outcome for ranger regression models.",
             call. = FALSE)
      }
      empty_errors <- (y - base::mean(y))^2
      oob_errors <- rep(NA_real_, n)
      if (!no_predictions) {
        if (!is.numeric(pred) || !is.null(dim(pred)) || length(pred) != n) {
          stop("The OOB predictions do not match the original training data.",
               call. = FALSE)
        }
        available <- !is.na(pred)
        if (any(!is.finite(pred[available])) ||
            any(pred[available] < -1e-8 | pred[available] > 1 + 1e-8)) {
          stop("The OOB predictions must be valid probabilities.", call. = FALSE)
        }
        oob_errors[available] <- (y[available] - pred[available])^2
      }
      multicategory <- FALSE
    }

    # Score BOTH models on the same cases. The empty model's predictions
    # are based on the full training sample, just as in the notebooks.
    available <- !is.na(oob_errors)
    n_oob <- sum(available)
    empty_brier <- if (n_oob > 0) base::mean(empty_errors[available]) else base::mean(empty_errors)
    oob_brier <- if (n_oob > 0) base::mean(oob_errors[available]) else NA_real_
    pre <- if (n_oob > 0 && empty_brier > 0) {
      (empty_brier - oob_brier) / empty_brier
    } else {
      NA_real_
    }

    formula_text <- if (is.call(fit_call$formula) &&
                        identical(fit_call$formula[[1]], as.name("~"))) {
      paste(deparse(fit_call$formula), collapse = " ")
    } else {
      response
    }
    # Ordinary bootstrap ensembles with all predictors available at
    # every split are bagged trees; use a neutral label for other designs.
    bootstrap <- is.null(fit_call$replace) || identical(fit_call$replace, TRUE)
    has_mtry <- length(model$mtry) == 1 && !is.na(model$mtry)
    has_p <- length(model$num.independent.variables) == 1 &&
      !is.na(model$num.independent.variables)
    heading <- "TREE ENSEMBLE"
    if (has_mtry && has_p) {
      if (model$mtry < model$num.independent.variables) {
        heading <- "RANDOM FOREST"
      } else if (bootstrap && model$mtry == model$num.independent.variables) {
        heading <- "BAGGED TREES"
      }
    }
    fmt <- function(x) {
      if (is.na(x)) "Unavailable" else formatC(x, format = "f", digits = digits)
    }
    cat("\n", heading, ": ", formula_text, "\n\n", sep = "")
    cat("n = ", n, "\n", sep = "")
    cat("Number of trees: ", model$num.trees, "\n", sep = "")
    if (has_mtry) cat("mtry: ", model$mtry, "\n", sep = "")
    cat("\nThis model combines predictions from ", model$num.trees,
        " trees.\nIndividual tree structures are not shown.\n", sep = "")
    if (is.finite(depth)) cat("The depth argument applies only to single-tree displays.\n")
    if (n_oob < n) cat("OOB observations: ", n_oob, " of ", n, "\n", sep = "")
    cat("\nMODEL\n")
    cat(sprintf("  %-20s %s\n", "Empty model Brier:", fmt(empty_brier)))
    cat(sprintf("  %-20s %s\n", "OOB Brier:", fmt(oob_brier)))
    cat(sprintf("  %-20s %s\n", "OOB PRE:", fmt(pre)))
    if (n_oob == 0) {
      cat("\nNo OOB predictions are available. Only the full-data empty-model error is shown.\n")
    } else if (n_oob < n) {
      cat("\nBoth errors are evaluated on observations with OOB predictions.\n")
      cat("Empty-model probabilities are based on the full training sample.\n")
    }
    if (n_oob > 0 && empty_brier == 0) {
      cat("\nOOB PRE is undefined because the empty-model Brier score is zero.\n")
    }
    if (multicategory && n_oob > 0) {
      cat("\nNote: For multicategory outcomes, supertree calculates Brier\n")
      cat("using squared residuals across all outcome categories.\n")
      cat("ranger's legacy error convention uses only the actual category.\n")
    }
    return(invisible(model))
  }

  if (!is_ranger) {
    frame <- model$frame
    node_numbers <- as.numeric(row.names(frame))

    node_depth <- function(node) {
      floor(log(node, base = 2))
    }

    node_info <- function(node) {
      i <- match(node, node_numbers)

      list(
        n = frame$n[i],
        prediction = frame$yval[i],
        sse = frame$dev[i],
        leaf = as.character(frame$var[i]) == "<leaf>"
      )
    }

    get_split <- function(node) {
      row_index <- match(node, node_numbers)

      if (as.character(frame$var[row_index]) == "<leaf>") {
        return(NULL)
      }

      internal_before <- which(
        seq_len(nrow(frame)) < row_index &
          as.character(frame$var) != "<leaf>"
      )

      start <- 1

      if (length(internal_before) > 0) {
        for (j in internal_before) {
          start <- start + 1 +
            frame$ncompete[j] +
            frame$nsurrogate[j]
        }
      }

      s <- model$splits[start, , drop = FALSE]

      list(
        variable = as.character(frame$var[row_index]),
        index = unname(s[1, "index"]),
        operator = if (s[1, "ncat"] < 0) "<" else ">="
      )
    }

    root_node <- 1
    get_children <- function(node) c(node * 2, node * 2 + 1)
    model_formula <- paste(deparse(formula(model)), collapse = " ")
  } else {
    if (!isTRUE(model$num.trees == 1)) {
      stop("supertree() only displays one ranger tree. Fit with num.trees = 1.",
           call. = FALSE)
    }

    probability_tree <- identical(model$treetype, "Probability estimation")
    if (!identical(model$treetype, "Regression") && !probability_tree) {
      stop("For categorical outcomes, fit ranger with probability = TRUE.",
           call. = FALSE)
    }
    if (probability_tree && missing(digits)) score_digits <- 3

    if (!requireNamespace("ranger", quietly = TRUE)) {
      stop("Install the ranger package to display a ranger model.", call. = FALSE)
    }

    # Check the recorded call, not the values of variables in today's
    # workspace. Those values might have changed since the model was fit.
    fit_call <- match.call(definition = ranger::ranger, call = model$call)
    full_data_error <- paste0(
      "supertree() requires a ranger tree fitted to the entire dataset. ",
      "Refit with num.trees = 1, replace = FALSE, sample.fraction = 1, ",
      "then use supertree(model)."
    )

    fraction <- fit_call$sample.fraction
    if (!identical(fit_call$replace, FALSE) ||
        !is.numeric(fraction) || length(fraction) != 1 ||
        !isTRUE(fraction == 1) ||
        !is.null(fit_call$inbag) || !is.null(fit_call$case.weights) ||
        (!is.null(fit_call$holdout) && !identical(fit_call$holdout, FALSE))) {
      stop(full_data_error, call. = FALSE)
    }

    if (!is.null(model$inbag.counts) &&
        (length(model$inbag.counts[[1]]) != model$num.samples ||
         !isTRUE(all(model$inbag.counts[[1]] == 1)))) {
      stop(full_data_error, call. = FALSE)
    }

    if (is.null(model$forest)) {
      stop("supertree() needs the saved ranger tree. Refit with write.forest = TRUE.",
           call. = FALSE)
    }

    # ranger records the data argument in the fitted call but does not
    # store the original data. Look up a simple dataset name in the
    # caller's environment; never re-evaluate an arbitrary data expression.
    # An explicitly supplied dataset always takes precedence.
    if (is.null(data) && is.symbol(fit_call$data)) {
      data <- get0(as.character(fit_call$data),
                   envir = parent.frame(), inherits = TRUE)
    }

    if (!is.data.frame(data)) {
      stop("Could not retrieve the original training data for this ranger model. ",
           "Use supertree(model, data = your_training_data).", call. = FALSE)
    }

    # The dataset, whether retrieved by name or explicitly supplied, must
    # be the original training data, not a new dataset or a test set.
    response <- model$dependent.variable.name
    if (is.null(response) &&
        is.call(fit_call$formula) &&
        identical(fit_call$formula[[1]], as.name("~")) &&
        is.symbol(fit_call$formula[[2]])) {
      response <- as.character(fit_call$formula[[2]])
    }
    predictors <- model$forest$independent.variable.names

    if (length(response) != 1 || !all(c(response, predictors) %in% names(data)) ||
        nrow(data) != model$num.samples) {
      stop("The supplied data must be the original training data, including the outcome and predictors.",
           call. = FALSE)
    }

    y <- data[[response]]
    if (!is.null(dim(y)) || anyNA(y)) {
      stop("The original outcome must be a vector with no missing values.",
           call. = FALSE)
    }
    if (probability_tree) {
      if (!is.factor(y) && !is.character(y)) {
        stop("A ranger probability tree requires a categorical outcome.",
             call. = FALSE)
      }
    } else if (!is.numeric(y) || !all(y %in% c(0, 1))) {
      stop("supertree() requires a numeric 0/1 outcome for ranger regression trees.",
           call. = FALSE)
    }

    quantitative <- vapply(data[predictors], function(x) {
      is.numeric(x) && is.null(dim(x)) && all(is.finite(x))
    }, logical(1))
    if (!all(quantitative)) {
      stop("supertree() currently supports only quantitative ranger predictors with no missing or infinite values.",
           call. = FALSE)
    }

    tree <- ranger::treeInfo(model, tree = 1)
    if (!is.numeric(tree$splitval)) {
      stop("supertree() currently supports only numeric ranger split rules.",
           call. = FALSE)
    }

    # Probability trees store a probability vector, rather than a single
    # numerical prediction, at each leaf. Obtain the saved tree's fitted
    # probabilities once, to check our reconstruction against the model.
    # These are in-sample predictions, not OOB predictions.
    if (probability_tree) {
      fitted_prob <- stats::predict(model, data = data)$predictions
      classes <- colnames(fitted_prob)
      if (!is.numeric(fitted_prob) || !is.matrix(fitted_prob) ||
          nrow(fitted_prob) != nrow(data) || length(classes) < 2 ||
          anyNA(classes) || anyDuplicated(classes) ||
          !all(as.character(y) %in% classes) ||
          any(!is.finite(fitted_prob)) ||
          any(fitted_prob < -1e-8 | fitted_prob > 1 + 1e-8) ||
          any(abs(base::rowSums(fitted_prob) - 1) > 1e-8)) {
        stop("The outcome categories or probabilities do not match the fitted ranger tree.",
             call. = FALSE)
      }
      observed <- base::outer(as.character(y), classes, FUN = "==") * 1
      colnames(observed) <- classes
      scale <- if (length(classes) == 2) 2 else 1
    }

    # ranger numbers its nodes from 0 and provides explicit child IDs.
    # Reconstruct each node's statistics from the original observations.
    root_node <- 0
    node_numbers <- tree$nodeID
    depths <- numeric(nrow(tree))
    nodes <- vector("list", nrow(tree))
    row_for <- function(node) match(node, node_numbers)

    get_split <- function(node) {
      i <- row_for(node)
      list(variable = tree$splitvarName[i],
           index = tree$splitval[i], operator = "<=")
    }

    get_children <- function(node) {
      i <- row_for(node)
      c(tree$leftChild[i], tree$rightChild[i])
    }

    collect_nodes <- function(node, observations, level = 0) {
      i <- row_for(node)
      outcomes <- y[observations]
      if (length(outcomes) == 0) {
        stop("The supplied data do not match the fitted ranger tree.",
             call. = FALSE)
      }

      if (probability_tree) {
        indicators <- observed[observations, , drop = FALSE]
        p <- base::colMeans(indicators)
        sse <- sum(base::sweep(indicators, 2, p, "-")^2) / scale
      } else {
        p <- mean(outcomes)
        sse <- sum((outcomes - p)^2)
      }
      depths[i] <<- level
      nodes[[i]] <<- list(n = length(outcomes), prediction = p,
                         sse = sse, leaf = tree$terminal[i])

      # Check the reconstructed leaf predictions against the saved model.
      # This is a consistency check, not proof that the data are identical.
      if (tree$terminal[i]) {
        matches <- if (probability_tree) {
          all(abs(base::sweep(fitted_prob[observations, , drop = FALSE],
                              2, p, "-")) < 1e-8)
        } else {
          isTRUE(abs(p - tree$prediction[i]) < 1e-8)
        }
        if (!isTRUE(matches)) {
          stop("The supplied data do not match the fitted ranger tree. Use the original training data.",
               call. = FALSE)
        }
        return(invisible(NULL))
      }

      split <- get_split(node)
      children <- get_children(node)
      goes_left <- data[[split$variable]][observations] <= split$index
      collect_nodes(children[1], observations[goes_left], level + 1)
      collect_nodes(children[2], observations[!goes_left], level + 1)
    }

    collect_nodes(root_node, seq_len(nrow(data)))

    node_depth <- function(node) depths[row_for(node)]
    node_info <- function(node) nodes[[row_for(node)]]

    model_formula <- if (is.call(fit_call$formula) &&
                         identical(fit_call$formula[[1]], as.name("~"))) {
      paste(deparse(fit_call$formula), collapse = " ")
    } else {
      paste(response, "~", paste(predictors, collapse = " + "))
    }
  }

  fmt_p <- function(x) {
    sub("^0", "", formatC(x, format = "f", digits = digits))
  }

  fmt_error <- function(x) {
    formatC(x, format = "f", digits = digits)
  }

  fmt_score <- function(x) {
    formatC(x, format = "f", digits = score_digits)
  }

  fmt_pre <- function(x) {
    sub("^0", "", fmt_score(x))
  }

  displayed_terminal <- function(node) {
    info <- node_info(node)
    info$leaf || node_depth(node) >= depth
  }

  rows <- list()

  add_row <- function(text, node = NA_real_, terminal = FALSE) {
    rows[[length(rows) + 1]] <<- list(
      text = text,
      node = node,
      terminal = terminal
    )
  }

  build_tree <- function(node,
                         prefix = "",
                         branch = NULL,
                         is_last = TRUE) {

    info <- node_info(node)

    connector <- if (is.null(branch)) {
      ""
    } else if (is_last) {
      "└── "
    } else {
      "├── "
    }

    branch_text <- if (is.null(branch)) {
      ""
    } else {
      paste0(
        branch,
        if (branch == "NO") " " else "",
        " (n = ",
        info$n,
        ") → "
      )
    }

    if (displayed_terminal(node)) {

      if (probability_tree) {
        # Display one probability per category on separate, aligned lines.
        # Record each terminal node exactly once for the model SSE.
        heading <- if (is.null(branch)) "Predicted probabilities:" else
          sub(" → $", "", branch_text)
        add_row(paste0(prefix, connector, heading),
                node = node, terminal = TRUE)
        detail_prefix <- paste0(prefix,
          if (is.null(branch)) "" else if (is_last) "    " else "│   ")
        labels <- format(paste0(names(info$prediction), ":"), justify = "left")
        for (j in seq_along(info$prediction)) {
          add_row(paste0(detail_prefix, labels[j], " ",
                         fmt_p(info$prediction[j])))
        }
        add_row(paste0(detail_prefix, "SSE = ", fmt_error(info$sse), "  *"))
        return(invisible(NULL))
      }

      terminal_text <- paste0(
        prefix,
        connector,
        branch_text,
        "p\u0302 = ",
        fmt_p(info$prediction),
        ", SSE = ",
        fmt_error(info$sse),
        "  *"
      )

      add_row(
        text = terminal_text,
        node = node,
        terminal = TRUE
      )

      return(invisible(NULL))
    }

    split <- get_split(node)
    # Preserve each package's actual inequality; don't round the
    # fitted cutoff to the display digits used for proportions/errors.
    split_value <- if (is_ranger) {
      format(split$index, trim = TRUE, digits = 15)
    } else {
      format(split$index, trim = TRUE)
    }
    rule <- paste0(split$variable, " ", split$operator, " ", split_value, "?")

    if (is.null(branch)) {
      add_row(rule)
    } else {
      add_row(
        paste0(
          prefix,
          connector,
          branch_text,
          rule
        )
      )
    }

    children <- get_children(node)
    left_child <- children[1]
    right_child <- children[2]

    child_prefix <- if (is.null(branch)) {
      ""
    } else {
      paste0(
        prefix,
        if (is_last) "    " else "│   "
      )
    }

    if (left_child %in% node_numbers) {
      build_tree(
        left_child,
        prefix = child_prefix,
        branch = "YES",
        is_last = FALSE
      )
    }

    if (right_child %in% node_numbers) {
      build_tree(
        right_child,
        prefix = child_prefix,
        branch = "NO",
        is_last = TRUE
      )
    }
  }

  build_tree(root_node)

  root_n <- node_info(root_node)$n

  cat("\n")
  cat(
    "DECISION TREE: ",
    model_formula,
    "\n\n",
    sep = ""
  )

  cat("n = ", root_n, "\n", sep = "")

  for (row in rows) {
    cat(row$text, "\n", sep = "")
  }

  cat("\n* terminal node\n\n")

  # The displayed endpoints, including nodes treated as terminal by depth.
  endpoint_nodes <- vapply(
    Filter(function(row) row$terminal, rows),
    function(row) row$node,
    numeric(1)
  )

  model_sse <- sum(
    vapply(
      endpoint_nodes,
      function(node) node_info(node)$sse,
      numeric(1)
    )
  )

  sst <- node_info(root_node)$sse
  brier <- model_sse / root_n
  pre <- (sst - model_sse) / sst

  cat("MODEL\n")
  cat(sprintf(
    "  %-17s %d\n",
    "Terminal nodes:",
    length(endpoint_nodes)
  ))
  cat(sprintf(
    "  %-17s %s\n",
    "SST:",
    fmt_error(sst)
  ))
  cat(sprintf(
    "  %-17s %s\n",
    "SSE:",
    fmt_error(model_sse)
  ))
  cat(sprintf(
    "  %-17s %s\n",
    "Brier:",
    fmt_score(brier)
  ))
  cat(sprintf(
    "  %-17s %s\n",
    "PRE:",
    fmt_pre(pre)
  ))

  invisible(model)
}
