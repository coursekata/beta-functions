# `supertree()`

Displays a fitted binary-outcome decision tree or summarizes a fitted bagged model or random forest in a format that connects decision trees to **DATA = MODEL + ERROR**. The function does not fit a model.

## Usage

```r
source("https://raw.githubusercontent.com/coursekata/beta-functions/refs/heads/main/supertree.R")
```

With `rpart()`:

```r
tree_model <- rpart::rpart(passed ~ study_hours, data = college_success)
supertree(tree_model)
```

With `ranger()`:

```r
tree_model <- ranger::ranger(
  passed ~ study_hours + prior_gpa,
  data = college_success,
  num.trees = 1,
  mtry = 2,
  replace = FALSE,
  sample.fraction = 1,
  max.depth = 2
)
supertree(tree_model)
```

With a bagged model or random forest:

```r
grade_model <- ranger::ranger(
  grade_outcome ~ study_hours, data = college_success,
  probability = TRUE, num.trees = 500, mtry = 1,
  min.node.size = 30, seed = 32
)
supertree(grade_model)
```

The ensemble summary shows the formula, sample size, number of trees,
`mtry`, and a model summary with empty-model Brier, OOB Brier, and OOB PRE.
It does not display individual tree structures.

## Arguments

| Argument | Description |
|---|---|
| `model` | A fitted `rpart` regression tree, a supported single-tree `ranger` regression model, or a `ranger` ensemble fitted for a numeric 0/1 outcome or with `probability = TRUE`. |
| `depth` | Maximum displayed depth for a single tree. `1` shows the first split; `Inf` (default) shows the whole tree. Does not truncate an ensemble. |
| `digits` | Number of decimal places in the predictions and error statistics (default: 2 for single trees, 3 for ensembles). |
| `data` | Optional original training data for `ranger`. If omitted, `supertree()` looks up the named dataset from the fitted call in the caller's environment. Not used for `rpart`. |

The YES and NO branches show the number of observations following the actual fitted split rule. An asterisk marks a displayed terminal node. For a numeric 0/1 outcome, p-hat is the mean (the estimated probability of Y = 1), and SSE is the sum of squared errors from that prediction. The model summary shows SST, SSE, Brier score (SSE/n), and PRE. At a limited display depth, predictions and error are recomputed for the displayed terminal nodes without refitting the model.

### Why does the ranger example require both sampling arguments?

To display an individual `ranger` tree, `supertree()` requires a single **unbagged** tree fitted to the entire original dataset with quantitative, finite predictors and a numeric 0/1 outcome. This restriction does not apply to the ensemble summary.

- `num.trees = 1` fits just one tree.
- `replace = FALSE` avoids sampling with replacement.
- `sample.fraction = 1` ensures all observations are used. Without it, sampling without replacement defaults to a fraction of 0.632.

Specify both sampling settings directly in the model call. If either is omitted, the function explains how to refit. Custom in-bag samples and sampling weights are not supported. The function uses the original training data to reconstruct internal-node counts, means, and SSE, and checks reconstructed leaf means against the fitted tree.

### Do I need to pass `data` to supertree?

Normally, no. With a call such as `ranger(..., data = college_success)`, `supertree(tree_model)` looks up `college_success` in the caller's environment. If the original dataset is not accessible by that name, or the original data argument was an expression (such as a filtered dataset), supply the exact training data explicitly:

```r
supertree(tree_model, data = college_success)
```

An explicit `data` argument takes precedence. The original dataset must still be unchanged and in its original row order: the consistency checks cannot guarantee that the retrieved data are identical to the original, so do not substitute a new, reordered, or test dataset. This is especially important for ensembles, because the stored OOB predictions correspond to the original training rows.

There is no out-of-bag error for a single tree fitted to all observations. The statistics printed by `supertree()` for that tree describe the training data, not OOB performance.

### How are ensemble error statistics calculated?

For ensembles with more than one tree, the function uses the stored out-of-bag predictions (`model$predictions`). Each observation's OOB prediction already averages across only the trees that did not use that observation in fitting. No trees are reconstructed, no new predictions are made, and the original model is returned invisibly.

- For numeric 0/1 outcomes, Brier is mean squared prediction error.
- For two-category probability forests, the squared residuals across both categories are summed and divided by two. This is equivalent to using a single 0/1 indicator, preserving the binary Brier convention.
- For probability forests with three or more categories, Brier is the mean, across observations, of the sum of squared residuals across **all** categories. Unlike ranger's legacy true-category-only calculation, this is the conventional multicategory Brier score. See [ranger issue #600](https://github.com/imbs-hl/ranger/issues/600).
- Empty-model probabilities are the proportions across the full original training sample. If only some observations have OOB predictions, both models' errors are evaluated on that same subset; the number of eligible observations is reported.
- OOB PRE = (empty-model Brier − OOB Brier) / empty-model Brier. PRE can be negative, and it is undefined when the empty-model error is zero. We calculate it directly using the same Brier convention for both terms, rather than relying on ranger's reported R-squared.
- If no OOB predictions are stored or available, only the full-data empty-model Brier is shown; OOB Brier and OOB PRE are unavailable. The function never substitutes in-sample predictions for OOB predictions.

Use `probability = TRUE` for categorical outcomes. Hard-label classification forests, general continuous-response regression forests, survival forests, and holdout models are not supported by this ensemble summary. The single-tree display retains its previous restrictions, including the full-sample requirement. For an ensemble, categorical predictors can be used because no split reconstruction is needed.

### Tests

Run from the repository root:

```sh
Rscript tests/test_supertree.R
```

The tests require `rpart` and `ranger`. To also test the models from the categorical-outcome notebooks, set `COLLEGE_SUCCESS_CSV` to the path to the current dataset (from [the notebook repository](https://github.com/jimstigler/categorical-outcome-notebooks/blob/main/data/college_success.csv)). With `rsample` installed, the integration checks also include Notebook 4b's initial training/test split.

See [ranger's documentation](https://imbs-hl.github.io/ranger/reference/ranger.html) for further details.
