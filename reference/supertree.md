# `supertree()`

Displays a fitted binary-outcome decision tree in a format that connects decision trees to **DATA = MODEL + ERROR**. The function does not fit a tree.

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
supertree(tree_model, data = college_success)
```

## Arguments

| Argument | Description |
|---|---|
| `model` | A fitted `rpart` regression tree or a supported single-tree `ranger` regression model. |
| `depth` | Maximum displayed depth. `1` shows the first split; `Inf` (default) shows the whole tree. |
| `digits` | Number of decimal places in the predictions and error statistics (default: 2). |
| `data` | The original training data, required for `ranger`. Not needed for `rpart`. |

The YES and NO branches show the number of observations following the actual fitted split rule. An asterisk marks a displayed terminal node. For a numeric 0/1 outcome, p-hat is the mean (the estimated probability of Y = 1), and SSE is the sum of squared errors from that prediction. The model summary shows SST, SSE, Brier score (SSE/n), and PRE. At a limited display depth, predictions and error are recomputed for the displayed terminal nodes without refitting the model.

### Why does the ranger example require both sampling arguments?

For this beta version, `supertree()` supports only a single **unbagged** `ranger` tree fitted to the entire original dataset with quantitative, finite predictors and a numeric 0/1 outcome.

- `num.trees = 1` fits just one tree.
- `replace = FALSE` avoids sampling with replacement.
- `sample.fraction = 1` ensures all observations are used. Without it, sampling without replacement defaults to a fraction of 0.632.

Specify both sampling settings directly in the model call. If either is omitted, the function explains how to refit. Custom in-bag samples and sampling weights are not supported. The function uses the original training data to reconstruct internal-node counts, means, and SSE, and checks reconstructed leaf means against the fitted tree. It cannot guarantee that the supplied data are identical to the original, so do not substitute a new dataset.

There is no out-of-bag error for a tree fitted to all observations. The statistics printed by `supertree()` describe the training data, not OOB performance. When moving on to bagged trees and random forests, use the model's OOB performance instead.

See [ranger's documentation](https://imbs-hl.github.io/ranger/reference/ranger.html) for further details.
