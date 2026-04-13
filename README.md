# fftrees2

Fast-and-frugal decision trees for binary classification in R.

`fftrees2` is a ground-up rewrite of the [FFTrees](https://github.com/ndphillips/FFTrees) package with a focus on clean code, minimal dependencies, and performance.

## Installation

```r
# Install from local source
install.packages("path/to/fftrees2", repos = NULL, type = "source")
```

## Quick start

```r
library(fftrees2)

# 1. Create fast-and-frugal trees (FFTs) for heart disease:
heart.fft <- fft(formula = diagnosis ~ .,
                 data = heart_train,
                 data_test = heart_test)

# 2. Print a summary of the result:
heart.fft

# 3. Plot the best FFT applied to training data:
plot(heart.fft)

# 4. Plot the best FFT applied to test data:
plot(heart.fft, data = "test")

# 5. Plot a specific tree applied to test data:
plot(heart.fft, data = "test", tree = 2)

# 6. Predict classes and probabilities for new data:
predict(heart.fft, newdata = heart_disease)
predict(heart.fft, newdata = heart_disease, type = "prob")
```

## What are fast-and-frugal trees?

Fast-and-frugal trees (FFTs) are simple decision trees for binary classification that:

- Inspect cues (predictors) **one at a time**
- Can make a decision and **exit at any node**, not just at leaves
- Use **at most a handful of cues** per decision
- Are easy to understand, communicate, and apply in practice

They were developed as models of bounded rationality — how people and institutions can make good decisions with limited time and information.

## Key functions

| Function | Description |
|----------|-------------|
| `fft()` | Create fast-and-frugal trees from data |
| `predict()` | Classify new cases using a fitted FFT |
| `plot()` | Visualize trees, ROC curves, and confusion matrices |
| `print()` | Display tree definitions and performance |
| `summary()` | Summarize all trees and their accuracy |
| `words_to_tree()` | Define a custom tree from a verbal description |

## Algorithms

- **IFAN** (default): Ranks cues once on the full training data, then builds trees using that fixed ranking.
- **DFAN**: Dynamically re-ranks cues at each tree level using only the remaining (unclassified) cases.

## Goals

Trees can be optimized and selected using several accuracy metrics:

| Goal | Description |
|------|-------------|
| `"bacc"` | Balanced accuracy (default) |
| `"acc"` | Overall accuracy |
| `"wacc"` | Weighted accuracy (set `sens_w` to control sensitivity/specificity tradeoff) |
| `"dprime"` | d-prime (discriminability) |
| `"cost"` | Cost-based (set `cost_outcomes` and `cost_cues`) |

## Datasets

The package includes two built-in datasets:

- **`heart_train`** / **`heart_test`** / **`heart_disease`** — Cleveland heart disease diagnosis (303 patients, 13 predictors)
- **`titanic`** — Titanic survival (2,201 passengers, 3 predictors)

## Changes from FFTrees

`fftrees2` is a clean-break rewrite, not a drop-in replacement.

| | FFTrees | fftrees2 |
|--|---------|----------|
| Main function | `FFTrees()` | `fft()` |
| Naming style | Mixed (`goal.chase`, `cost.outcomes`) | snake_case (`goal_chase`, `cost_outcomes`) |
| Dependencies | 9 (caret, dplyr, tibble, ...) | 1 (cli) |
| Threshold search | R for-loops | Vectorized matrix ops |
| Lines of code | ~15,000 | ~1,800 |
| Test count | 18 | 90 |

## References

Phillips, N. D., Neth, H., Woike, J. K., & Gaissmaier, W. (2017). FFTrees: A toolbox to create, visualize, and evaluate fast-and-frugal decision trees. *Judgment and Decision Making*, 12(4), 344–368.

## License

MIT
