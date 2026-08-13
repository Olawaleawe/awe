# awe 0.2.0

## New features

* Substantially expanded model bank in `awe_model()`:
  * Regression: `knn_regression` (dependency-free base-R k-NN),
    `ridge_regression` / `lasso_regression` (in addition to
    `elastic_net`, all via `glmnet`), `mars` (`earth`), `pls_regression`
    (`pls`), `robust_regression` (`MASS::rlm`), and `svm_linear`
    alongside the existing `svm_radial`.
  * Classification: `lda` / `qda` (`MASS`), `regularized_logistic`
    (`glmnet`), `svm_linear`, `svm_kernlab` (`kernlab`), and a
    probability-returning `ranger_prob` variant.
  * Classification candidates now expose native class probabilities
    where the engine supports it (used by the new `plot_roc()`), and
    `awe_registry(target_type)` lists every candidate name (and whether
    it supports probabilities) without fitting anything.
* `awe_ensemble()`: combines the top-N cross-validated candidates from an
  `awe_model()` leaderboard into a single performance-weighted ensemble
  (weighted average for regression, weighted vote for classification).
  Returns an `AWEEnsemble`/`AWEWrapper` that works everywhere a normal
  wrapper does.
* `awe_tune()`: dependency-free grid-search hyperparameter tuning
  (`decision_tree` cp; `random_forest` mtry; `glmnet` alpha; `svm_radial`
  cost/gamma) with k-fold cross-validation, returning the full grid of
  scores plus a ready-to-use `AWEWrapper` fit with the best parameters.
* `awe_compare()`: stacks the leaderboards of multiple `awe_model()`/`awe()`
  runs (e.g. different feature sets) into one comparable table, with a
  grouped-bar `plot()` method.
* `awe_save()` / `awe_load()`: thin `saveRDS()`/`readRDS()` wrappers for
  persisting any AWE object between sessions.
* New plots, all styled with a consistent visual identity
  (`theme_awe()`, `awe_palette()`, both exported for reuse):
  * `plot_roc()`: ROC curve and rank-based AUC for binary targets.
  * `plot_confusion()`: confusion-matrix heatmap.
  * `plot_residuals()`: residuals-vs-fitted and normal Q-Q diagnostics
    for continuous targets (side by side via `patchwork` when installed).
  * `eda_report()`: combined multi-panel EDA overview (`patchwork` /
    `gridExtra`).
  * The PDP plot (`plot.AWEExplainer(type = "pdp")`) now overlays faint
    individual ICE curves behind the average-prediction line.
* `plot.awe()` gained `type = "roc"`, `"confusion"`, and `"residuals"`.

## Bug fixes / robustness

* None beyond 0.1.1; this is a purely additive release. All 0.1.x
  candidates, functions, and plots keep their original names and
  behaviour.

# awe 0.1.1

## New features

* `awe_select_features()`: automatic near-zero-variance, correlation, and
  univariate-association feature selection, with `plot_feature_selection()`.
  Wired into `awe()` via `select_features =` / `top_n_features =`.
* Expanded model bank in `awe_model()`: SVM and naive Bayes (`e1071`),
  elastic net (`glmnet`), gradient boosting (`gbm`), k-NN (`class`), and
  `ranger` random forests are now added automatically when installed, on
  top of the existing `lm`/`glm`/`rpart`/`randomForest`/`nnet`/`xgboost`
  candidates. Restrict candidates with the new `models =` argument.
* `awe_wrap()` gained a `which =` argument to wrap any specific fitted
  candidate, not just the overall best.
* `varImp()`: a `caret`-style variable-importance generic with a `plot()`
  method, using each engine's native importance measure when available
  and falling back to permutation importance otherwise.
* New plotting helpers: `plot_correlation()`, `plot_missingness()`,
  `plot_leaderboard()`, `plot_tree()` (decision-tree visualisation via
  `rpart.plot` when installed, base `rpart` plotting otherwise).
* `plot.awe()` gained `type = "leaderboard"` and `type = "tree"`.
* Introductory vignette (`vignette("awe-intro")`).

## Bug fixes / robustness

* All model-fitting and prediction calls are now wrapped to suppress
  routine engine warnings/messages (`glm` convergence notices, `nnet`
  iteration traces, `glmnet`/`gbm` verbosity, etc.) while still letting
  genuine errors surface and drop that one candidate.
* `gbm` candidates now adapt `n.minobsinnode`/`bag.fraction` to small
  cross-validation folds instead of failing on small data sets.

# awe 0.1.0

Initial release.

## Features

* `awe()`: single-call end-to-end pipeline (explore -> preprocess -> model
  -> wrap -> explain -> evaluate -> story), returning an `awe` object with
  `print()`, `summary()`, `plot()`, `predict()`, `explain()`, and `report()`
  methods.
* `awe_explore()`: automatic exploratory summary (types, missing values,
  skewness/kurtosis, outliers, correlations).
* `eda_univariate()` / `eda_bivariate()`: automatic plot selection based on
  variable type, using `ggplot2` when installed and base graphics
  otherwise.
* `awe_preprocess()`: median/mode imputation, zero-variance column removal,
  and a train/test split that is stratified by default (by class for
  categorical targets, by quartile bin for continuous targets).
* `awe_model()`: automatic target-type detection (continuous, binary,
  multiclass) and k-fold cross-validated selection among candidate models.
  Base learners (`lm`/`glm`/`rpart`) are always available; `randomForest`,
  `nnet`, and `xgboost` are added automatically as candidates when
  installed.
* `awe_wrap()`: wraps any fitted model into a common `AWEWrapper` interface
  with a consistent `predict()` method.
* `awe_explain()`: permutation feature importance and partial
  dependence/ICE curves computed in base R, plus SHAP-style variable
  importance via `DALEX` when installed.
* `awe_evaluate()`: regression (RMSE, MAE, MAPE, R2) and classification
  (accuracy, precision, recall, F1, confusion matrix) metrics.
* `awe_story()`: automatic plain-language executive summary, findings,
  recommendations, and limitations.
* `awe_report()`: writes a Markdown report, rendered to HTML when
  `rmarkdown` and Pandoc are available.

