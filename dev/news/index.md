# Changelog

## scoringutils (development version)

### Breaking changes

- scoringutils now requires R 4.2 or later. Current versions of ggplot2
  depend on S7, which requires R 4.2
  ([\#1286](https://github.com/epiforecasts/scoringutils/issues/1286)).

### Internal changes

- Added tests for the `w` and `w_vs` arguments of
  [`variogram_score_multivariate()`](https://epiforecasts.io/scoringutils/dev/reference/variogram_score_multivariate.md)
  and the `w_vs` argument of
  [`variogram_score_multivariate_point()`](https://epiforecasts.io/scoringutils/dev/reference/variogram_score_multivariate_point.md)
  ([\#1125](https://github.com/epiforecasts/scoringutils/issues/1125),
  [\#1245](https://github.com/epiforecasts/scoringutils/issues/1245)).
- Removed the internal helpers `check_input_binary()` and
  `check_input_point()`
  ([\#939](https://github.com/epiforecasts/scoringutils/issues/939),
  [\#1242](https://github.com/epiforecasts/scoringutils/issues/1242)).
- Fixed a test of
  [`assert_input_interval()`](https://epiforecasts.io/scoringutils/dev/reference/assert_input_interval.md)
  that failed when the test suite was run more than once in the same R
  session, because the warning it checks for is only shown once per
  session
  ([\#718](https://github.com/epiforecasts/scoringutils/issues/718),
  [\#1247](https://github.com/epiforecasts/scoringutils/issues/1247)).

## scoringutils 2.3.0

CRAN release: 2026-09-27

This release adds tools for handling missing forecasts
([`filter_scores()`](https://epiforecasts.io/scoringutils/dev/reference/filter_scores.md),
[`impute_missing_scores()`](https://epiforecasts.io/scoringutils/dev/reference/impute_missing_scores.md)),
a new
[`plot_discrimination()`](https://epiforecasts.io/scoringutils/dev/reference/plot_discrimination.md)
for binary forecasts, and a much faster
[`get_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/get_pairwise_comparisons.md).
It also fixes a number of bugs, several of which silently produced wrong
scores. Many of these fixes mean that invalid input which was previously
accepted now raises an error. Please read the “Breaking changes” section
below if you are upgrading.

### Breaking changes

The following changes may cause code that ran with scoringutils 2.2.0 to
fail or behave differently. Most of them turn input that previously gave
wrong or corrupted results, often silently, into an error.

- `as_forecast_<type>()` functions now error when asked to rename a
  column onto a name that already exists in the data, for example
  `as_forecast_binary(data, predicted = "prob")` when `data` also has a
  `predicted` column. Previously this silently created a forecast object
  with duplicate column names, which passed validation and was then
  scored on the wrong column.
  [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md)
  now also rejects data with duplicate column names. To fix affected
  code, remove or rename the stale column before calling
  `as_forecast_<type>()`
  ([\#1199](https://github.com/epiforecasts/scoringutils/issues/1199)).
- Forecast validation now errors when the same forecast unit has
  conflicting observed values. Previously, this passed validation for
  quantile, sample, nominal, ordinal and multivariate sample forecasts,
  and
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  silently returned multiple, wrong score rows for a single forecast.
  This usually means that a column that distinguishes forecasts
  (e.g. the target type) is missing from the data, or was dropped via
  the `forecast_unit` argument. Check the forecast unit with
  [`get_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_unit.md)
  and add the missing column
  ([\#1201](https://github.com/epiforecasts/scoringutils/issues/1201)).
- [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  now errors when `by` contains a metric column
  (e.g. `by = c("model", "wis")`). Previously, this silently returned an
  unsummarised table with duplicate column names. Remove the metric
  column from `by`
  ([\#1204](https://github.com/epiforecasts/scoringutils/issues/1204)).
- [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  now errors with a clear message when there are no score columns to
  summarise (e.g. because every metric in
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  warned and returned nothing). Previously, it returned a data.table
  with duplicate column names
  ([\#1179](https://github.com/epiforecasts/scoringutils/issues/1179)).
- [`get_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/get_pairwise_comparisons.md)
  and
  [`add_relative_skill()`](https://epiforecasts.io/scoringutils/dev/reference/add_relative_skill.md)
  now error when the scores contain more than one distinct score per
  forecast unit and comparator. Previously, such conflicting rows were
  silently included in the comparison. Exact duplicate rows are still
  dropped. Remove the conflicting rows, or summarise the scores to one
  row per forecast unit and comparator first
  ([\#1221](https://github.com/epiforecasts/scoringutils/issues/1221)).
- [`logs_categorical()`](https://epiforecasts.io/scoringutils/dev/reference/scoring-functions-nominal.md)
  now errors when `predicted` has more or fewer columns than there are
  factor levels. Previously, this was only checked for a single
  observation. With several observations, extra columns were silently
  scored meaninglessly and missing columns gave an uninformative
  “subscript out of bounds” error.
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  is unaffected.
  [`rps_ordinal()`](https://epiforecasts.io/scoringutils/dev/reference/rps_ordinal.md),
  which already errored on such input, now gives a clearer error
  ([\#1200](https://github.com/epiforecasts/scoringutils/issues/1200)).
- [`as_forecast_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_sample.md),
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  and
  [`as_forecast_multivariate_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_multivariate_sample.md)
  now error at validation time when `observed` or `predicted` are not
  numeric. Previously, the failure only surfaced later inside
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md),
  as one warning per metric and an effectively empty scores table.
  Convert `observed` and `predicted` to numeric first
  ([\#1211](https://github.com/epiforecasts/scoringutils/issues/1211)).
- [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md)
  for nominal and ordinal forecasts now returns `invisible(NULL)`, as
  documented and as for all other forecast types. Previously, it visibly
  returned the forecast object. Code that used the return value should
  use the forecast object directly
  ([\#1195](https://github.com/epiforecasts/scoringutils/issues/1195)).
- [`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md)
  has a new `type` argument before `counts`. Code that passed `counts`
  by position must now name it,
  e.g. `get_duplicate_forecasts(data, counts = TRUE)`
  ([\#888](https://github.com/epiforecasts/scoringutils/issues/888)).
- scoringutils now requires data.table 1.17.0 or later (previously
  1.16.0)
  ([\#935](https://github.com/epiforecasts/scoringutils/issues/935)). It
  also newly depends on lifecycle (1.0.2 or later)
  ([\#888](https://github.com/epiforecasts/scoringutils/issues/888)).

### Deprecations

- Calling
  [`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md)
  on a plain data.frame without specifying `type` is deprecated and now
  warns. It falls back to guessing type-specific columns from their
  names. Pass `type` (e.g. `type = "quantile"`), or call it on a
  forecast object
  ([\#888](https://github.com/epiforecasts/scoringutils/issues/888)).

### New features

- Added
  [`filter_scores()`](https://epiforecasts.io/scoringutils/dev/reference/filter_scores.md)
  and
  [`impute_missing_scores()`](https://epiforecasts.io/scoringutils/dev/reference/impute_missing_scores.md)
  for handling missing forecasts before summarisation.
  [`filter_scores()`](https://epiforecasts.io/scoringutils/dev/reference/filter_scores.md)
  removes target combinations with insufficient model coverage, while
  [`impute_missing_scores()`](https://epiforecasts.io/scoringutils/dev/reference/impute_missing_scores.md)
  fills in missing scores using configurable strategies (worst, mean,
  NA, or reference model). Both take a strategy function:
  [`filter_to_intersection()`](https://epiforecasts.io/scoringutils/dev/reference/filter_to_intersection.md)
  and
  [`filter_to_include()`](https://epiforecasts.io/scoringutils/dev/reference/filter_to_include.md)
  for filtering, and
  [`impute_worst_score()`](https://epiforecasts.io/scoringutils/dev/reference/impute_worst_score.md),
  [`impute_mean_score()`](https://epiforecasts.io/scoringutils/dev/reference/impute_mean_score.md),
  [`impute_na_score()`](https://epiforecasts.io/scoringutils/dev/reference/impute_na_score.md)
  and
  [`impute_model_score()`](https://epiforecasts.io/scoringutils/dev/reference/impute_model_score.md)
  for imputation. Custom strategies can be supplied too. See
  [`vignette("handling-missing-forecasts")`](https://epiforecasts.io/scoringutils/dev/articles/handling-missing-forecasts.md)
  for details
  ([\#1122](https://github.com/epiforecasts/scoringutils/issues/1122)).
- Added
  [`plot_discrimination()`](https://epiforecasts.io/scoringutils/dev/reference/plot_discrimination.md)
  to visualise the discrimination ability of binary forecasts by
  plotting the distribution of predicted probabilities, stratified by
  the observed outcome. The function requires a `forecast_binary` object
  (created with
  [`as_forecast_binary()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_binary.md))
  ([\#942](https://github.com/epiforecasts/scoringutils/issues/942)).
- Added
  [`get_forecast_type_ids()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_type_ids.md),
  an S3 generic that returns the columns (beyond the forecast unit) that
  identify a unique row for each forecast type.
  [`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md)
  now uses it, and gains a `type` argument (e.g. `type = "quantile"`)
  for use on plain data.frames
  ([\#888](https://github.com/epiforecasts/scoringutils/issues/888)).
- [`get_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/get_pairwise_comparisons.md),
  and therefore
  [`add_relative_skill()`](https://epiforecasts.io/scoringutils/dev/reference/add_relative_skill.md),
  is now substantially faster and uses much less memory. Scores are
  pivoted once into a forecast unit by comparator matrix instead of
  being merged separately for every pair of comparators. Results are
  unchanged
  ([\#1221](https://github.com/epiforecasts/scoringutils/issues/1221),
  thanks to [@annakrystalli](https://github.com/annakrystalli) for the
  analysis and prototype).
- [`add_relative_skill()`](https://epiforecasts.io/scoringutils/dev/reference/add_relative_skill.md)
  no longer runs a statistical test for each pair of comparators by
  default, as it does not return the resulting p-values. This removes
  unnecessary computation and spurious warnings from
  [`wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html) when
  scores are tied. Relative skill scores are unchanged. `test_type` is
  now an explicit argument with default `NULL`, and a test can still be
  requested through it
  ([\#1222](https://github.com/epiforecasts/scoringutils/issues/1222),
  thanks to [@annakrystalli](https://github.com/annakrystalli)).

### Bug fixes

- Fixed
  [`wis()`](https://epiforecasts.io/scoringutils/dev/reference/wis.md),
  [`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
  and `quantile_score(weigh = FALSE)` returning `NaN` for forecasts that
  include the quantile levels 0 and 1 (which form a 100% prediction
  interval). Scores are now finite when the observation falls inside the
  interval, restoring the identity between the WIS and the mean of the
  quantile scores. The unweighted scores are `Inf` when the observation
  falls outside a 100% prediction interval
  ([\#1202](https://github.com/epiforecasts/scoringutils/issues/1202)).
- Fixed
  [`interval_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/interval_coverage.md)
  erroring on quantile levels generated with
  [`seq()`](https://rdrr.io/r/base/seq.html)
  (e.g. `seq(0.05, 0.95, 0.05)`), because quantile levels were matched
  with an exact floating point comparison. They are now rounded to 10
  decimal places before matching, consistent with the rest of the
  package
  ([\#1202](https://github.com/epiforecasts/scoringutils/issues/1202)).
- Fixed
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  for sample-based forecasts producing silently wrong quantiles, or
  erroring, when `probs` was not symmetric around 0.5
  (e.g. `probs = 0.4` or `probs = c(0.1, 0.2)`). Quantiles are now
  computed at exactly the requested `probs` (deduplicated), and missing
  or out-of-range `probs` produce a clear error
  ([\#1196](https://github.com/epiforecasts/scoringutils/issues/1196)).
- Fixed
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  also summarising columns whose names merely contain a metric name.
  Metric columns are now matched by exact name rather than by a regex
  partial match
  ([\#1179](https://github.com/epiforecasts/scoringutils/issues/1179)).
- Fixed
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
  returning wrong values when quantile levels were passed unsorted,
  because predictions and quantile levels became mispaired. Also fixed a
  crash when `na.rm = TRUE` removed all quantile levels on one side of
  the median.
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
  now returns `NA` in this case, consistent with `na.rm = FALSE`
  ([\#1198](https://github.com/epiforecasts/scoringutils/issues/1198)).
- Fixed
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md),
  [`ae_median_sample()`](https://epiforecasts.io/scoringutils/dev/reference/ae_median_sample.md),
  [`se_mean_sample()`](https://epiforecasts.io/scoringutils/dev/reference/se_mean_sample.md)
  and
  [`mad_sample()`](https://epiforecasts.io/scoringutils/dev/reference/mad_sample.md)
  mishandling the documented input for a single observation (a scalar
  `observed` with a vector of samples as `predicted`):
  [`ae_median_sample()`](https://epiforecasts.io/scoringutils/dev/reference/ae_median_sample.md)
  and
  [`se_mean_sample()`](https://epiforecasts.io/scoringutils/dev/reference/se_mean_sample.md)
  silently returned wrong results, while
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md)
  and
  [`mad_sample()`](https://epiforecasts.io/scoringutils/dev/reference/mad_sample.md)
  errored. All sample metrics now treat this input as one forecast with
  N samples, consistent with
  [`crps_sample()`](https://epiforecasts.io/scoringutils/dev/reference/crps_sample.md).
  Also corrected the integer bias formula in the
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md)
  documentation (the code was correct)
  ([\#1197](https://github.com/epiforecasts/scoringutils/issues/1197)).
- Fixed
  [`rps_ordinal()`](https://epiforecasts.io/scoringutils/dev/reference/rps_ordinal.md)
  and
  [`logs_categorical()`](https://epiforecasts.io/scoringutils/dev/reference/scoring-functions-nominal.md)
  returning wrong scores when called directly with a `predicted_label`
  that was not in the order of the factor levels. Scores are now
  invariant to how the columns of `predicted` are labelled. Forecasts
  scored via
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  were unaffected
  ([\#1200](https://github.com/epiforecasts/scoringutils/issues/1200)).
- [`as_forecast_binary()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_binary.md),
  [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md),
  [`brier_score()`](https://epiforecasts.io/scoringutils/dev/reference/scoring-functions-binary.md),
  [`logs_binary()`](https://epiforecasts.io/scoringutils/dev/reference/scoring-functions-binary.md)
  and
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  for binary forecasts now warn when the levels of `observed` are
  `c("1", "0")` or `c("TRUE", "FALSE")`. Predictions are interpreted as
  the probability of the second level, so with these levels they were
  silently read as the probability of “0” or “FALSE”
  ([\#763](https://github.com/epiforecasts/scoringutils/issues/763)).
- Fixed
  [`get_pit_histogram()`](https://epiforecasts.io/scoringutils/dev/reference/get_pit_histogram.md)
  for quantile-based forecasts: it now shows its full warning message
  and actually falls back to the quantiles present in the forecast when
  requested quantiles are missing, instead of returning an empty or
  incorrect result. The rounding warning in
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  now correctly states that quantile levels are rounded to 9 digits
  ([\#1211](https://github.com/epiforecasts/scoringutils/issues/1211)).
- Fixed forecast and scores objects printing spuriously when modified in
  place with `:=`, and added a
  [`print.scores()`](https://epiforecasts.io/scoringutils/dev/reference/print.scores.md)
  method. Subsetting a forecast object with `[` now validates the result
  regardless of its size (previously only subsets with more than 30 rows
  were checked), so invalid subsets of small forecast objects now warn
  ([\#935](https://github.com/epiforecasts/scoringutils/issues/935)).
- Fixed the error message of
  [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md)
  for incomplete nominal and ordinal forecasts, which named the first
  *complete* forecast instead of the first incomplete one
  ([\#1195](https://github.com/epiforecasts/scoringutils/issues/1195)).

### Documentation

- Added a more descriptive explanation of the use of energy and
  variogram scores in the vignette “Scoring multivariate forecasts”,
  including how to pool over forecast horizons from a single origin and
  a multi-model comparison. Added a note explaining where these scores
  cannot be applied to quantile forecasts
  ([\#1193](https://github.com/epiforecasts/scoringutils/issues/1193)).
- Removed the deprecated vignettes `Deprecated-functions` and
  `Deprecated-visualisations`. The code for removed functions
  (`plot_predictions()`, `make_NA()`, `plot_ranges()`,
  `plot_score_table()`, `merge_pred_and_obs()`) can still be found in
  the [git
  history](https://github.com/epiforecasts/scoringutils/tree/d0cd8e2/vignettes)
  ([\#1158](https://github.com/epiforecasts/scoringutils/issues/1158)).

### Internal changes

- Added an internal helper
  [`prepare_forecast_for_scoring()`](https://epiforecasts.io/scoringutils/dev/reference/prepare_forecast_for_scoring.md)
  that consolidates the input preparation steps previously duplicated
  across the
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  methods: cleaning the forecast, validating the metrics and converting
  to a plain `data.table`, plus determining the forecast unit for the
  methods that need it
  ([\#941](https://github.com/epiforecasts/scoringutils/issues/941)).
- Updated the documentation to roxygen2 8.1.0 and fixed an R CMD check
  NOTE on R-devel
  ([\#1230](https://github.com/epiforecasts/scoringutils/issues/1230)).

## scoringutils 2.2.0

CRAN release: 2026-04-05

- [`get_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/get_pairwise_comparisons.md)
  now works with only two models when a baseline is specified, instead
  of requiring at least three
  ([\#1022](https://github.com/epiforecasts/scoringutils/issues/1022)).
- [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  now warns when column names in the input data clash with metric names,
  as these columns are overwritten during scoring
  ([\#382](https://github.com/epiforecasts/scoringutils/issues/382)).
- The print method for multivariate forecasts now displays the
  `joint_across` columns, making it easier to see which variables are
  forecast jointly
  ([\#1043](https://github.com/epiforecasts/scoringutils/issues/1043)).
- Renamed internal functions `assert_dims_ok_point()` and
  `check_dims_ok_point()` to
  [`assert_dims_ok_scalar()`](https://epiforecasts.io/scoringutils/dev/reference/assert_dims_ok_scalar.md)
  and
  [`check_dims_ok_scalar()`](https://epiforecasts.io/scoringutils/dev/reference/check_dims_ok_scalar.md)
  to reflect that they are used by both point and binary forecasts, not
  just point
  ([\#938](https://github.com/epiforecasts/scoringutils/issues/938)).
- Added `forecast_multivariate_point` class for scoring multivariate
  point forecasts with the variogram score. The new
  [`as_forecast_multivariate_point()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_multivariate_point.md)
  constructor takes a `joint_across` argument, matching the pattern of
  [`as_forecast_multivariate_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_multivariate_sample.md).
  The
  [`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
  function now works with both multivariate forecast types
  ([\#1112](https://github.com/epiforecasts/scoringutils/issues/1112)).
- Added the variogram score
  ([`variogram_score_multivariate()`](https://epiforecasts.io/scoringutils/dev/reference/variogram_score_multivariate.md))
  as a default metric for multivariate sample forecasts. The variogram
  score (Scheuerer and Hamill, 2015) evaluates the dependence structure
  of multivariate forecasts and is more sensitive to correlation
  misspecification than the energy score
  ([\#1111](https://github.com/epiforecasts/scoringutils/issues/1111)).
- Fixed
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  dropping the `scale` column for multivariate forecasts when using
  `transform_forecasts(append = TRUE)`. The issue was caused by stale
  `.mv_group_id` values not being recomputed after appending transformed
  data
  ([\#1108](https://github.com/epiforecasts/scoringutils/issues/1108)).
- Fixed a naming inconsistency where the class
  `forecast_sample_multivariate` did not match the constructor
  [`as_forecast_multivariate_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_multivariate_sample.md).
  The class has been renamed to `forecast_multivariate_sample`. The old
  class name is retained in the class vector during the deprecation
  period so `inherits(x, "forecast_sample_multivariate")` still works.
  `is_forecast_sample_multivariate()` is deprecated in favour of
  [`is_forecast_multivariate_sample()`](https://epiforecasts.io/scoringutils/dev/reference/is_forecast.md).
  This also fixes `transform_forecasts(append = TRUE)` which previously
  failed on multivariate sample forecasts
  ([\#1071](https://github.com/epiforecasts/scoringutils/issues/1071)).
- Added support for scoring multivariate forecasts
  ([\#288](https://github.com/epiforecasts/scoringutils/issues/288), big
  thank you to Sam Abbott and Sebastian Funk). You can find detailed
  information in the Vignette “Scoring multivariate forecasts”. There is
  a new forecast type, `forecast_multivariate_sample` and a
  corresponding
  [`as_forecast_multivariate_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_multivariate_sample.md)
  function. To score a multivariate forecast, users are expected to
  provide a `joint_across` argument which specifies the variables which
  are forecast jointly.
- Fixed a small bug with
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md)
  when continuous predictions were equal to observations. These ties
  could lead to incorrect bias scores. New calculations now use
  mid-ranks to deal with ties.
- Removed workaround for
  [distributional](https://pkg.mitchelloharawild.com/distributional/)
  native pipe issue which has now been fixed upstream
  ([\#947](https://github.com/epiforecasts/scoringutils/issues/947)).

## scoringutils 2.1.2

CRAN release: 2025-08-25

- fixed an issue that could arise with small rounding errors in
  quantile-based forecasts. This happened when there were
  quantile_levels like 0.5, and 0.5 + 1e-16 present at the same time.
  `scoringutils` now warns the user of the issue and automatically
  rounds all quantile levels to 10 digits.
- updated a few example plots to comply with an updated ggplot2
  requirement to name labels in
  [`labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
  explicitly.

## scoringutils 2.1.1

CRAN release: 2025-06-25

- The package now depends on R version at least 4.1.0 as a result of
  downstream dependencies.
- Added tolerance for numeric errors when checking that probabilities
  sum to one in ordinal forecasts
  ([\#997](https://github.com/epiforecasts/scoringutils/issues/997))
- Made computation of p-values optional in pairwise comparisons by
  allowing `test_type = NULL` in
  [`compare_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/compare_forecasts.md).
  When `test_type = NULL`, p-values will be `NA`
  ([\#978](https://github.com/epiforecasts/scoringutils/issues/978)).
- Added a dependency on a scoringRules version \>= 1.1.3 which is
  required for ordinal forecasts and the `rps_probs()` function
  ([\#1006](https://github.com/epiforecasts/scoringutils/issues/1006),#1011).
- A bug was fixed in PIT histograms from continuous values
  ([\#1010](https://github.com/epiforecasts/scoringutils/issues/1010)).
  The bug caused all PIT histograms to use the discrete version, even
  with continuous data. In the calculations, values were also rounded
  inappropriately.

## scoringutils 2.1.0

CRAN release: 2025-03-03

Minor spelling / mathematical updates to Scoring rule vignette.
([\#969](https://github.com/epiforecasts/scoringutils/issues/969))

### Package updates

- A bug was fixed where
  [`crps_sample()`](https://epiforecasts.io/scoringutils/dev/reference/crps_sample.md)
  could fail in edge cases.
- All `as_forecast_<type>()` functions now have S3 methods for
  converting from another forecast type to the respective forecast type.
- Implemented a new forecast class, `forecast_ordinal` with appropriate
  metrics. Ordinal forecasts are a form of categorical forecasts. The
  main difference between ordinal and nominal forecasts is that the
  outcome is ordered, rather than unordered.
- Refactored the way that columns get internally renamed in
  `as_forecast_<type>()` functions
  ([\#980](https://github.com/epiforecasts/scoringutils/issues/980))
- The package now correctly specifies a dependency on `data.table` \>=
  1.16.0.

## scoringutils 2.0.0

CRAN release: 2024-10-31

This update represents a major rewrite of the package and introduces
breaking changes. If you want to keep using the older version, you can
download it using
`remotes::install_github("epiforecasts/scoringutils@v1.2")`.

The update aims to make the package more modular and customisable and
overall cleaner and easier to work with. In particular, we aimed to make
the suggested workflows for evaluating forecasts more explicit and
easier to follow (see visualisation below). To do that, we clarified
input formats and made them consistent across all functions. We
refactord many functions to S3-methods and introduced `forecast` objects
with separate classes for different types of forecasts. A new set of
`as_forecast_<type>()` functions was introduced to validate the data and
convert inputs into a `forecast` object (a `data.table` with a
`forecast` class and an additional class corresponding to the forecast
type (see below)). Another major update is the possibility for users to
pass in their own scoring functions into
[`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
We updated and improved all function documentation and added new
vignettes to guide users through the package. Internally, we refactored
the code, improved input checks, updated notifications (which now use
the `cli` package) and increased test coverage.

The most comprehensive documentation for the new package after the
rewrite is the [revised
version](https://drive.google.com/file/d/1URaMsXmHJ1twpLpMl1sl2HW4lPuUycoj/view?usp=drive_link)
of our [original](https://doi.org/10.48550/arXiv.2205.07090)
`scoringutils` paper.

### Package updates

#### `score()`

- The main function of the package is still the function
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
  However, we reworked the function and updated and clarified its input
  requirements.
  - The previous columns “true_value” and “prediction” were renamed.
    [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    now requires columns called “observed” and “predicted” (some
    functions still assume the existence of a `model` column as default
    but this is not a strict requirement). The column `quantile` was
    renamed to `quantile_level` and `sample` was renamed to `sample_id`
  - [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    is now a generic. It has S3 methods for the classes
    `forecast_point`, `forecast_binary`, `forecast_quantile`,
    `forecast_sample`, and `forecast_nominal`, which correspond to the
    different forecast types that can be scored with `scoringutils`.
  - [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    now calls [`na.omit()`](https://rdrr.io/r/stats/na.fail.html) on the
    data, instead of only removing rows with missing values in the
    columns `observed` and `predicted`. This is because `NA` values in
    other columns can also mess up e.g. grouping of forecasts according
    to the unit of a single forecast.
  - [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    and many other functions now require a validated `forecast` object.
    `forecast` objects can be created using the functions
    [`as_forecast_point()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_point.md),
    [`as_forecast_binary()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_binary.md),
    [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md),
    and
    [`as_forecast_sample()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_sample.md)
    (which replace the previous `check_forecast()`). A forecast object
    is a data.table with class `forecast` and an additional class
    corresponding to the forecast type (e.g. `forecast_quantile`).
    [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    now returns objects of class `scores` with a stored attribute
    `metrics` that holds the names of the scoring rules that were used.
    Users can call
    [`get_metrics()`](https://epiforecasts.io/scoringutils/dev/reference/get_metrics.md)
    to access the names of those scoring rules.
  - [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    now returns one score per forecast, instead of one score per sample
    or quantile. For binary and point forecasts, the columns “observed”
    and “predicted” are now removed for consistency with the other
    forecast types.
  - Users can now also use their own scoring rules (making use of the
    `metrics` argument, which takes in a named list of functions).
    Default scoring rules can be accessed using the function
    [`get_metrics()`](https://epiforecasts.io/scoringutils/dev/reference/get_metrics.md),
    which is a a generic with S3 methods for each forecast type. It
    returns a named list of scoring rules suitable for the respective
    forecast object. For example, you could call
    `get_metrics(example_quantile)`. Column names of scores in the
    output of
    [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    correspond to the names of the scoring rules (i.e. the names of the
    functions in the list of metrics).
  - Instead of supplying arguments to
    [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
    to manipulate individual scoring rules users should now manipulate
    the metric list being supplied using
    [`purrr::partial()`](https://purrr.tidyverse.org/reference/partial.html)
    and `select_metric()`. See `?score()` for more information.
  - the CRPS is now reported as decomposition into dispersion,
    overprediction and underprediction.
  - functionality to calculate the Probability Integral Transform (PIT)
    has been deprecated and replaced by functionality to calculate PIT
    histograms, using the
    [`get_pit_histogram()`](https://epiforecasts.io/scoringutils/dev/reference/get_pit_histogram.md)
    function; as part of this change, nonrandomised PITs can now be
    calculated for count data, and this is is done by default

#### Creating a forecast object

- The `as_forecast_<type>()` functions create a forecast object and
  validates it. They also allow users to rename/specify required columns
  and specify the forecast unit in a single step, taking over the
  functionality of
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  in most cases. See `?as_forecast()` for more information.
- Some `as_forecast_<type>()` functions like
  e.g. [`as_forecast_point()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_point.md)
  and
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  have S3 methods for converting from another forecast type to the
  respective forecast type. For example,
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  has a method for converting from a `forecast_sample` object to a
  `forecast_quantile` object by estimating quantiles from the samples.

#### Updated workflows

- An example workflow for scoring a forecast now looks like this:

      forecast_quantile <- as_forecast_quantile(
        example_quantile,
        observed = "observed",
        predicted = "predicted",
        model = "model",
        quantile_level = "quantile_level",
        forecast_unit = c("model", "location", "target_end_date", "forecast_date", "target_type")
      )
      scores <- score(forecast_quantile)

- Overall, we updated the suggested workflows for how users should work
  with the package. The following gives an overview (see the [updated
  paper](https://drive.google.com/file/d/1URaMsXmHJ1twpLpMl1sl2HW4lPuUycoj/view?usp=drive_link)
  for more details). ![package
  workflows](./reference/figures/workflow.png)

#### Input formats

- We standardised input formats both for
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  as well as for the scoring rules exported by `scoreingutils`. The
  following plot gives a overview of the expected input formats for the
  different forecast types in
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
  ![input formats](./reference/figures/required-inputs.png)

- Support for the interval format was mostly dropped (see PR
  [\#525](https://github.com/epiforecasts/scoringutils/issues/525) by
  [@nikosbosse](https://github.com/nikosbosse) and reviewed by
  [@seabbs](https://github.com/seabbs)). The co-existence of the
  quantile and interval format let to a confusing user experience with
  many duplicated functions providing the same functionality. We decided
  to simplify the interface by focusing exclusively on the quantile
  format.

  - The function `bias_range()` was removed (users should now use
    [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
    instead)
  - The function
    [`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
    was made an internal function rather than being exported to users.
    We recommend using
    [`wis()`](https://epiforecasts.io/scoringutils/dev/reference/wis.md)
    instead.

#### (Re-)Validating forecast objects

- To create and validate a new `forecast` object, users can use
  `as_forecast_<type>()`. To revalidate an existing `forecast` object
  users can call
  [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md)
  (which validates the input and returns `invisible(NULL)`.
  [`assert_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/assert_forecast.md)
  is a generic with methods for the different forecast types.
  Alternatively, users can call \``as_forecast_<type>()` again to
  re-validate a forecast object. Simply printing the object will also
  provide some additional information.
- Users can test whether an object is of class `forecast_*()` using the
  function
  [`is_forecast()`](https://epiforecasts.io/scoringutils/dev/reference/is_forecast.md).
  Users can also test for a specific `forecast_*` class using the
  appropriate `is_forecast.forecast_*` method. For example, to check
  whether an object is of class `forecast_quantile`, you would use you
  would use `scoringutils:::is_forecast.forecast_quantile()`.

#### Pairwise comparisons and relative skill

- The functionality for computing pairwise comparisons was now split
  from
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md).
  Instead of doing pairwise comparisons as part of summarising scores, a
  new function,
  [`add_relative_skill()`](https://epiforecasts.io/scoringutils/dev/reference/add_relative_skill.md),
  was introduced that takes summarised scores as an input and adds
  columns with relative skill scores and scaled relative skill scores.
- The function `pairwise_comparison()` was renamed to
  [`get_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/get_pairwise_comparisons.md),
  in line with other `get_`-functions. Analogously,
  `plot_pairwise_comparison()` was renamed to
  [`plot_pairwise_comparisons()`](https://epiforecasts.io/scoringutils/dev/reference/plot_pairwise_comparisons.md).
- Output columns for pairwise comparisons have been renamed to contain
  the name of the metric used for comparing.
- Replaced warnings with errors in `get_pairwise_comparison` to avoid
  returning `NULL`

#### Computing coverage values

- `add_coverage()` was replaced by a new function,
  [`get_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/get_coverage.md).
  This function comes with an updated workflow where coverage values are
  computed directly based on the original data and can then be
  visualised using
  [`plot_interval_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/plot_interval_coverage.md)
  or
  [`plot_quantile_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/plot_quantile_coverage.md).
  An example workflow would be
  `example_quantile |> as_forecast_quantile() |> get_coverage(by = "model") |> plot_interval_coverage()`.

#### Obtaining and plotting forecast counts

- The function `avail_forecasts()` was renamed to
  [`get_forecast_counts()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_counts.md).
  This represents a change in the naming convention where we aim to name
  functions that provide the user with additional useful information
  about the data with a prefix “get\_”. Sees Issue
  [\#403](https://github.com/epiforecasts/scoringutils/issues/403) and
  [\#521](https://github.com/epiforecasts/scoringutils/issues/521) and
  PR [\#511](https://github.com/epiforecasts/scoringutils/issues/511) by
  [@nikosbosse](https://github.com/nikosbosse) and reviewed by
  [@seabbs](https://github.com/seabbs) for details.
  - For clarity, the output column in
    [`get_forecast_counts()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_counts.md)
    was renamed from “Number forecasts” to “count”.
  - [`get_forecast_counts()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_counts.md)
    now also displays combinations where there are 0 forecasts, instead
    of silently dropping corresponding rows.
  - `plot_avail_forecasts()` was renamed
    [`plot_forecast_counts()`](https://epiforecasts.io/scoringutils/dev/reference/plot_forecast_counts.md)
    in line with the change in the function name. The `x` argument no
    longer has a default value, as the value will depend on the data
    provided by the user.

#### Renamed functions

- The function `find_duplicates()` was renamed to
  [`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md).
- Renamed `interval_coverage_quantile()` to
  [`interval_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/interval_coverage.md).
- “range” was consistently renamed to “interval_range” in the code. The
  “range”-format (which was mostly used internally) was renamed to
  “interval”-format
- Renamed `correlation()` to
  [`get_correlations()`](https://epiforecasts.io/scoringutils/dev/reference/get_correlations.md)
  and `plot_correlation()` to
  [`plot_correlations()`](https://epiforecasts.io/scoringutils/dev/reference/plot_correlations.md)

#### Deleted functions

- Removed abs_error and squared_error from the package in favour of
  [`Metrics::ae`](https://rdrr.io/pkg/Metrics/man/ae.html) and
  [`Metrics::se`](https://rdrr.io/pkg/Metrics/man/se.html).[`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md)
  now sorts outputs according to the forecast unit, making it easier to
  spot duplicates. In addition, there is a `counts` option that allows
  the user to display the number of duplicates for each forecast unit,
  rather than the raw duplicated rows.
- Deleted the function `plot_ranges()`. If you want to continue using
  the functionality, you can find the function code
  [here](https://github.com/epiforecasts/scoringutils/issues/462) or in
  the Deprecated-visualisations Vignette.
- Removed the function `plot_predictions()`, as well as its helper
  function `make_NA()`, in favour of a dedicated Vignette that shows
  different ways of visualising predictions. For future reference, the
  function code can be found
  [here](https://github.com/epiforecasts/scoringutils/issues/659) (Issue
  [\#659](https://github.com/epiforecasts/scoringutils/issues/659)) or
  in the Deprecated-visualisations Vignette.
- Removed the function `plot_score_table()`. You can find the code in
  the Deprecated-visualisations Vignette.
- Removed the function `merge_pred_and_obs()` that was used to merge two
  separate data frames with forecasts and observations. We moved its
  contents to a new “Deprecated functions”-vignette.
- Removed `interval_coverage_sample()` as users are now expected to
  convert to a quantile format first before scoring.
- Function
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  was deleted. Instead there is now a `forecast_unit` argument in
  `as_forecast_<type>()` as well as in
  [`get_duplicate_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/get_duplicate_forecasts.md).
- Removed `interval_coverage_dev_quantile()`. Users can still access the
  difference between nominal and actual interval coverage using
  [`get_coverage()`](https://epiforecasts.io/scoringutils/dev/reference/get_coverage.md).
- `pit()`, `pit_sample()` and `plot_pit()` have been removed and
  replaced by functionality to create PIT histograms
  (`pit_histogram_sampel()` and
  [`get_pit_histogram()`](https://epiforecasts.io/scoringutils/dev/reference/get_pit_histogram.md))

#### Function changes

- [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
  changed the way it handles forecasts where the median is missing: The
  median is now imputed by linear interpolation between the innermost
  quantiles. Previously, we imputed the median by simply taking the mean
  of the innermost quantiles.
- In contrast to the previous `correlation` function, `get_correlations`
  doesn’t round correlations by default. Instead, `plot_correlations`
  now has a `digits` argument that allows users to round correlations
  before plotting them. Alternatively, using `dplyr`, you could call
  something like
  `mutate(correlations, across(where(is.numeric), \(x) signif(x, digits = 2)))`
  on the output of `get_correlations`.
- [`wis()`](https://epiforecasts.io/scoringutils/dev/reference/wis.md)
  now errors by default if not all quantile levels form valid prediction
  intervals and returns `NA` if there are missing values. Previously,
  `na.rm` was set to `TRUE` by default, which could lead to unexpected
  results, if users are not aware of this.

#### Internal package updates

- The deprecated `..density..` was replaced with `after_stat(density)`
  in ggplot calls.
- Files ending in “.Rda” were renamed to “.rds” where appropriate when
  used together with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
  or [`readRDS()`](https://rdrr.io/r/base/readRDS.html).
- Added a subsetting `[` operator for scores, so that the score name
  attribute gets preserved when subsetting.
- Switched to using `cli` for condition handling and signalling, and
  added tests for all the `check_*()` and `test_*()` functions. See
  [\#583](https://github.com/epiforecasts/scoringutils/issues/583) by
  [@jamesmbaazam](https://github.com/jamesmbaazam) and reviewed by
  [@nikosbosse](https://github.com/nikosbosse) and
  [@seabbs](https://github.com/seabbs).
- `scoringutils` now requires R \>= 4.0

#### Documentation and testing

- Updates documentation for most functions and made sure all functions
  have documented return statements
- Documentation pkgdown pages are now created both for the stable and
  dev versions.
- Added unit tests for many functions

## scoringutils 1.2.2

CRAN release: 2023-11-29

### Package updates

- `scoringutils` now depends on R 3.6. The change was made since
  packages `testthat` and `lifecycle`, which are used in `scoringutils`
  now require R 3.6. We also updated the Github action CI check to work
  with R 3.6 now.
- Added a new PR template with a checklist of things to be included in
  PRs to facilitate the development and review process

### Bug fixes

- Fixes a bug with
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  where the function only worked with a data.table, but not a data.frame
  as an input.
- The metrics table in the vignette [Details on the metrics implemented
  in
  `scoringutils`](https://epiforecasts.io/scoringutils/articles/metric-details.html)
  had duplicated entries. This was fixed by removing the duplicated
  rows.

## scoringutils 1.2.1

### Package updates

- This minor update fixes a few issues related to gh actions and the
  vignettes displayed at epiforecasts.io/scoringutils. It
  - Gets rid of the preferably package in \_pkgdown.yml. The theme had a
    toggle between light and dark theme that didn’t work properly
  - Updates the gh pages deploy action to v4 and also cleans up files
    when triggered
  - Introduces a gh action to automatically render the Readme from
    Readme.Rmd
  - Removes links to vignettes that have been renamed

## scoringutils 1.2.0

This major release contains a range of new features and bug fixes that
have been introduced in minor releases since `1.1.0`. The most important
changes are:

- Documentation updated to reflect changes since version 1.1.0,
  including new transform and workflow functions.
- New
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  function allows manual setting of forecast unit.
- [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  gains new `across` argument for summarizing across variables. EDIT:
  This has since been removed again in
  [PR](https://github.com/epiforecasts/scoringutils/pull/831)
  [\#831](https://github.com/epiforecasts/scoringutils/issues/831).
- New
  [`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
  and
  [`log_shift()`](https://epiforecasts.io/scoringutils/dev/reference/log_shift.md)
  functions allow forecast transformations. See the documentation for
  [`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
  for more details and an example use case.
- Input checks and test coverage improved for bias functions.
- Bug fix in `get_prediction_type()` for integer matrix input.
- Links to scoringutils paper and citation updates.
- Warning added in
  [`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
  for small interval ranges.
- Linting updates and improvements.

Thanks to [@nikosbosse](https://github.com/nikosbosse),
[@seabbs](https://github.com/seabbs), and
[@sbfnk](https://github.com/sbfnk) for code and review contributions.
Thanks to [@bisaloo](https://github.com/bisaloo) for the suggestion to
use a linting GitHub Action that only triggers on changes, and
[@adrian-lison](https://github.com/adrian-lison) for the suggestion to
add a warning to
[`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
if the interval range is between 0 and 1.

### Package updates

- The documentation was updated to reflect the recent changes since
  `scoringutils 1.1.0`. In particular, usage of the functions
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md),
  `check_forecasts()` and
  [`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
  are now documented in the Vignettes. The introduction of these
  functions enhances the overall workflow and help to make the code more
  readable. All functions are designed to be used together with the pipe
  operator. For example, one can now use something like the following:

``` r

example_quantile |>
  set_forecast_unit(c("model", "location", "forecast_date", "horizon", "target_type")) |>
  check_forecasts() |>
  score()
```

Documentation for the
[`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
has also been extended. This functions allows the user to easily add
transformations of forecasts, as suggested in the paper [“Scoring
epidemiological forecasts on transformed
scales”](https://www.medrxiv.org/content/10.1101/2023.01.23.23284722v1).
In an epidemiological context, for example, it may make sense to apply
the natural logarithm first before scoring forecasts, in order to obtain
scores that reflect how well models are able to predict exponential
growth rates, rather than absolute values. Users can now do something
like the following to score a transformed version of the data in
addition to the original one:

``` r

data <- example_quantile[true_value > 0, ]
data |>
  transform_forecasts(fun = log_shift, offset = 1) |>
  score() |>
  summarise_scores(by = c("model", "scale"))
```

Here we use the
[`log_shift()`](https://epiforecasts.io/scoringutils/dev/reference/log_shift.md)
function to apply a logarithmic transformation to the forecasts. This
function was introduced in `scoringutils 1.1.2` as a helper function
that acts just like [`log()`](https://rdrr.io/r/base/Log.html), but has
an additional argument `offset` that can add a number to every
prediction and observed value before applying the log transformation.

### Feature updates

- Made `check_forecasts()` and
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  pipeable (see issue
  [\#290](https://github.com/epiforecasts/scoringutils/issues/290)).
  This means that users can now directly use the output of
  `check_forecasts()` as input for
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
  As
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  otherwise runs `check_forecasts()` internally anyway this simply makes
  the step explicit and helps writing clearer code.

## scoringutils 1.1.7

Release by [@seabbs](https://github.com/seabbs) in
[\#305](https://github.com/epiforecasts/scoringutils/issues/305).
Reviewed by [@nikosbosse](https://github.com/nikosbosse) and
[@sbfnk](https://github.com/sbfnk).

### Breaking changes

- The `prediction_type` argument of
  [`get_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/get_forecast_unit.md)
  has been changed dropped. Instead a new internal function
  `prediction_is_quantile()` is used to detect if a quantile variable is
  present. Whilst this is an internal function it may impact some users
  as it is accessible via \`find_duplicates().

### Package updates

- Made imputation of the median in `bias_range()` and
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
  more obvious to the user as this may cause unexpected behaviour.
- Simplified `bias_range()` so that it uses
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md)
  internally.
- Added additional input checks to `bias_range()`,
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md),
  and `check_predictions()` to make sure that the input is valid.
- Improve the coverage of unit tests for `bias_range()`,
  [`bias_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/bias_quantile.md),
  and
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md).
- Updated pairwise comparison unit tests to use more realistic data.

### Bug fixes

- Fixed a bug in `get_prediction_type()` which led to it being unable to
  correctly detect integer (instead categorising them as continuous)
  forecasts when the input was a matrix. This issue impacted
  [`bias_sample()`](https://epiforecasts.io/scoringutils/dev/reference/bias_sample.md)
  and also
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  when used with integer forecasts resulting in lower bias scores than
  expected.

## scoringutils 1.1.6

### Feature updates

- Added a new argument, `across`, to
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md).
  This argument allows the user to summarise scores across different
  forecast units as an alternative to specifying `by`. See the
  documentation for
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  for more details and an example use case.

## scoringutils 1.1.5

### Feature updates

- Added a new function,
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  that allows the user to set the forecast unit manually. The function
  removes all columns that are not relevant for uniquely identifying a
  single forecast. If not done manually, `scoringutils` attempts to
  determine the unit of a single automatically by simply assuming that
  all column names are relevant to determine the forecast unit. This can
  lead to unexpected behaviour, so setting the forecast unit explicitly
  can help make the code easier to debug and easier to read (see issue
  [\#268](https://github.com/epiforecasts/scoringutils/issues/268)).
  When used as part of a workflow,
  [`set_forecast_unit()`](https://epiforecasts.io/scoringutils/dev/reference/set_forecast_unit.md)
  can be directly piped into `check_forecasts()` to check everything is
  in order.

## scoringutils 1.1.4

### Package updates

- Added links to the scoringutils paper [Evaluating Forecasts with
  scoringutils in R](https://arxiv.org/abs/2205.07090) to the package.
- Updated citation formatting to comply with newer standards.

## scoringutils 1.1.3

### Package updates

- Added a warning to
  [`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
  if the interval range is between 0 and 1. Thanks to
  [@adrian-lison](https://github.com/adrian-lison) (see
  [\#277](https://github.com/epiforecasts/scoringutils/issues/277)) for
  the suggestion.

### Package updates

- Switched to a linting GitHub Action that only triggers on changes.
  Inspired by [@bisaloo](https://github.com/bisaloo) recent contribution
  to the [`epinowcast`
  package](https://github.com/epinowcast/epinowcast/pull/220).
- Updated package linters to be more extensive. Inspired by
  [@bisaloo](https://github.com/bisaloo) recent contribution to the
  [`epinowcast`
  package](https://github.com/epinowcast/epinowcast/pull/220).
- Resolved all flagged linting issues across the package.

## scoringutils 1.1.2

### Feature updates

- Added a new function,
  [`transform_forecasts()`](https://epiforecasts.io/scoringutils/dev/reference/transform_forecasts.md)
  to make it easy to transform forecasts before scoring them, as
  suggested in Bosse et al. (2023),
  <https://www.medrxiv.org/content/10.1101/2023.01.23.23284722v1>.
- Added a function,
  [`log_shift()`](https://epiforecasts.io/scoringutils/dev/reference/log_shift.md)
  that implements the default transformation function. The function
  allows to add an offset before applying the logarithm.

## scoringutils 1.1.1

- Added a small change to
  [`interval_score()`](https://epiforecasts.io/scoringutils/dev/reference/interval_score.md)
  which explicitly converts the logical vector to a numeric one. This
  should happen implicitly anyway, but is now done explicitly in order
  to avoid issues that may come up if the input vector has a type that
  doesn’t allow the implicit conversion.

## scoringutils 1.1.0

CRAN release: 2023-01-30

A minor update to the package with some bug fixes and minor changes.

### Feature updates

### Package updates

- Removed the on attach message which warned of breaking changes in
  `1.0.0`.
- Renamed the `metric` argument of
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  to `relative_skill_metric`. This argument is now deprecated and will
  be removed in a future version of the package. Please use the new
  argument instead.
- Updated the documentation for
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  and related functions to make the soft requirement for a `model`
  column in the input data more explicit.
- Updated the documentation for
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md),
  `pairwise_comparison()` and
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
  to make it clearer what the unit of a single forecast is that is
  required for computations
- Simplified the function `plot_pairwise_comparison()` which now only
  supports plotting mean score ratios or p-values and removed the hybrid
  option to print both at the same time.

### Bug fixes

- Missing baseline forecasts in `pairwise_comparison()` now trigger an
  explicit and informative error message.
- The requirements table in the getting started vignette is now correct.
- Added support for an optional `sample` column when using a quantile
  forecast format. Previously this resulted in an error.

## scoringutils 1.0.0

CRAN release: 2022-05-13

Major update to the package and most package functions with lots of
breaking changes.

### Feature updates

- New and updated Readme and vignette.
- The proposed scoring workflow was reworked. Functions were changed so
  they can easily be piped and have simplified arguments and outputs.

#### New functions and function changes

- The function `eval_forecasts()` was replaced by a function
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  with a much reduced set of function arguments.
- Functionality to summarise scores and to add relative skill scores was
  moved to a function
  [`summarise_scores()`](https://epiforecasts.io/scoringutils/dev/reference/summarise_scores.md)
- New function `check_forecasts()` to analyse input data before scoring
- New function `correlation()` to compute correlations between different
  metrics
- New function `add_coverage()` to add coverage for specific central
  prediction intervals.
- New function `avail_forecasts()` allows to visualise the number of
  available forecasts.
- New function `find_duplicates()` to find duplicate forecasts which
  cause an error.
- All plotting functions were renamed to begin with `plot_`. Arguments
  were simplified.
- The function `pit()` now works based on data.frames. The old `pit`
  function was renamed to `pit_sample()`. PIT p-values were removed
  entirely.
- The function `plot_pit()` now works directly with input as produced by
  `pit()`
- Many data-handling functions were removed and input types for
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  were restricted to sample-based, quantile-based or binary forecasts.
- The function
  [`brier_score()`](https://epiforecasts.io/scoringutils/dev/reference/scoring-functions-binary.md)
  now returns all brier scores, rather than taking the mean before
  returning an output.
- `crps()`, `dss()` and `logs()` were renamed to
  [`crps_sample()`](https://epiforecasts.io/scoringutils/dev/reference/crps_sample.md),
  [`dss_sample()`](https://epiforecasts.io/scoringutils/dev/reference/dss_sample.md),
  and
  [`logs_sample()`](https://epiforecasts.io/scoringutils/dev/reference/logs_sample.md)

#### Bug fixes

- Testing was expanded
- Minor bugs were fixed, for example a bug in the
  [`as_forecast_quantile()`](https://epiforecasts.io/scoringutils/dev/reference/as_forecast_quantile.md)
  function (<https://github.com/epiforecasts/scoringutils/pull/223>)

#### Package data updated

- Package data is now based on forecasts submitted to the European
  Forecast Hub
  (<https://github.com/european-modelling-hubs/covid19-forecast-hub-europe_archive>).
- All example data files were renamed to begin with `example_`.
- A new data set, `summary_metrics` was included that contains a summary
  of the metrics implemented in `scoringutils`.

### Other breaking changes

- The ‘sharpness’ component of the weighted interval score was renamed
  to dispersion. This was done to make it more clear what the component
  represents and to maintain consistency with what is used in other
  places.

## scoringutils 0.1.8

### Feature updates

- Added a function `check_forecasts()` that runs some basic checks on
  the input data and provides feedback.

## scoringutils 0.1.7.2

CRAN release: 2021-07-21

### Package updates

- Minor bug fixes (previously, ‘interval_score’ needed to be among the
  selected metrics).
- All data.tables are now returned as `table[]` rather than as `table`,
  such that they don’t have to be called twice to display the contents.

## scoringutils 0.1.7

CRAN release: 2021-07-14

### Feature updates

- Added a function, `pairwise_comparison()` that runs pairwise
  comparisons between models on the output of `eval_forecasts()`
- Added functionality to compute relative skill within
  `eval_forecasts()`.
- Added a function to visualise pairwise comparisons.

### Package updates

- The WIS definition change introduced in version 0.1.5 was partly
  corrected such that the difference in weighting is only introduced
  when summarising over scores from different interval ranges.
- “sharpness” was renamed to ‘mad’ in the output of \[score()\] for
  sample-based forecasts.

## scoringutils 0.1.

### Feature updates

- `eval_forecasts()` can now handle a separate forecast and truth data
  set as as input.
- `eval_forecasts()` now supports scoring point forecasts along side
  quantiles in a quantile-based format. Currently the only metric used
  is the absolute error.

### Package updates

- Many functions, especially `eval_forecasts()` got a major rewrite.
  While functionality should be unchanged, the code should now be easier
  to maintain
- Some of the data-handling functions got renamed, but old names are
  supported as well for now.

## scoringutils 0.1.5

### Package updates

- Changed the default definition of the weighted interval score.
  Previously, the median prediction was counted twice, but is no only
  counted once. If you want to go back to the old behaviour, you can
  call the interval_score function with the argument
  `count_median_twice = FALSE`.

## scoringutils 0.1.4

CRAN release: 2020-11-17

### Feature updates

- Added basic plotting functionality to visualise scores. You can now
  easily obtain diagnostic plots based on scores as produced by `score`.
- `correlation_plot()` shows correlation between metrics.
- `plot_ranges()` shows contribution of different prediction intervals
  to some chosen metric.
- [`plot_heatmap()`](https://epiforecasts.io/scoringutils/dev/reference/plot_heatmap.md)
  visualises scores as heatmap.
- `plot_score_table()` shows a coloured summary table of scores.

### package updates

- Renamed “calibration” to “coverage”.
- Renamed “true_values” to “true_value” in data.frames.
- Renamed “predictions” to “prediction” in data.frames.
- Renamed “is_overprediction” to “overprediction”.
- Renamed “is_underprediction” to “underprediction”.

## scoringutils 0.1.3

### (Potentially) Breaking changes

- The by argument in `score` now has a slightly changed meaning. It now
  denotes the lowest possible grouping unit, i.e. the unit of one
  observation and needs to be specified explicitly. The default is now
  `NULL`. The reason for this change is that most metrics need scoring
  on the observation level and this the most consistent implementation
  of this principle. The pit function receives its grouping now from
  `summarise_by`. In a similar spirit, `summarise_by` has to be
  specified explicitly and e.g. doesn’t assume anymore that you want
  ‘range’ to be included.
- For the interval score, `weigh = TRUE` is now the default option.
- Renamed true_values to true_value and predictions to prediction.

### Feature updates

- Updated quantile evaluation metrics in `score`. Bias as well as
  calibration now take all quantiles into account.
- Included option to summarise scores according to a `summarise_by`
  argument in
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  The summary can return the mean, the standard deviation as well as an
  arbitrary set of quantiles.
- [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
  can now return pit histograms.
- Switched to `ggplot2` for plotting.

## scoringutils 0.1.2

### (Potentially) Breaking changes

- All scores in score were consistently renamed to lower case.
  `Interval_score` is now `interval_score`, `CRPS` is now `crps` etc.

### Feature updates

- Included support for grouping scores according to a vector of column
  names in
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
- Included support for passing down arguments to lower-level functions
  in
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md)
- Included support for three new metrics to score quantiles with
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md):
  bias, sharpness and calibration

### Package updates

- Example data now has a horizon column to illustrate the use of
  grouping.
- Documentation updated to explain the above listed changes.

## scoringutils 0.1.1

### Feature updates

- Included support for a long as well as wide input formats for quantile
  forecasts that are scored with
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).

### Package updates

- Updated documentation for the
  [`score()`](https://epiforecasts.io/scoringutils/dev/reference/score.md).
- Added badges to the `README`.
