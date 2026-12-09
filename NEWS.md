# NHSRplotthedots (development version)

## New features
* `ptd_spc()` now warns if there are missing values in `value_field`, because they can hide special cause signals or cause an error. Remove these rows first, for example with `tidyr::drop_na()` (#156).
* `ptd_spc()` now warns if rare events mean that the process limits are equal to the mean, because most points may then be flagged as special cause. Consider using a chart of the time between events (a T chart) instead (#254).

## Bugfixes
* Process limits and assurance are now calculated correctly when all of the values are the same. Previously the limits were `NaN` (#252).
* `ptd_create_ggplot()` no longer adds limit labels to faceted plots, because they could show the limits of a different facet. Using `label_limits = TRUE` with facets now gives a warning (#256).
* The warning and plot caption about groups of fewer than 12 points no longer appear for groups of exactly 12 points (#224).
* `ptd_create_plotly()` now uses the `colours` argument. Previously it always used the default colours (#262).
* The legend in `ptd_create_plotly()` now matches `ptd_create_ggplot()`, for example "Common Cause" instead of "common_cause" (#177).
* Icons are no longer stretched in `ptd_create_plotly()`, and are spaced in the same way as `ptd_create_ggplot()`. They also no longer have a white square behind them in any chart (#263).

# NHSRplotthedots 0.2.3

This is a maintenance release, with no user-facing changes.

* Fixed a unit test that failed with recent versions of 'ggplot2' (#246, #249).
* Replaced the 'magrittr' pipe with the base R pipe in internal code and vignettes, removed the 'magrittr' dependency, and resolved lint warnings (#189, #247).

# NHSRplotthedots 0.2.2

This second version of 'Plot the Dots' adds new features and bugfixes to the original version.  They are summarised below:

## New features
* Improved icons added for both variation and assurance types.
* Ploty implementation added with `ptd_create_plotly()`
* Process limits and mean can now be annotated on the right of the plot with `ptd_create_ggplot(... label_limits = TRUE)`.

## Bugfixes
* Fixed an issue where points on opposite sides of the mean could incorrectly trigger "2-in-3" special-cause flags (issue #143).
* Fixed an issue where trends of 7 points were coloured differently depending on whether they are increasing or decreasing (issue #167).
* Fixed an issue where trends of 7 points crossing the mean are coloured incorrectly (issue #171)
* Standardised icon and point colours with the MDC team PowerBI team (issue #196).

# NHSRplotthedots 0.1.0

This is first release for the NHS-R Community's 'Plot the Dots' package.  This supports NHS England and NHS Improvement's 'Making Data Count' campaign which encourages the use of run charts and statistical process control charts for more informed decision making.  This package creates methods for XmR charts, with consideration for multiple indicators with facets, 'rebasing', and applying rules sets with summary indicators.  This package is for use across the NHS, augmenting existing tools in SQL and MS Excel.
