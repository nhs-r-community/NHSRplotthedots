
<!-- README.md is generated from README.Rmd. Please edit that file -->

<p>

<img src="man/figures/hex-logo.png" alt="NHSRplotthedots logo" align="left" width="120" />
<a href="https://nhsrcommunity.com/"><img src="https://nhs-r-community.github.io/assets/logo/nhsr-logo.png" alt="NHS-R Community website" align="right" width="200" /></a>
</p>

<br clear="both" />

# NHSRplotthedots

<!-- badges: start -->

[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![R-CMD-check](https://github.com/nhs-r-community/NHSRplotthedots/workflows/R-CMD-check/badge.svg)](https://github.com/nhs-r-community/NHSRplotthedots/actions)
[![Codecov test
coverage](https://codecov.io/gh/nhs-r-community/NHSRplotthedots/branch/main/graph/badge.svg)](https://app.codecov.io/gh/nhs-r-community/NHSRplotthedots?branch=main)
[![CRAN
status](https://www.r-pkg.org/badges/version/NHSRplotthedots)](https://CRAN.R-project.org/package=NHSRplotthedots)
[![downloads](https://cranlogs.r-pkg.org/badges/grand-total/NHSRplotthedots)](https://CRAN.R-project.org/package=NHSRplotthedots)
<!-- badges: end -->

This package is built by the [NHS-R
community](https://nhsrcommunity.com) to provide tools for drawing
statistical process control (SPC) charts. This package supports NHS
England’s [‘Making Data
Count’](https://www.england.nhs.uk/publication/making-data-count/)
programme, and allows users to draw XmR charts, use change points, and
apply rules with summary indicators for when rules are breached.

Please be aware that this package is in the early stages of development,
and features may change.

## Installation

``` r
# install from CRAN
install.packages("NHSRplotthedots")

# Or install the development version from GitHub using {remotes} package:
# install.packages("remotes")
remotes::install_github("https://github.com/nhs-r-community/NHSRplotthedots", 
build_vignettes = TRUE)
```

## Tip!

If any charts that you are creating don’t have the variation flags in
the top right and instead are a `c` this because you are running the old
version v0.1 of the package. Please install the latest version v0.2 to
resolve this.

# Overview

Welcome to the NHS-R community’s package for building a specific type of
statistical process control (SPC) chart, the XmR chart. The package
supports the NHS’s [‘Making Data
Count’](https://www.england.nhs.uk/publication/making-data-count/)
programme. The programme encourages boards, managers, and analyst teams
to present data in ways that show change over time and drive better
understanding of indicators than ‘RAG’ (red, amber, green) rated board
reports often present.

The help files and vignettes within this package tell you more about the
possible options for controlling the charts, but below are some simple
examples of the type of chart the package produces. We will use the
`ae_attendances` dataset from the `NHSRdatasets` package and a bit of
`dplyr` code to select some organisations.

``` r
library(NHSRplotthedots)
library(NHSRdatasets)
library(dplyr)

sub_set <- ae_attendances |>
  filter(org_code == "RQM", type == 1, period < as.Date("2018-04-01"))

sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease"
  )
```

<img src="man/figures/README-example1-1.png" alt="An SPC chart of 4-hour wait breaches at RQM each month, from April 2016 to March 2018. Two points, December 2016 and January 2017, are above the upper process limit and are coloured orange for concern. May and June 2016 are coloured blue for improvement. The other points are grey for common cause." width="100%" />

This plot is ok on its own, but we can specify more control options if
we explicitly pass it on to the `plot()` function

``` r
sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease"
  ) |>
  plot(
    y_axis_label = "4-hour wait breaches",
    main_title = "SPC of A&E waiting time breaches for RQM"
  )
```

<img src="man/figures/README-example-with-plot-1.png" alt="The same SPC chart, with a title and y axis label that describe the data more clearly." width="100%" />

or, equivalently:

``` r
sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease"
  ) |>
  ptd_create_ggplot(
    y_axis_label = "4-hour wait breaches",
    main_title = "SPC of A&E waiting time breaches for RQM"
  )
```

<img src="man/figures/README-example-ptd_create_ggplot-1.png" alt="An SPC chart that is identical to the previous one, made with ptd_create_ggplot()." width="100%" />

You can also use the `summary()` function to get some basic statistics
about your SPC data frame. The function prints the SPC options, and then
returns the summarised results as a table:

``` r
summary_df <- sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease",
    target = 1200
  ) |>
  summary()
#> Plot the Dots SPC options:
#> ================================
#> value_field:          'breaches'
#> date_field:           'period'
#> facet_field:          not set
#> rebase:               not set
#> fix_after_n_points:   not set
#> improvement_direction:'decrease'
#> target:               '1200'
#> trajectory:           not set
#> screen_outliers:      'TRUE'
#> --------------------------------
```

You could assign this summary table to a variable and use it later:

``` r
# base R -----------------
summary_df$variation_type
#> [1] "common_cause"
summary_df$assurance_type
#> [1] "inconsistent"

# tidyverse -----------------
summary_df |>
  select(variation_type) |>
  pull()
#> [1] "common_cause"

summary_df |>
  select(assurance_type) |>
  pull()
#> [1] "inconsistent"
```

### Interactive plots with Plotly

It’s also possible to generate interactive plots using the `plotly`
package by replacing the call to `plot` with `ptd_create_plotly()`. This
function takes the same arguments as `plot`/`ptd_create_ggplot()`.

``` r
sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease"
  ) |>
  ptd_create_plotly(
    y_axis_label = "4-hour wait breaches",
    main_title = "SPC of A&E waiting time breaches for RQM"
  )
```

### Adding annotations for mean and process limits

The package (in development and will be available from later releases)
supports annotating the values of the mean and the upper and lower
process limits on a secondary (right-hand side) y axis, if this is
helpful for you and your audience.

The way to achieve this is to turn on the `label_limits` option:

``` r
sub_set |>
  ptd_spc(
    value_field = breaches,
    date_field = period,
    improvement_direction = "decrease"
  ) |>
  ptd_create_ggplot(
    y_axis_label = "4-hour wait breaches",
    main_title = "SPC of A&E waiting time breaches for RQM",
    label_limits = TRUE
  )
```

<img src="man/figures/README-limits-example-1.png" alt="The same SPC chart, with values labelled on the right: 2,350 for the upper process limit, 1,545 for the mean and 740 for the lower process limit." width="100%" />

If you have rebased the chart, the mean and process limit annotations
will only show for the most recent section.

## Getting help

To find out more about the `ptd_spc()` function, you can view the help
with:

``` r
?ptd_spc
```

when the package is loaded. Otherwise type in the console:

``` r
??ptd_spc
```

Details on the extra plot controls can be found using:

``` r
?ptd_create_ggplot
```

To view the vignette (worked example), use:

``` r
vignette("intro", package = "NHSRplotthedots")

vignette(package = "NHSRplotthedots")
```

## Contributing

Please see our [guidance on how to
contribute](https://tools.nhsrcommunity.com/contribution.html).

This project is released with a Contributor [Code of
Conduct](https://github.com/nhs-r-community/NHSRplotthedots/blob/main/CODE_OF_CONDUCT.md).
By contributing to this project, you agree to abide by its terms.

The simplest way to contribute is to raise an issue detailing the
feature or functionality you would like to see added, or any unexpected
behaviour or bugs you have experienced.
