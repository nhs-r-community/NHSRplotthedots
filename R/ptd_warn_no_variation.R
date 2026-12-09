#' Warn About Groups With No Variation (internal function)
#'
#' Warns if the process limits of any group (facet and rebase combined) are
#' equal, even though the values used to calculate them are not all the same.
#' This happens when every moving range that isn't zero is screened out as an
#' outlier, which is usually because the data is about rare events. Most of the
#' points are then outside of the limits, and flagged as special cause.
#'
#' There is no warning if all of the values are the same, because none of the
#' points used to calculate the limits are outside of them.
#'
#' @param .data A data frame created by `ptd_spc_standard()`
#' @returns The original data frame, unchanged
#'
#' @noRd
ptd_warn_no_variation <- function(.data) {
  groups <- .data |>
    dplyr::group_by(.data$f, .data$rebase_group) |>
    dplyr::summarise(
      limits_equal = dplyr::first(.data$lpl) == dplyr::first(.data$upl),
      values_vary = dplyr::n_distinct(.data$fix_y, na.rm = TRUE) > 1,
      .groups = "drop"
    )

  # the limits can be missing, e.g. if a group only has one point
  if (any(groups$limits_equal & groups$values_vary, na.rm = TRUE)) {
    warning(
      "Some groups have no variation left after screening for outliers, ",
      "so their process limits are equal to the mean and most points may be flagged as special cause. ",
      "If most of your values are zero, consider using a chart of the time between events ",
      "(a T chart) instead.",
      call. = FALSE
    )
  }

  .data
}
