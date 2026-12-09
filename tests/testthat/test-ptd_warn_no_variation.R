library(testthat)

warning_message <- "Some groups have no variation left after screening for outliers"

# one event in 20 months
rare <- c(rep(0, 15), 1, rep(0, 4))
# values that vary, without any outliers
varied <- rep(c(4, 6), 10)

spc <- function(y, ...) {
  d <- data.frame(
    x = rep(seq(as.Date("2020-01-01"), by = "month", length.out = 20), length(y) / 20),
    y = y,
    f = rep(letters[seq_len(length(y) / 20)], each = 20)
  )
  ptd_spc(d, "y", "x", ...)
}

test_that("it warns once if rare events leave no variation", {
  w <- capture_warnings(s <- spc(rare))

  expect_length(w, 1)
  expect_match(w, warning_message, fixed = TRUE)
  expect_match(w, "(a T chart)", fixed = TRUE)

  # the calculations are not changed
  expect_equal(s$lpl, rep(0.05, 20))
  expect_equal(s$upl, rep(0.05, 20))
})

test_that("it does not warn if the values vary", {
  expect_no_warning(spc(varied))
})

test_that("it does not warn if all of the values are the same", {
  expect_no_warning(spc(rep(0, 20)))
  expect_no_warning(spc(rep(0.1, 20)))
})

test_that("it does not warn if outliers are not screened", {
  expect_no_warning(spc(rare, screen_outliers = FALSE))
})

test_that("it checks each facet separately", {
  expect_warning(spc(c(varied, rare), facet_field = "f"), warning_message, fixed = TRUE)
  # each facet is constant, but the facets are different
  expect_no_warning(spc(rep(c(0, 5), each = 20), facet_field = "f"))
})

test_that("it checks each rebase group separately", {
  withr::local_options(ptd_spc.warning_threshold = 0)

  # a single step change leaves no variation, unless it is rebased
  step <- rep(c(0, 5), each = 10)
  expect_warning(spc(step), warning_message, fixed = TRUE)
  expect_no_warning(spc(step, rebase = as.Date("2020-11-01")))

  # the event is in the second group
  expect_warning(spc(rare, rebase = as.Date("2020-09-01")), warning_message, fixed = TRUE)
})

test_that("it only checks the points used to calculate the limits", {
  # the event is after the limits are fixed
  expect_no_warning(spc(rare, fix_after_n_points = 12))
  # the event is before the limits are fixed
  expect_warning(spc(rev(rare), fix_after_n_points = 12), warning_message, fixed = TRUE)
})

test_that("it does not fail if a group only has one point", {
  withr::local_options(ptd_spc.warning_threshold = 0)

  expect_no_warning(spc(varied, rebase = as.Date("2021-08-01")))
})
