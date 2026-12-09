library(testthat)

icons <- list.files(
  system.file("icons", package = "NHSRplotthedots"),
  pattern = "svg$",
  recursive = TRUE,
  full.names = TRUE
)

test_that("all of the icons are found", {
  expect_length(icons, 11)
})

test_that("icons have a viewBox, so that browsers keep their proportions", {
  for (icon in icons) {
    svg <- paste(readLines(icon, warn = FALSE), collapse = "")
    expect_match(svg, 'viewBox="0 0 378 378"', fixed = TRUE, info = basename(icon))
  }
})

test_that("icons are transparent outside of the circle, and white inside", {
  for (icon in icons) {
    # an array of height x width x (red, green, blue, alpha)
    image <- rsvg::rsvg(icon, width = 100)

    corners <- image[c(1, 100), c(1, 100), 4]
    expect_equal(max(corners), 0, info = basename(icon))

    # just inside the bottom of the circle
    expect_equal(image[80, 50, ], rep(1, 4), info = basename(icon))
  }
})
