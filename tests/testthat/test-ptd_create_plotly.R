library(mockery)

test_that("ptd_create_plotly returns a plotly object", {
  mock_plot <- list(
    data = list(
      short_group_warnings = TRUE
    )
  )

  m_ptd_create_ggplot <- mock(mock_plot)
  m_ptd_get_icons <- mock(list(icon = c("icon_1", "icon_2")))
  m_read_svg_as_b64 <- mock("icon_1.svg", "icon_2.svg")
  m_ggplotly <- mock("plotly")
  m_ptd_plotly_fix_tooltips <- mock("plotly_fixed_tooltips")
  m_layout <- mock()

  stub(ptd_create_plotly, "ptd_spc_colours", "colours")
  stub(ptd_create_plotly, "ptd_create_ggplot", m_ptd_create_ggplot)
  stub(ptd_create_plotly, "ptd_get_icons", m_ptd_get_icons)
  stub(ptd_create_plotly, "read_svg_as_b64", m_read_svg_as_b64)
  stub(ptd_create_plotly, "plotly::ggplotly", m_ggplotly)
  stub(ptd_create_plotly, "ptd_plotly_fix_tooltips", m_ptd_plotly_fix_tooltips)
  stub(ptd_create_plotly, "ptd_plotly_fix_legend", identity)
  stub(ptd_create_plotly, "plotly::layout", m_layout)

  actual <- ptd_create_plotly(
    "data",
    main_title = "title",
    x_axis_label = "x_axis_label",
    y_axis_label = "y_axis_label"
  )

  expect_called(m_ptd_create_ggplot, 1)
  expect_args(
    m_ptd_create_ggplot,
    1,
    "data",
    point_size = 4,
    percentage_y_axis = FALSE,
    main_title = "title",
    x_axis_label = "x_axis_label",
    y_axis_label = "y_axis_label",
    fixed_x_axis_multiple = TRUE,
    fixed_y_axis_multiple = TRUE,
    x_axis_date_format = "%d/%m/%y",
    x_axis_breaks = NULL,
    y_axis_breaks = NULL,
    icons_size = 0.15,
    icons_position = "none",
    colours = "colours",
    theme_override = NULL,
    break_lines = c("both", "limits", "process", "none")
  )

  expect_called(m_ptd_plotly_fix_tooltips, 1)
  expect_args(m_ptd_plotly_fix_tooltips, 1, "plotly")

  expect_called(m_ptd_get_icons, 1)
  expect_args(m_ptd_get_icons, 1, "data")

  expect_called(m_read_svg_as_b64, 2)
  expect_args(m_read_svg_as_b64, 1, "icon_1", 1, 2, "right")
  expect_args(m_read_svg_as_b64, 2, "icon_2", 2, 2, "right")

  expect_called(m_ggplotly, 1)
  expect_args(m_ggplotly, 1, mock_plot)

  expect_called(m_layout, 1)
  expect_args(
    m_layout,
    1,
    "plotly_fixed_tooltips",
    hovermode = "x unified",
    legend = list(
      orientation = "h",
      xanchor = "center",
      x = 0.5,
      y = -0.6
    ),
    annotations = list(
      x = 1,
      y = -0.3,
      text = paste(
        "Some trial limits created by groups of fewer than 12 points exist.",
        "These will become more reliable as more data is added.",
        sep = "\n"
      ),
      showarrow = FALSE,
      xref = "paper",
      yref = "paper",
      xanchor = "auto",
      yanchor = "auto",
      xshift = 0,
      yshift = 0,
      font = list(size = 12, color = "red")
    ),
    images = list(
      list(
        source = "icon_1.svg",
        xref = "paper",
        yref = "paper",
        x = 0.99,
        y = 0.925,
        xanchor = "right",
        sizex = 0.18,
        sizey = 0.15,
        sizing = "contain",
        opacity = 1,
        layer = "above"
      ),
      list(
        source = "icon_2.svg",
        xref = "paper",
        yref = "paper",
        x = 0.99,
        y = 0.925,
        xanchor = "right",
        sizex = 0.18,
        sizey = 0.15,
        sizing = "contain",
        opacity = 1,
        layer = "above"
      )
    )
  )
})


test_that("ptd_create_plotly returns a plotly object (no annotations or icons)", {
  mock_plot <- list(
    data = list(
      short_group_warnings = FALSE
    )
  )

  m_ptd_create_ggplot <- mock(mock_plot)
  m_ptd_get_icons <- mock(list(icon = c("icon_1", "icon_2")))
  m_read_svg_as_b64 <- mock("icon_1.svg", "icon_2.svg")
  m_ggplotly <- mock("plotly")
  m_ptd_plotly_fix_tooltips <- mock("plotly_fixed_tooltips")
  m_layout <- mock()

  stub(ptd_create_plotly, "ptd_spc_colours", "colours")
  stub(ptd_create_plotly, "ptd_create_ggplot", m_ptd_create_ggplot)
  stub(ptd_create_plotly, "ptd_get_icons", m_ptd_get_icons)
  stub(ptd_create_plotly, "read_svg_as_b64", m_read_svg_as_b64)
  stub(ptd_create_plotly, "plotly::ggplotly", m_ggplotly)
  stub(ptd_create_plotly, "ptd_plotly_fix_tooltips", m_ptd_plotly_fix_tooltips)
  stub(ptd_create_plotly, "ptd_plotly_fix_legend", identity)
  stub(ptd_create_plotly, "plotly::layout", m_layout)

  actual <- ptd_create_plotly(
    "data",
    main_title = "title",
    x_axis_label = "x_axis_label",
    y_axis_label = "y_axis_label",
    icons_position = "none"
  )

  expect_called(m_layout, 1)
  expect_args(
    m_layout,
    1,
    "plotly_fixed_tooltips",
    hovermode = "x unified",
    legend = list(
      orientation = "h",
      xanchor = "center",
      x = 0.5,
      y = -0.6
    ),
    annotations = NULL,
    images = NULL
  )
})


test_that("ptd_create_plotly gives a warning with facet field and icons position not none", { # nolint
  mock_plot <- list(
    data = list(
      short_group_warnings = FALSE
    )
  )

  m_ptd_create_ggplot <- mock(mock_plot)
  m_ptd_get_icons <- mock(list(icon = c("icon_1", "icon_2")))
  m_read_svg_as_b64 <- mock("icon_1.svg", "icon_2.svg")
  m_ggplotly <- mock("plotly")
  m_ptd_plotly_fix_tooltips <- mock("plotly_fixed_tooltips")
  m_layout <- mock()

  stub(ptd_create_plotly, "ptd_spc_colours", "colours")
  stub(ptd_create_plotly, "ptd_create_ggplot", m_ptd_create_ggplot)
  stub(ptd_create_plotly, "ptd_get_icons", m_ptd_get_icons)
  stub(ptd_create_plotly, "read_svg_as_b64", m_read_svg_as_b64)
  stub(ptd_create_plotly, "plotly::ggplotly", m_ggplotly)
  stub(ptd_create_plotly, "ptd_plotly_fix_tooltips", m_ptd_plotly_fix_tooltips)
  stub(ptd_create_plotly, "ptd_plotly_fix_legend", identity)
  stub(ptd_create_plotly, "plotly::layout", m_layout)

  expect_warning(
    ptd_create_plotly(
      structure(
        "data",
        options = list(
          facet_field = "x"
        )
      ),
      main_title = "title",
      x_axis_label = "x_axis_label",
      y_axis_label = "y_axis_label"
    )
  )

  expect_called(m_ptd_get_icons, 0)
})


test_that("read_svg_as_b64 makes room for the other icons", {
  file <- system.file("icons", "variation", "common_cause.svg", package = "NHSRplotthedots")
  expect_svg <- function(b64, expected) {
    prefix <- "data:image/svg+xml;base64,"
    expect_true(startsWith(b64, prefix))

    svg <- rawToChar(base64enc::base64decode(substring(b64, nchar(prefix) + 1)))
    expect_match(svg, expected, fixed = TRUE)
  }

  # a single icon has no extra space
  expect_svg(
    read_svg_as_b64(file, 1, 1, "right"),
    'width="378" height="378" viewBox="0 0 378 378" preserveAspectRatio="xMaxYMin meet"'
  )

  # two icons, with a gap of a quarter of an icon
  expect_svg(
    read_svg_as_b64(file, 1, 2, "right"),
    'width="850.5" height="378" viewBox="0 0 850.5 378" preserveAspectRatio="xMaxYMin meet"'
  )
  expect_svg(
    read_svg_as_b64(file, 2, 2, "left"),
    'width="850.5" height="378" viewBox="-472.5 0 850.5 378" preserveAspectRatio="xMinYMin meet"'
  )
})

test_that("ptd_plotly_fix_tooltips simplifies the tooltips that will be displayed on hover", {
  plot <- list(
    x = list(
      data = list(
        list(
          text = c("x=1<br />y=2<br />z=3", "x=2<br />y=3<br />z=4")
        ),
        list(
          text = c("x=1<br />a=10<br />b=20", "x=2<br />a=30<br />b=40")
        ),
        list(
          text = c("x=1<br />z=100", "x=2<br />z=200")
        )
      )
    )
  )

  expected <- list(
    x = list(
      data = list(
        list(
          text = c("x=1<br /><br />y=2", "x=2<br /><br />y=3")
        ),
        list(
          text = c("a=10", "a=30")
        ),
        list(
          text = c("z=100", "z=200")
        )
      )
    )
  )

  actual <- ptd_plotly_fix_tooltips(plot)

  expect_equal(actual, expected)
})

# these tests create real charts, without any mocks

real_plotly <- function(improvement_direction = "decrease", ...) {
  d <- data.frame(
    x = seq(as.Date("2024-01-01"), by = "month", length.out = 20),
    y = c(rep(c(9, 11), 9), 10, 30)
  )

  ptd_spc(d, "y", "x", improvement_direction = improvement_direction) |>
    ptd_create_plotly(...) |>
    plotly::plotly_build()
}

# the points are the only traces with a name
get_points <- function(plot) Filter(\(trace) !is.null(trace$name), plot$x$data)

test_that("ptd_create_plotly uses the colours argument", {
  point_colours <- function(plot) {
    vapply(get_points(plot), \(trace) unique(trace$marker$color), character(1))
  }

  expect_equal(
    point_colours(real_plotly()),
    c("rgba(166,166,166,1)", "rgba(228,108,10,1)")
  )

  colours <- ptd_spc_colours(common_cause = "black", special_cause_concern = "red")
  expect_equal(
    point_colours(real_plotly(colours = colours)),
    c("rgba(0,0,0,1)", "rgba(255,0,0,1)")
  )
})

test_that("ptd_create_plotly formats the legend", {
  legend_labels <- function(plot) {
    vapply(get_points(plot), \(trace) trace$name, character(1))
  }

  p1 <- real_plotly()
  expect_equal(legend_labels(p1), c("Common Cause", "Special Cause Concern"))
  expect_null(p1$x$layout$legend$title)

  p2 <- real_plotly("neutral")
  expect_equal(legend_labels(p2), c("Common Cause", "Special Cause Neutral"))
  expect_null(p2$x$layout$legend$title)
})

test_that("ptd_create_plotly does not stretch the icons", {
  images <- real_plotly()$x$layout$images

  expect_gt(length(images), 0)
  for (image in images) {
    expect_equal(image$sizing, "contain")
  }
})
