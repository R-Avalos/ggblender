test_that("compile_axes() extracts titles and normalised breaks", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Fuel", subtitle = "1974", x = "Weight", y = "MPG")
  axes <- compile_axes(ggplot2::ggplot_build(p))

  expect_equal(axes$title, "Fuel")
  expect_equal(axes$subtitle, "1974")
  expect_equal(axes$x$title, "Weight")
  expect_equal(axes$y$title, "MPG")
  expect_equal(as.character(axes$x$labels), c("2", "3", "4", "5"))
  expect_equal(as.character(axes$y$labels), c("10", "15", "20", "25", "30", "35"))
  expect_true(all(axes$x$breaks >= 0 & axes$x$breaks <= 1))
  expect_length(axes$x$breaks, length(axes$x$labels))
})

test_that("compile_axes() falls back to aesthetic names and drops missing titles", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  axes <- compile_axes(ggplot2::ggplot_build(p))
  expect_null(axes$title)
  expect_null(axes$subtitle)
  expect_equal(axes$x$title, "wt")
})

test_that("custom scale breaks and labels flow through", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(breaks = c(2, 4), labels = c("light", "heavy"))
  axes <- compile_axes(ggplot2::ggplot_build(p))
  expect_equal(as.character(axes$x$labels), c("light", "heavy"))
})

test_that("axes serialize as JSON arrays even with a single break", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(breaks = 3)
  path <- write_scene(p, dir = withr::local_tempdir())
  scene <- jsonlite::read_json(path, simplifyVector = FALSE)
  x_axis <- scene$stage$plots[[1]]$axes$x
  expect_type(x_axis$breaks, "list")
  expect_length(x_axis$labels, 1)
})

test_that("compile_legend() describes discrete and continuous colour scales", {
  pt <- ggplot2::geom_point()
  discrete <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) + pt
  legend <- compile_legend(ggplot2::ggplot_build(discrete))
  expect_equal(as.character(legend$labels), c("4", "6", "8"))
  expect_equal(legend$title, "factor(cyl)")
  expect_length(legend$r, 3)

  continuous <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = hp)) + pt
  legend <- compile_legend(ggplot2::ggplot_build(continuous))
  expect_gte(length(legend$labels), 3)
  expect_true(all(as.character(legend$labels) != ""))
})

test_that("compile_legend() is NULL without a colour scale or when hidden", {
  pt <- ggplot2::geom_point()
  plain <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + pt
  expect_null(compile_legend(ggplot2::ggplot_build(plain)))

  hidden <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) + pt +
    ggplot2::theme(legend.position = "none")
  expect_null(compile_legend(ggplot2::ggplot_build(hidden)))
})
