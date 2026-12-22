test_that("theme_cinema() validates inputs", {
  expect_s7_class(theme_cinema("documentary", grain = 0.2), CinemaTheme)
  expect_error(theme_cinema("sepia"), "@preset")
  expect_error(theme_cinema(grain = 2), "@grain")
  expect_error(theme_cinema(lighting_mood = "pink"), "@lighting_mood")
})

test_that("plot_entity() wraps and serializes a ggplot", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()
  ent <- plot_entity(p, id = "cars", position = c(1, 2, 3))

  expect_s7_class(ent, PlotEntity)
  scene <- as_scene_list(ent)
  expect_equal(scene$id, "cars")
  expect_equal(scene$position, c(1, 2, 3))
  expect_equal(scene$layers[[1]]$geom, "GeomPoint")
  expect_equal(scene$layers[[1]]$count, nrow(mtcars))
  expect_length(scene$x_range, 2)
})

test_that("plot_entity() rejects bad input", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg))
  expect_error(plot_entity(mtcars), "ggplot")
  expect_error(plot_entity(p, id = "1 bad"), "@id")
  expect_error(plot_entity(p, position = 1:2), "@position")
})

test_that("theme_cinema() resolves look defaults and grain overrides", {
  default <- as_scene_list(theme_cinema("neon_editorial"))
  expect_equal(default$grain, 0.1)
  expect_gt(default$bloom, 0)
  expect_gt(default$vignette, 0)

  override <- as_scene_list(theme_cinema("neon_editorial", grain = 0))
  expect_equal(override$grain, 0)
  expect_equal(as_scene_list(theme_cinema("studio"))$bloom, 0)
})

test_that("as_scene_list() output is JSON serializable", {
  scene <- as_scene_list(theme_cinema())
  expect_match(as.character(jsonlite::toJSON(scene, auto_unbox = TRUE)), "studio")
})
