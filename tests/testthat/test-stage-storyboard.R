test_that("blender_stage() composes plots and enforces unique ids", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  stage <- blender_stage(p, plot_entity(p, id = "second"))

  expect_s7_class(stage, Stage)
  expect_equal(vapply(stage@plots, \(x) x@id, character(1)), c("plot_1", "second"))
  expect_error(add_plot(stage, plot_entity(p, id = "second")), "unique ids")
})

test_that("story_board() and add_beat() validate and accumulate", {
  sb <- story_board(fps = 30) |>
    add_beat("one", duration = 2) |>
    add_beat("two", camera = "orbit")

  expect_length(sb@beats, 2)
  expect_equal(as_scene_list(sb)$beats[[2]]$camera, "orbit")
  expect_error(add_beat(sb, duration = -1), "@duration")
  expect_error(add_beat(sb, camera = "zoom"), "@camera")
  expect_error(story_board(fps = 0), "@fps")
})

test_that("write_scene() wraps a bare ggplot with defaults", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  path <- write_scene(p, dir = withr::local_tempdir())
  scene <- jsonlite::read_json(path, simplifyVector = FALSE)

  expect_equal(scene$schema_version, 1)
  expect_equal(scene$theme$preset, "studio")
  expect_length(scene$stage$plots, 1)
  expect_equal(scene$stage$plots[[1]]$id, "plot_1")
  expect_length(scene$storyboard$beats, 1)
})

test_that("compile_scene() rejects bad inputs", {
  expect_error(compile_scene(blender_stage()), "no plots")
  expect_error(compile_scene(mtcars), "ggplot")
})
