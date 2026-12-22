scatter <- function() {
  ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
}

test_that("camera moves refuse extreme settings", {
  expect_equal(camera_orbit()@options$sweep, 20)
  expect_no_error(camera_orbit(sweep = -45))
  expect_error(camera_orbit(sweep = 360), "never circles")
  expect_error(camera_orbit(sweep = 0), "@sweep")
  expect_error(camera_push_in(amount = 0.9), "@amount")
  expect_error(camera_follow_path("plot_1", x = 3, y = 20), "waypoints")
  expect_error(camera_follow_path("plot_1", c(2, 3), c(20, 25), zoom = 8), "@zoom")
})

test_that("beats accept camera moves and the string shorthand", {
  expect_equal(beat_show(camera = "orbit")@camera, camera_orbit())
  expect_equal(beat_show(camera = camera_orbit(30))@camera@options$sweep, 30)
  expect_error(beat_show(camera = "follow_path"), "@camera")
  expect_error(beat_show(camera = "spin"), "@camera")

  sb <- story_board() |> add_beat("a", camera = camera_orbit(30))
  beat <- as_scene_list(sb)$beats[[1]]
  expect_equal(beat$camera, "orbit")
  expect_equal(beat$camera_options$sweep, 30)
})

test_that("camera_follow_path() resolves waypoints to panel positions", {
  p <- scatter()
  story <- gg_story(p) +
    beat_show(camera = camera_follow_path("plot_1", c(2, 3, 4), c(15, 20, 25), zoom = 2))
  beat <- compile_scene(story)$storyboard$beats[[1]]

  expect_equal(beat$camera, "follow_path")
  opts <- beat$camera_options
  expect_equal(opts$plot, "plot_1")
  expect_equal(opts$zoom, 2)
  panel <- ggplot2::ggplot_build(p)@layout$panel_params[[1]]
  expect_equal(opts$x, (c(2, 3, 4) - panel$x.range[1]) / diff(panel$x.range))
  expect_true(all(opts$x > 0 & opts$x < 1))
})

test_that("camera_follow_path() fails on unknown plots and off-panel points", {
  p <- scatter()
  off <- gg_story(p) + beat_show(camera = camera_follow_path("plot_1", c(2, 30), c(15, 20)))
  expect_error(compile_scene(off), "outside the panel")
  missing <- gg_story(p) + beat_show(camera = camera_follow_path("nope", c(2, 3), c(15, 20)))
  expect_error(compile_scene(missing), "not on the stage")
  expect_error(
    as_scene_list(story_board() |> add_beat(camera = camera_follow_path("a", 1:2, 1:2))),
    "needs a stage"
  )
})

test_that("anchor_data() validates its arguments", {
  expect_error(anchor_data("map", x = 1, y = 1, scale = 2), "@scale")
  expect_error(anchor_data("map", x = 1, y = 1, z_offset = -1), "@z_offset")
  expect_error(anchor_data("map", x = c(1, 2), y = 1), "@x")
  expect_error(anchor_data(1, x = 1, y = 1), "id of a plot")
})

test_that("popup charts anchor to data coordinates of another plot", {
  map <- scatter()
  popup <- ggplot2::ggplot(mtcars, ggplot2::aes(hp, qsec)) + ggplot2::geom_point()
  stage <- blender_stage(plot_entity(map, id = "flyway_map")) |>
    add_plot(
      plot_entity(popup, id = "popup"),
      anchor = anchor_data("flyway_map", x = 3, y = 20, z_offset = 0.5, scale = 0.4)
    )

  plots <- as_scene_list(stage)$plots
  expect_null(plots[[1]]$anchor)
  panel <- ggplot2::ggplot_build(map)@layout$panel_params[[1]]
  anchor <- plots[[2]]$anchor
  expect_equal(anchor$plot, "flyway_map")
  expect_equal(anchor$x, (3 - panel$x.range[1]) / diff(panel$x.range))
  expect_equal(anchor$y, (20 - panel$y.range[1]) / diff(panel$y.range))
  expect_equal(anchor$z_offset, 0.5)
  expect_true(anchor$leader)
  expect_equal(plots[[2]]$scale, 0.4)
})

test_that("anchors follow the scale transform and discrete levels", {
  map <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::scale_x_log10()
  entity <- plot_entity(map, id = "map")
  panel <- entity@built@layout$panel_params[[1]]
  unit <- data_to_unit(entity@built, "x", 3, "map", "test")
  expect_equal(unit, (log10(3) - panel$x.range[1]) / diff(panel$x.range))

  levels_plot <- ggplot2::ggplot(
    data.frame(g = c("a", "b", "c"), v = 1:3),
    ggplot2::aes(g, v)
  ) +
    ggplot2::geom_point()
  discrete <- plot_entity(levels_plot, id = "discrete")
  expect_equal(data_to_unit(discrete@built, "x", "b", "discrete", "test"), 0.5)
  expect_error(data_to_unit(discrete@built, "x", "z", "discrete", "test"), "not on the x scale")
  expect_error(data_to_unit(discrete@built, "y", 99, "discrete", "test"), "outside the panel")
})

test_that("a popup must be anchored to an earlier plot on the stage", {
  p <- scatter()
  anchor <- anchor_data("later", x = 3, y = 20)
  expect_error(
    blender_stage(plot_entity(p, id = "popup", anchor = anchor), plot_entity(p, id = "later")),
    "before it"
  )
  expect_error(blender_stage(plot_entity(p, id = "popup", anchor = anchor)), "before it")
  expect_error(add_plot(blender_stage(p), p, anchor = "above"), "anchor_data")

  story <- gg_story(add_plot(blender_stage(p), p, anchor = anchor_data("plot_1", 3, 20)))
  expect_length(compile_scene(story)$stage$plots, 2)
})
