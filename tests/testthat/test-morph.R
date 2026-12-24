point_plot <- function(data, ...) {
  ggplot2::ggplot(data, ggplot2::aes(x, y, ...)) + ggplot2::geom_point()
}

two_states <- function(df1, df2, ...) {
  plot_entity(point_plot(df1, ...), id = "pts") |>
    add_state(point_plot(df2, ...))
}

test_that("add_state() appends states and requires matching layers", {
  df <- data.frame(x = 1:3, y = 1:3)
  entity <- two_states(df, df)

  expect_length(entity@states, 1)
  expect_equal(as_scene_list(entity)$state_count, 2)
  expect_equal(as_scene_list(plot_entity(point_plot(df)))$state_count, 1)

  lines <- ggplot2::ggplot(df, ggplot2::aes(x, y)) + ggplot2::geom_line()
  expect_error(add_state(entity, lines), "same layers")
  expect_error(add_state(entity, mtcars), "ggplot")
})

test_that("states align by row index when row counts match", {
  df1 <- data.frame(x = c(0, 5, 10), y = c(1, 2, 3))
  df2 <- data.frame(x = c(10, 5, 0), y = c(3, 2, 1))
  layer <- as_scene_list(two_states(df1, df2))$layers[[1]]

  expect_named(layer$states, c("state_1", "state_2"))
  expect_equal(layer$data, layer$states$state_1)
  expect_true(all(diff(layer$states$state_1$x) > 0))
  expect_equal(layer$states$state_2$x, rev(layer$states$state_1$x))
  expect_equal(layer$states$state_2$element_id, 1:3)
})

test_that("states align by element_id and fade absent elements", {
  df1 <- data.frame(x = c(0, 10), y = c(0, 10), id = c(1, 2))
  df2 <- data.frame(x = c(10, 0), y = c(10, 0), id = c(3, 2))
  layer <- suppressWarnings(
    as_scene_list(two_states(df1, df2, element_id = id))$layers[[1]]
  )

  expect_equal(layer$count, 3)
  s1 <- layer$states$state_1
  s2 <- layer$states$state_2
  expect_equal(s1$element_id, c(1, 2, 3))
  expect_equal(s2$element_id, c(1, 2, 3))
  expect_equal(s1$a, c(1, 1, 0))
  expect_equal(s2$a, c(0, 1, 1))
  # Absent elements hold the position of the state that has them.
  expect_equal(s2$x[1], s1$x[1])
  expect_equal(s1$x[3], s2$x[3])
})

test_that("mismatched row counts need element_id", {
  df1 <- data.frame(x = 1:3, y = 1:3)
  df2 <- data.frame(x = 1:4, y = 1:4)
  expect_error(as_scene_list(two_states(df1, df2)), "element_id")
})

test_that("element_id must be set in all states and be unique", {
  df <- data.frame(x = 1:3, y = 1:3, id = c(1, 1, 2))
  entity <- plot_entity(point_plot(df, element_id = id), id = "pts") |>
    add_state(point_plot(df))
  expect_error(suppressWarnings(as_scene_list(entity)), "only some states")
  expect_error(
    suppressWarnings(as_scene_list(two_states(df, df, element_id = id))),
    "unique"
  )
})

test_that("character element_ids are matched across states", {
  df1 <- data.frame(x = c(0, 10), y = c(0, 10), id = c("a", "b"))
  df2 <- data.frame(x = c(0, 10), y = c(10, 0), id = c("b", "a"))
  layer <- suppressWarnings(
    as_scene_list(two_states(df1, df2, element_id = id))$layers[[1]]
  )
  expect_equal(layer$states$state_1$element_id, 1:2)
  # "a" moves from the left edge to the right edge, "b" the reverse.
  expect_equal(layer$states$state_2$x, rev(layer$states$state_1$x))
})

test_that("each state above the threshold gets its own float32 buffer", {
  n <- binary_threshold + 1L
  df1 <- data.frame(x = seq_len(n), y = seq_len(n))
  df2 <- data.frame(x = rev(seq_len(n)), y = seq_len(n))
  dir <- withr::local_tempdir()
  layer <- as_scene_list(two_states(df1, df2), dir = dir)$layers[[1]]

  expect_equal(layer$states$state_1$storage, "binary")
  paths <- vapply(layer$states, \(s) s$path, character(1), USE.NAMES = FALSE)
  expect_equal(paths, c("data/pts_layer1_state1.bin", "data/pts_layer1_state2.bin"))
  expect_equal(layer$data$path, paths[1])

  m1 <- matrix(read_float32(file.path(dir, paths[1])), ncol = 10, byrow = TRUE)
  m2 <- matrix(read_float32(file.path(dir, paths[2])), ncol = 10, byrow = TRUE)
  expect_equal(m1[, 8], m2[, 8])
  expect_equal(m1[, 1], rev(m2[, 1]), tolerance = 1e-5)
})

test_that("transition helpers and add_beat() resolve states", {
  expect_equal(transition_morph(2)$duration, 2)
  expect_error(transition_morph(0), "positive")

  sb <- story_board() |>
    add_beat("a", transition = transition_morph(1)) |>
    add_beat("b") |>
    add_beat("c", state = 1)
  states <- vapply(sb@beats, \(b) b@state, integer(1))
  expect_equal(states, c(1L, 2L, 1L))

  beat <- as_scene_list(sb)$beats[[1]]
  expect_equal(beat$transition, "morph")
  expect_equal(beat$transition_duration, 1)
  expect_error(
    add_beat(story_board(), duration = 1, transition = transition_morph(2)),
    "@transition_duration"
  )
  expect_error(add_beat(story_board(), transition = "zoom"), "@transition")
})

test_that("compile_scene() validates morph storyboards", {
  df <- data.frame(x = 1:3, y = 1:3)
  morphing <- story_board() |>
    add_beat(transition = transition_morph()) |>
    add_beat()
  single <- blender_stage(plot_entity(point_plot(df)))
  double <- blender_stage(two_states(df, df))

  expect_error(compile_scene(single, morphing), "two plot states")
  expect_error(
    compile_scene(double, add_beat(story_board(), transition = transition_morph())),
    "last beat"
  )
  expect_error(
    compile_scene(double, add_beat(story_board(), state = 3L)),
    "state 3"
  )

  scene <- compile_scene(double, morphing)
  expect_equal(scene$stage$plots[[1]]$state_count, 2)
  expect_equal(vapply(scene$storyboard$beats, \(b) b$state, integer(1)), 1:2)
})

test_that("a morph renders end to end", {
  skip_if_not(has_blender())
  df1 <- data.frame(x = c(0, 10), y = c(0, 10))
  df2 <- data.frame(x = c(10, 0), y = c(10, 0))
  sb <- story_board(fps = 4) |>
    add_beat(duration = 1, camera = "static", transition = transition_morph(1)) |>
    add_beat(duration = 1, camera = "static")
  out <- withr::local_tempfile(fileext = ".png")
  render_blender(two_states(df1, df2), storyboard = sb, output = out, preview = TRUE)
  expect_true(file.exists(out))
})
