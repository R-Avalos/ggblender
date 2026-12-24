modifier_data <- data.frame(
  x = 1:5, y = c(10, 20, 30, 40, 50), g = c("a", "b", "a", "b", "a")
)

modifier_plot <- function(...) {
  ggplot2::ggplot(modifier_data, ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    list(...)
}

test_that("without focus_subset() every row is focused", {
  layer <- as_scene_list(plot_entity(modifier_plot()))$layers[[1]]
  expect_equal(layer$data$focus, rep(1, 5))
})

test_that("focus_subset() flags matching rows", {
  entity <- plot_entity(modifier_plot(focus_subset(g == "a")))
  layer <- as_scene_list(entity)$layers[[1]]
  expect_equal(layer$data$focus, c(1, 0, 1, 0, 1))
})

test_that("several focus_subset() calls combine", {
  entity <- plot_entity(modifier_plot(focus_subset(x == 1), focus_subset(x == 5)))
  layer <- as_scene_list(entity)$layers[[1]]
  expect_equal(layer$data$focus, c(1, 0, 0, 0, 1))
})

test_that("focus_subset() survives binary buffers", {
  n <- binary_threshold + 1L
  df <- data.frame(x = seq_len(n), y = seq_len(n))
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    focus_subset(x <= 10)
  dir <- withr::local_tempdir()
  layer <- as_scene_list(plot_entity(p, id = "big"), dir = dir)$layers[[1]]
  mat <- matrix(read_float32(file.path(dir, layer$data$path)), ncol = 10, byrow = TRUE)
  expect_equal(sum(mat[, 9]), 10)
})

test_that("focus_subset() rejects bad expressions", {
  expect_error(
    as_scene_list(plot_entity(modifier_plot(focus_subset(x + 1)))),
    "logical"
  )
  expect_error(
    as_scene_list(plot_entity(modifier_plot(focus_subset(nope == 1)))),
    "Can't evaluate"
  )
})

test_that("focus_subset() works across morph states", {
  state_1 <- modifier_plot(focus_subset(x <= 2))
  state_2 <- ggplot2::ggplot(modifier_data, ggplot2::aes(y, x)) +
    ggplot2::geom_point() +
    focus_subset(x <= 2)
  entity <- plot_entity(state_1, id = "pts") |> add_state(state_2)
  layer <- as_scene_list(entity)$layers[[1]]
  expect_equal(layer$states$state_1$focus, c(1, 1, 0, 0, 0))
  expect_equal(layer$states$state_2$focus, c(1, 1, 0, 0, 0))
})

test_that("callout_point() compiles normalised positions and labels", {
  entity <- plot_entity(
    modifier_plot(callout_point(y == max(y), label = "Peak"))
  )
  callouts <- as_scene_list(entity)$callouts
  expect_length(callouts, 1)
  expect_gt(callouts[[1]]$x, 0.9)
  expect_lt(callouts[[1]]$x, 1)
  expect_gt(callouts[[1]]$y, 0.9)
  expect_lt(callouts[[1]]$y, 1)
  expect_equal(callouts[[1]]$label, "Peak")
})

test_that("callout_point() labels default to the y value and accept expressions", {
  entity <- plot_entity(modifier_plot(
    callout_point(x == 2),
    callout_point(x == 3, label = paste(g, y))
  ))
  callouts <- as_scene_list(entity)$callouts
  expect_equal(vapply(callouts, `[[`, "", "label"), c("20", "a 30"))
})

test_that("no callouts serialize as an empty list", {
  expect_equal(as_scene_list(plot_entity(modifier_plot()))$callouts, list())
})

test_that("callout_point() limits how many points are called out", {
  entity <- plot_entity(modifier_plot(callout_point(x > 0)))
  expect_length(as_scene_list(entity)$callouts, 5)

  n <- max_callouts + 1L
  df <- data.frame(x = seq_len(n), y = seq_len(n))
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    callout_point(x > 0)
  expect_error(as_scene_list(plot_entity(p)), "limit")
})

test_that("callouts are skipped with a warning on morph states", {
  entity <- plot_entity(modifier_plot(callout_point(x == 1)), id = "pts") |>
    add_state(modifier_plot())
  expect_warning(callouts <- as_scene_list(entity)$callouts, "morph")
  expect_equal(callouts, list())
})

test_that("modifiers serialize into the story scene", {
  p <- modifier_plot(focus_subset(x > 3), callout_point(x == 5))
  story <- gg_story(p) + direct_forensic()
  scene <- as_scene_list(story)
  expect_equal(scene$direction$spotlight, 0.8)
  expect_equal(scene$stage$plots[[1]]$layers[[1]]$data$focus, c(0, 0, 0, 1, 1))
  expect_length(scene$stage$plots[[1]]$callouts, 1)
})
