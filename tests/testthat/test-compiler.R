point_plot <- function(data, ...) {
  ggplot2::ggplot(data, ggplot2::aes(x, y, ...)) + ggplot2::geom_point()
}

test_that("small layers serialize inline, normalised to [0, 1]", {
  df <- data.frame(x = c(0, 5, 10), y = c(1, 2, 3))
  layer <- as_scene_list(plot_entity(point_plot(df)))$layers[[1]]

  expect_equal(layer$count, 3)
  expect_equal(layer$data$storage, "inline")
  expect_length(layer$data$x, 3)
  expect_gte(min(layer$data$x), 0)
  expect_lte(max(layer$data$x), 1)
  expect_equal(layer$data$element_id, 1:3)
})

test_that("colour and element_id aesthetics are carried through", {
  df <- data.frame(x = 1:3, y = 1:3, id = c(30, 10, 20))
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, colour = I("red"), element_id = id)) +
    ggplot2::geom_point()
  data <- suppressWarnings(
    as_scene_list(plot_entity(p))$layers[[1]]$data
  )

  expect_equal(data$r, rep(1, 3))
  expect_equal(data$element_id, c(30, 10, 20))
})

test_that("layers above the threshold use a binary float32 buffer", {
  n <- binary_threshold + 1L
  df <- data.frame(x = seq_len(n), y = rev(seq_len(n)))
  dir <- withr::local_tempdir()
  entity <- plot_entity(point_plot(df), id = "big")
  layer <- as_scene_list(entity, dir = dir)$layers[[1]]

  expect_equal(layer$data$storage, "binary")
  expect_equal(layer$data$stride_bytes, 40)
  expect_equal(layer$data$attributes$focus$offset_bytes, 32)
  expect_equal(layer$data$attributes$radius$offset_bytes, 36)
  expect_equal(layer$data$count, n)
  expect_null(layer$data$x)

  path <- file.path(dir, layer$data$path)
  expect_equal(file.size(path), n * 40)

  mat <- matrix(read_float32(path), ncol = 10, byrow = TRUE)
  rng <- entity@built@layout$panel_params[[1]]$x.range
  expect_equal(mat[, 1], (df$x - rng[1]) / diff(rng), tolerance = 1e-5)
  expect_equal(mat[, 3], rep(0, n))
  expect_equal(mat[, 8], seq_len(n))
  expect_equal(mat[, 9], rep(1, n))
  expect_equal(mat[, 10], rep(1, n))
})

test_that("binary layers need a directory", {
  n <- binary_threshold + 1L
  df <- data.frame(x = seq_len(n), y = seq_len(n))
  expect_error(as_scene_list(plot_entity(point_plot(df))), "dir")
})

test_that("float32 buffers round-trip", {
  path <- withr::local_tempfile()
  values <- c(0, 0.5, -1.25, 1024)
  write_float32(values, path)
  expect_equal(file.size(path), 16)
  expect_equal(read_float32(path), values)
})

test_that("large point layers warn unless native_cloud", {
  data <- data.frame(x = seq_len(100001), y = 1, colour = "black")
  panel <- list(x.range = c(0, 1e5), y.range = c(0, 2))
  expect_warning(
    compile_point_layer(
      data, panel, "p", 1L, "sphere", dir = withr::local_tempdir()
    ),
    "native_cloud"
  )
  expect_no_warning(
    compile_point_layer(
      data, panel, "p", 1L, "native_cloud", dir = withr::local_tempdir()
    )
  )
})

test_that("unsupported geoms are skipped with a warning", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_line()
  expect_warning(
    layers <- as_scene_list(plot_entity(p))$layers,
    "unsupported"
  )
  expect_length(layers, 0)
})

test_that("point_mode is validated", {
  p <- point_plot(data.frame(x = 1, y = 1))
  expect_error(plot_entity(p, point_mode = "voxels"), "@point_mode")
  expect_equal(plot_entity(p)@point_mode, "sphere")
})

test_that("size maps to a relative radius, scaled by point_style()", {
  df <- data.frame(x = 1:3, y = 1:3, s = c(1.5, 3, 0.75))
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, size = I(s))) + ggplot2::geom_point()
  default <- as_scene_list(plot_entity(p))$layers[[1]]$data$radius
  expect_equal(default, c(1, 2, 0.5))

  scaled <- as_scene_list(plot_entity(p + point_style(scale = 2)))$layers[[1]]$data$radius
  expect_equal(scaled, default * 2)
})

test_that("unsized points have radius 1 and sit on the plane", {
  df <- data.frame(x = 1:3, y = 1:3)
  data <- as_scene_list(plot_entity(point_plot(df)))$layers[[1]]$data
  expect_equal(data$radius, rep(1, 3))
  expect_equal(data$z, rep(0, 3))
})

test_that("aes(z) becomes a depth offset in [-0.5, 0.5]", {
  df <- data.frame(x = 1:3, y = 1:3, depth = c(10, 20, 30))
  data <- as_scene_list(plot_entity(point_plot(df, z = depth)))$layers[[1]]$data
  expect_equal(data$z, c(-0.5, 0, 0.5))
})

test_that("point_style() sets the mode; an explicit point_mode wins", {
  p <- point_plot(data.frame(x = 1:2, y = 1:2))
  expect_equal(plot_entity(p + point_style(mode = "flat"))@point_mode, "flat")
  expect_equal(
    plot_entity(p + point_style(mode = "flat"), point_mode = "native_cloud")@point_mode,
    "native_cloud"
  )
  layer <- as_scene_list(plot_entity(p + point_style(mode = "flat")))$layers[[1]]
  expect_equal(layer$point_mode, "flat")
})

test_that("point_style() validates its arguments", {
  expect_error(point_style(mode = "voxels"), "@mode")
  expect_error(point_style(scale = -1), "@scale")
})
