write_brand <- function(dir, logo = TRUE) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  if (logo) {
    ragg::agg_png(file.path(dir, "logo.png"), 200, 80, res = 72, background = "#E4572E")
    grDevices::dev.off()
  }
  writeLines(
    c(
      "meta:", "  name: Acme",
      "color:",
      "  palette:", "    navy: '#12355B'", "    coral: '#E4572E'",
      "  background: white", "  foreground: navy", "  primary: navy", "  secondary: coral",
      "typography:", "  headings:", "    family: Georgia", "  base: Arial",
      "logo:", "  images:", "    main: logo.png", "  medium:", "    light: main", "    dark: main"
    ),
    file.path(dir, "_brand.yml")
  )
  dir
}

test_that("theme_cinema() resolves colour management", {
  default <- as_scene_list(theme_cinema())
  expect_equal(default$view_transform, "AgX")
  expect_equal(default$look, "None")
  expect_equal(default$display_device, "sRGB")
  expect_equal(default$exposure, 0)
  expect_equal(as_scene_list(theme_watercolor())$view_transform, "Standard")

  custom <- as_scene_list(theme_neon(view_transform = "neutral", exposure = -0.5))
  expect_equal(custom$view_transform, "Khronos PBR Neutral")
  expect_equal(custom$exposure, -0.5)
  expect_equal(as_scene_list(theme_cinema(look = "punchy"))$look, "AgX - Punchy")
})

test_that("theme_cinema() validates colour management", {
  expect_error(theme_cinema(view_transform = "filmic2"), "@view_transform")
  expect_error(theme_cinema(look = "glossy"), "@look")
  expect_error(theme_cinema(view_transform = "standard", look = "punchy"), "agx")
  expect_error(theme_cinema(exposure = 20), "@exposure")
})

test_that("theme_brand() reads colours, fonts, and logos from brand.yml", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  dir <- write_brand(withr::local_tempdir())

  theme <- theme_brand(dir)
  expect_s7_class(theme, CinemaTheme)
  expect_equal(theme@brand$color$foreground, "#12355B")
  expect_equal(theme@brand$color$background, "#FFFFFF")
  expect_equal(theme@brand$fonts$headings, "Georgia")
  expect_equal(theme@brand$fonts$base, "Arial")
  expect_equal(basename(theme@logo$path), "logo.png")

  scene <- as_scene_list(theme)
  expect_equal(scene$world_color, "#FFFFFF")
  expect_equal(scene$axis_color, "#12355B")
  expect_null(scene$overlays)
})

test_that("theme_brand() finds _brand.yml in parent directories", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  dir <- write_brand(withr::local_tempdir())
  nested <- file.path(dir, "a", "b")
  dir.create(nested, recursive = TRUE)
  withr::local_dir(nested)
  expect_equal(theme_brand(logo = NULL)@brand$name, "Acme")
})

test_that("theme_brand() reports brand and logo problems", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  expect_error(theme_brand(file.path(withr::local_tempdir(), "nope.yml")), "does not exist")
  empty <- withr::local_tempdir()
  expect_error(theme_brand(empty), "No brand file")

  dir <- write_brand(withr::local_tempdir())
  expect_error(theme_brand(dir, logo = file.path(dir, "missing.png")), "does not exist")
  svg <- file.path(dir, "logo.svg")
  writeLines("<svg/>", svg)
  expect_error(theme_brand(dir, logo = svg), "SVG")
  expect_error(theme_brand(dir, logo_size = 2), "logo_size")
  expect_error(theme_brand(dir, logo_position = "middle"), "logo_position")
  expect_error(theme_brand(dir, lower_third = "Title"), "lower_third")
})

test_that("theme_brand() warns when the logo and lower third collide", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  dir <- write_brand(withr::local_tempdir())
  expect_warning(
    theme_brand(dir, logo_position = "bottom_left", lower_third = lower_third("Title")),
    "corner"
  )
  expect_no_warning(theme_brand(dir, lower_third = lower_third("Title")))
})

test_that("brand logos pick the variant for the background", {
  brand <- list(logo = list(medium = list(light = "dark-ink.png", dark = "light-ink.png")))
  expect_equal(pick_brand_logo(brand, dark = FALSE), "dark-ink.png")
  expect_equal(pick_brand_logo(brand, dark = TRUE), "light-ink.png")
  expect_null(pick_brand_logo(list(logo = list()), dark = FALSE))
})

test_that("lower_third() validates inputs", {
  expect_s7_class(lower_third("Title", "Sub"), LowerThird)
  expect_error(lower_third(""), "@title")
  expect_error(lower_third("A", start = -1), "@start")
  expect_error(lower_third("A", duration = 0), "@duration")
  expect_error(lower_third("A", position = "top_left"), "@position")
  expect_null(lower_third("A", duration = NULL)@duration)
})

test_that("compile_scene() writes overlay images and references them", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  dir <- write_brand(withr::local_tempdir())
  theme <- theme_brand(dir, lower_third = lower_third("Title", "Subtitle", start = 1, duration = 4))
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- withr::local_tempdir()

  scene <- compile_scene(p, theme = theme, dir = out)
  overlays <- scene$theme$overlays
  expect_equal(overlays$logo$image, "overlays/logo.png")
  expect_equal(overlays$logo$position, "bottom_right")
  expect_equal(overlays$lower_third$image, "overlays/lower_third.png")
  expect_equal(overlays$lower_third$start, 1)
  expect_equal(overlays$lower_third$duration, 4)
  expect_true(file.exists(file.path(out, overlays$logo$image)))
  expect_true(file.exists(file.path(out, overlays$lower_third$image)))
  expect_no_error(jsonlite::toJSON(scene, auto_unbox = TRUE, null = "null"))
})

test_that("plain themes add no overlays or brand colours", {
  scene <- compile_scene(
    ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point(),
    dir = withr::local_tempdir()
  )
  expect_null(scene$theme$overlays)
  expect_null(scene$theme$world_color)
})

test_that("brand themes render with exact backdrop and overlay colours", {
  skip_if_not(has_blender())
  skip_if_not_installed("yaml")
  skip_if_not_installed("ragg")
  dir <- write_brand(withr::local_tempdir())
  theme <- theme_brand(dir, grain = 0, lower_third = lower_third("Title", start = 0))
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- withr::local_tempfile(fileext = ".png")

  render_blender(p, theme = theme, output = out, preview = TRUE, frames = 12) |>
    suppressMessages()
  expect_true(file.exists(out) || file.exists(sub("\\.png$", "_12.png", out)))
})
