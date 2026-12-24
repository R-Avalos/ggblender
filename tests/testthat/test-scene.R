test_that("theme_cinema() validates inputs", {
  expect_s7_class(theme_cinema("documentary", grain = 0.2), CinemaTheme)
  expect_error(theme_cinema("sepia"), "@preset")
  expect_error(theme_cinema(grain = 2), "@grain")
  expect_error(theme_cinema(lighting_mood = "pink"), "@lighting_mood")
  expect_error(theme_cinema(lighting = "disco"), "@lighting")
})

test_that("each preset resolves a default lighting rig", {
  rig <- function(...) as_scene_list(theme_cinema(...))$lighting
  expect_equal(rig("studio")$rig, "softbox")
  expect_equal(rig("documentary")$rig, "low_key")
  expect_equal(rig("watercolor")$rig, "north_window")
  expect_equal(rig("glass")$rig, "key_fill")
  expect_equal(rig("studio", lighting = "none")$lights, list())
})

test_that("documentary lighting has a cool rim and low ambient", {
  rig <- as_scene_list(theme_documentary())$lighting
  names <- vapply(rig$lights, function(x) x$name, "")
  expect_equal(names, c("Key", "Rim"))
  expect_equal(rig$lights[[1]]$kind, "SPOT")
  rim <- rig$lights[[2]]
  expect_gt(rim$color[[3]], rim$color[[1]])
  expect_lt(rig$ambient$strength, 0.2)
  expect_gt(rig$text$emissive_floor, 0)
})

test_that("lighting_mood tints tinted lights but not the rim", {
  neutral <- as_scene_list(theme_documentary())$lighting
  warm <- as_scene_list(theme_documentary(lighting_mood = "warm"))$lighting
  expect_lt(warm$lights[[1]]$color[[3]], neutral$lights[[1]]$color[[3]])
  expect_equal(warm$lights[[2]]$color, neutral$lights[[2]]$color)
  dramatic <- as_scene_list(theme_studio(lighting_mood = "dramatic"))$lighting
  studio <- as_scene_list(theme_studio())$lighting
  expect_gt(dramatic$lights[[1]]$energy, studio$lights[[1]]$energy)
  expect_lt(dramatic$lights[[2]]$energy, studio$lights[[2]]$energy)
})

test_that("lighting serializes to JSON", {
  rig <- as_scene_list(theme_studio())$lighting
  json <- jsonlite::toJSON(rig, auto_unbox = TRUE)
  back <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_equal(back$lights[[1]]$offset, list(0, -0.15, 1.2))
  expect_true(back$ambient_occlusion$enabled)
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
