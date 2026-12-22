test_that("direct_*() presets differ and validate", {
  editorial <- direct_editorial()
  forensic <- direct_forensic()
  social <- direct_social()

  expect_s7_class(editorial, Direction)
  expect_equal(editorial@camera_shake, 0)
  expect_equal(editorial@camera_angle, "isometric")
  expect_equal(forensic@focal_length, 85)
  expect_false(is.null(forensic@aperture))
  expect_gt(forensic@vo_pause, editorial@vo_pause)
  expect_lt(social@aspect, 1)
  expect_gt(social@callout_scale, 1)

  expect_equal(direct_social(aspect = 1)@aspect, 1)
  expect_error(direct_editorial(camera_angle = "dutch"), "@camera_angle")
  expect_error(direct_editorial(camera_shake = 2), "@camera_shake")
  expect_error(direct_editorial(pacing = 0), "@pacing")
  expect_error(direct_forensic(aperture = -1), "@aperture")
})

test_that("direction serializes with depth of field flag", {
  expect_false(as_scene_list(direct_editorial())$depth_of_field)
  forensic <- as_scene_list(direct_forensic())
  expect_true(forensic$depth_of_field)
  expect_equal(forensic$aperture, 2)
})

test_that("themes are independent of direction", {
  expect_equal(theme_watercolor()@preset, "watercolor")
  expect_equal(theme_neon()@preset, "neon_editorial")
  expect_equal(theme_glass(grain = 0.2)@grain, 0.2)
  expect_false("depth_of_field" %in% names(as_scene_list(theme_glass())))
})

test_that("gg_story() composes direction, theme, and beats with +", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) +
    direct_forensic() +
    theme_watercolor() +
    beat_show("one", duration = 2) +
    beat_show("two")

  expect_s7_class(story, Story)
  expect_equal(story@direction@preset, "forensic")
  expect_equal(story@theme@preset, "watercolor")
  expect_length(story@storyboard@beats, 2)

  same <- gg_story(p, direct_forensic(), theme_watercolor(), beat_show("one"))
  expect_equal(same@direction@preset, "forensic")
  expect_error(gg_story(p) + 1, "Can't add")
})

test_that("beat_morph() advances the state like add_beat()", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) + beat_morph("a", morph = 1) + beat_show("b")
  states <- vapply(story@storyboard@beats, \(b) b@state, integer(1))
  expect_equal(states, 1:2)
  expect_error(beat_morph(morph = 0), "morph")
})

test_that("direction scales beat durations and adds voiceover pauses", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) + beat_show("narrated", duration = 4) + beat_show(duration = 4)

  scene <- compile_scene(story, direction = direct_editorial(pacing = 2, vo_pause = 1))
  durations <- vapply(scene$storyboard$beats, \(b) b$duration, double(1))
  expect_equal(durations, c(3, 2))
})

test_that("compile_scene() uses the story's direction and theme unless overridden", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) + direct_social() + theme_neon()

  scene <- compile_scene(story)
  expect_equal(scene$direction$preset, "social")
  expect_equal(scene$theme$preset, "neon_editorial")
  expect_equal(scene$storyboard$aspect, 9 / 16)
  expect_length(scene$storyboard$beats, 1)

  override <- compile_scene(story, theme = theme_glass(), direction = direct_forensic())
  expect_equal(override$theme$preset, "glass")
  expect_equal(override$direction$preset, "forensic")

  expect_equal(compile_scene(p)$direction$preset, "editorial")
  expect_equal(
    compile_scene(p, storyboard = story_board(aspect = 1))$storyboard$aspect,
    1
  )
  expect_error(compile_scene(p, direction = theme_neon()), "Direction")
})

test_that("a story renders with a non-default direction and theme", {
  skip_if_not(has_blender())
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- withr::local_tempfile(fileext = ".png")
  render_blender(
    gg_story(p) + direct_forensic(camera_shake = 0.5) + theme_glass(),
    output = out,
    preview = TRUE
  )
  expect_true(file.exists(out))
})
