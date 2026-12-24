scatter <- function() {
  ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
}

two_beats <- function() {
  gg_story(scatter()) +
    beat_show("Opening", duration = 2) +
    beat_show("Orbit", duration = 1, camera = camera_orbit(30))
}

test_that("beat_timeline() numbers frames and seconds per beat", {
  tl <- beat_timeline(compile_scene(two_beats()))
  fps <- compile_scene(two_beats())$storyboard$fps
  expect_equal(tl$beat, 1:2)
  expect_equal(tl$start_frame, c(1L, tl$end_frame[1] + 1L))
  expect_equal(tl$end_frame[1], round(tl$end_s[1] * fps))
  expect_true(all(tl$mid_frame >= tl$start_frame & tl$mid_frame <= tl$end_frame))
  expect_equal(tl$camera, c("push_in", "orbit"))
  expect_equal(tl$start_s[1], 0)
})

test_that("preview_timeline() returns the timeline without Blender", {
  local_mocked_bindings(
    render_blender = function(...) stop("Blender must not run")
  )
  tl <- suppressMessages(preview_timeline(two_beats()))
  expect_s3_class(tl, "data.frame")
  expect_equal(nrow(tl), 2)
})

test_that("render options are validated before Blender is needed", {
  expect_error(render_blender(scatter(), scale = 2), "scale")
  expect_error(render_blender(scatter(), samples = 0), "samples")
  expect_error(
    render_blender(scatter(), format = "mp4", frames = 5, blender_path = NA_character_),
    "not found"
  )
})

test_that("frame helpers resolve and validate", {
  tl <- beat_timeline(compile_scene(two_beats()))
  expect_equal(resolve_still_frames("beats", tl), tl$mid_frame)
  expect_equal(resolve_still_frames(c(3, 3, 9), tl), c(3L, 9L))
  expect_error(check_frames(0), "positive")
  expect_error(check_frame_range(c(9, 3)), "start, end")
  expect_equal(check_frame_range(c(2, 8)), c(2L, 8L))
  expect_equal(still_outputs("a/b.png", 7L), "a/b.png")
  expect_equal(still_outputs("a/b.png", c(7L, 12L)), c("a/b_0007.png", "a/b_0012.png"))
})

test_that("preview_html() builds a contact sheet and a looping player", {
  sheet <- preview_html(c("a.png", "b.png"), c("one <b>", "two"), video = FALSE)
  expect_equal(sum(grepl("<figure>", sheet, fixed = TRUE)), 2)
  expect_match(paste(sheet, collapse = ""), "one &lt;b&gt;", fixed = TRUE)

  player <- preview_html("preview.mp4", "cap", video = TRUE)
  expect_match(paste(player, collapse = ""), "loop autoplay muted", fixed = TRUE)
})

test_that("preview_blender() shows a contact sheet of beat keyframes", {
  skip_if_not(has_blender())
  media <- preview_blender(two_beats(), open = "none")
  expect_length(media, 2)
  expect_true(all(file.exists(media)))
  expect_true(file.exists(attr(media, "html")))
})

test_that("preview_blender() renders a looping video clip", {
  skip_if_not(has_blender())
  media <- preview_blender(two_beats(), mode = "video", frames = c(1, 12), open = "none")
  expect_true(file.exists(media))
})
