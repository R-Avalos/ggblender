make_wav <- function(seconds, rate = 8000, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".wav", .local_envir = env)
  write_wav(numeric(round(seconds * rate)), path, rate = rate)
  path
}

test_that("narration reads WAV duration and validates trims", {
  wav <- make_wav(2)
  n <- narration("Hello there", audio = wav)

  expect_s7_class(n, Narration)
  expect_equal(n@audio_duration, 2)
  expect_equal(n@source, "imported")
  expect_equal(narration_duration(n), 2)

  trimmed <- narration("Hello there", audio = wav, trim = c(0.5, 1.5), pad_after = 0.25)
  expect_equal(narration_duration(trimmed), 1.25)

  expect_error(narration("x", audio = wav, trim = c(1, 3)), "@trim")
  expect_error(narration("x", audio = wav, trim = c(1, 1)), "@trim")
  expect_error(narration("x", pad_before = -1), "@pad_before")
  expect_error(narration("x", audio = tempfile(fileext = ".wav")), "does not exist")
})

test_that("narration without audio estimates length from the script", {
  n <- narration(paste(rep("word", 10), collapse = " "))
  expect_equal(narration_duration(n), 4)
  expect_equal(narration_duration(narration("")), 0)
})

test_that("non-WAV audio needs ffmpeg", {
  mp3 <- withr::local_tempfile(fileext = ".mp3")
  writeLines("not audio", mp3)
  withr::local_options(ggblender.ffmpeg_path = NULL)
  withr::local_envvar(GGBLENDER_FFMPEG = "", PATH = "")
  expect_error(narration("x", audio = mp3), "ffmpeg")
})

test_that("audio always sets beat length", {
  wav <- make_wav(3)
  beat <- beat_show("ignored length", duration = 10, narration = narration("Hi", audio = wav))
  expect_equal(as_scene_list(beat)$duration, 3)

  # Direction pacing doesn't scale audio, but vo_pause still applies.
  direction <- direct_forensic(pacing = 2)
  resolved <- as_scene_list(beat, direction = direction)
  expect_equal(resolved$duration, 3 + direction@vo_pause)

  scripted <- beat_show(duration = 10, narration = "one two three four five")
  expect_equal(as_scene_list(scripted)$duration, 2)
})

test_that("narrated beats keep morph transitions within their length", {
  wav <- make_wav(0.5)
  beat <- beat_morph(narration = narration("Hi", audio = wav), morph = 2)
  expect_equal(as_scene_list(beat)$transition_duration, 0.5)
})

test_that("a script becomes the beat note and unnarrated beats are unchanged", {
  beat <- beat_show(narration = "Heavier cars use more fuel.")
  expect_equal(beat@note, "Heavier cars use more fuel.")
  expect_equal(beat_show("Note", duration = 3)@narration, NULL)
  expect_equal(as_scene_list(beat_show("Note", duration = 3))$duration, 3)
  expect_error(beat_show(narration = 1), "narration")
})

test_that("narration serializes into the scene list", {
  wav <- make_wav(2)
  beat <- beat_show(
    narration = narration("Hi", audio = wav, trim = c(0.5, 1.5), pad_before = 0.25)
  )
  nar <- as_scene_list(beat)$narration
  expect_equal(nar$trim_start, 0.5)
  expect_equal(nar$trim_end, 1.5)
  expect_equal(nar$offset, 0.25)
  expect_equal(nar$duration, 1.25)
  expect_equal(nar$audio, normalizePath(wav, winslash = "/"))

  json <- jsonlite::toJSON(nar, auto_unbox = TRUE)
  expect_match(json, "trim_start")
})

test_that("narration works through the story grammar", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  wav <- make_wav(2)
  story <- gg_story(p) +
    beat_show(narration = narration("Intro", audio = wav)) +
    beat_show(narration = "Closing words")
  beats <- as_scene_list(story)$storyboard$beats
  expect_equal(beats[[1]]$duration, 2 + 0.5)
  expect_null(beats[[2]]$narration$audio)
})

test_that("audio_duration handles streamed WAVs with an unset data length", {
  wav <- make_wav(1)
  bytes <- readBin(wav, "raw", file.size(wav))
  bytes[41:44] <- as.raw(c(0xff, 0xff, 0xff, 0xff))
  streamed <- withr::local_tempfile(fileext = ".wav")
  writeBin(bytes, streamed)
  expect_equal(audio_duration(streamed), 1)
})
