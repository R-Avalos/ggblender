make_story <- function() {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  gg_story(p) + beat_show("First beat script") + beat_show("Second beat script")
}

test_that("tts_speak() validates input and, where available, writes audio", {
  expect_error(tts_speak("", tempfile()), "non-empty")
  skip_on_cran()
  skip_if_not(Sys.info()[["sysname"]] == "Windows", "system voice only checked on Windows")
  path <- withr::local_tempfile(fileext = ".wav")
  tts_speak("Hello \"quoted\" world; $env:PATH", path)
  expect_gt(audio_duration(path), 0.5)
})

test_that("use_narration() applies a saved manifest by beat position", {
  dir <- withr::local_tempdir()
  wav <- file.path(dir, "beat-01.wav")
  write_wav(numeric(16000), wav, rate = 8000)
  items <- list(
    narration_item(narration("Scripted one", audio = wav, trim = c(0.5, 1.5), source = "recorded")),
    narration_item(narration("Scripted two"))
  )
  write_manifest(items, dir)

  story <- use_narration(make_story(), dir)
  beats <- story@storyboard@beats
  expect_equal(beats[[1]]@narration@text, "Scripted one")
  expect_equal(beats[[1]]@narration@trim, c(0.5, 1.5))
  expect_equal(beats[[1]]@narration@source, "recorded")
  expect_null(beats[[2]]@narration@audio)
  expect_equal(beats[[1]]@note, "First beat script")

  durations <- vapply(as_scene_list(story)$storyboard$beats, `[[`, numeric(1), "duration")
  expect_equal(durations[1], 1 + 0.5)
})

test_that("use_narration() ignores a missing manifest and warns on missing audio", {
  story <- make_story()
  expect_identical(use_narration(story, withr::local_tempdir()), story)

  dir <- withr::local_tempdir()
  write_manifest(list(narration_item(NULL, "text"), narration_item(NULL, "text")), dir)
  manifest <- file.path(dir, manifest_name)
  json <- sub('"audio": null', '"audio": "gone.wav"', readLines(manifest))
  writeLines(json, manifest)
  expect_warning(
    expect_warning(use_narration(story, dir), "missing"),
    "missing"
  )
})

test_that("narrate() needs a story with beats", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_error(narrate(gg_story(p)), "no beats")
  expect_error(narrate(p), "Story")
})

test_that("the narration editor server tracks scripts, audio, trims, and timing", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  dir <- withr::local_tempdir()
  story <- make_story()
  items <- list(narration_item(NULL, "one two three four five"), narration_item(NULL, "b"))
  wav <- file.path(dir, "src.wav")
  write_wav(numeric(32000), wav, rate = 8000)
  wav64 <- jsonlite::base64_enc(readBin(wav, "raw", file.size(wav)))

  shiny::testServer(
    narrate_server(story, items, dir, "res"),
    {
      session$setInputs(beat = "1")
      session$setInputs(script = "one two three four five six")
      expect_equal(state$items[[1]]$text, "one two three four five six")

      session$setInputs(upload = list(beat = 1, source = "recorded", data = wav64))
      expect_equal(state$items[[1]]$audio_duration, 4)
      expect_equal(state$items[[1]]$source, "recorded")
      expect_true(file.exists(file.path(dir, "beat-01.wav")))

      session$setInputs(trim = list(beat = 1, start = 1, end = 3))
      expect_equal(state$items[[1]]$trim, c(1, 3))
      session$setInputs(trim = list(beat = 1, start = 0, end = 4))
      expect_null(state$items[[1]]$trim)

      session$setInputs(trim = list(beat = 1, start = 1, end = 3))
      session$setInputs(pad_before = 0.5)
      expect_equal(item_duration(state$items[[1]]), 2.5 + story@direction@vo_pause)

      # Re-recording overwrites the file and resets the trim.
      session$setInputs(upload = list(beat = 1, source = "imported", data = wav64))
      expect_null(state$items[[1]]$trim)
      expect_equal(state$items[[1]]$source, "imported")

      session$setInputs(remove = 1)
      expect_null(state$items[[1]]$audio)
      expect_false(file.exists(file.path(dir, "beat-01.wav")))
    }
  )
})
