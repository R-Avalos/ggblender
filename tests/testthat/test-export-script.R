test_that("export_script() writes SRT cues timed from the resolved beats", {
  wav <- withr::local_tempfile(fileext = ".wav")
  write_wav(numeric(16000), wav, rate = 8000)
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) +
    beat_show(narration = narration("First line", audio = wav, pad_before = 0.25)) +
    beat_show("silent note") +
    beat_show(narration = "one two three four five")

  path <- withr::local_tempfile(fileext = ".srt")
  expect_identical(export_script(story, path), path)
  lines <- readLines(path)

  # Beat 1: 2 s audio + 0.25 s lead in + 0.5 s pause; beat 2: 4 / 0.8 + 0.5.
  beat2 <- 0.25 + 2 + 0.5
  beat3 <- beat2 + 4 / 0.8 + 0.5
  expect_equal(lines[1:4], c("1", "00:00:00,250 --> 00:00:02,250", "First line", ""))
  expect_equal(lines[5], "2")
  expect_equal(lines[6], paste(srt_time(beat3), "-->", srt_time(beat3 + 2)))
  expect_equal(length(lines), 8)
})

test_that("export_script() writes a Markdown script and picks format by extension", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  story <- gg_story(p) + beat_show(narration = "Heavier cars use more fuel.") + beat_show()
  path <- withr::local_tempfile(fileext = ".md")
  export_script(story, path)
  text <- readLines(path)
  expect_true("## Beat 1" %in% text)
  expect_true("Heavier cars use more fuel." %in% text)
  expect_true("_No narration._" %in% text)
  expect_match(text[3], "^Total length: 0:")

  expect_error(export_script(story, tempfile(fileext = ".txt")), "format")
  expect_error(export_script(story, tempfile(), format = "doc"), "srt")
})

test_that("srt_time() formats hours, minutes, and milliseconds", {
  expect_equal(srt_time(3725.5), "01:02:05,500")
  expect_equal(srt_time(0), "00:00:00,000")
})
