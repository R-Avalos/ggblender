#' Export a story's voiceover script
#'
#' Writes the narration of every beat with the timing the render will use, so
#' captions and a read-along script always match the video. Audio always sets
#' beat lengths (see [narration()]), so the times follow your recordings.
#'
#' - `"srt"`: SubRip captions, one cue per narrated beat, starting after the
#'   beat's leading silence and lasting as long as the spoken audio.
#' - `"md"`: a Markdown script with each beat's start time, length, script,
#'   and audio source.
#'
#' @param story A [gg_story()] with at least one beat.
#' @param path Output file. The extension (`.srt` or `.md`) picks the format
#'   unless `format` is given.
#' @param format `"srt"` or `"md"`.
#' @return `path`, invisibly.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' story <- gg_story(p) +
#'   beat_show(narration = "Heavier cars use more fuel.") +
#'   beat_show(narration = "But not always.")
#' export_script(story, tempfile(fileext = ".srt"))
export_script <- function(story, path = "script.srt", format = NULL) {
  check_story_beats(story)
  format <- format %||% switch(
    tolower(tools::file_ext(path)),
    srt = "srt", md = "md", markdown = "md",
    cli::cli_abort(c(
      "Can't tell the format from {.file {path}}.",
      "i" = "Use a {.code .srt} or {.code .md} extension, or set {.arg format}."
    ))
  )
  format <- rlang::arg_match(format, c("srt", "md"))
  cues <- script_cues(story)
  lines <- if (format == "srt") format_srt(cues) else format_markdown(cues)
  con <- file(path, "wb")
  on.exit(close(con))
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)
  invisible(path)
}

# One row per beat: where it starts, how long it lasts, and when speech runs.
script_cues <- function(story) {
  beats <- story@storyboard@beats
  start <- 0
  lapply(seq_along(beats), function(i) {
    beat <- beats[[i]]
    length <- resolve_beat_duration(beat, story@direction)
    n <- beat@narration
    timed <- narration_times_beat(n)
    spoken <- if (timed) narration_duration(n) - n@pad_before - n@pad_after else 0
    cue <- list(
      beat = i,
      beat_start = start,
      beat_length = length,
      speech_start = start + if (timed) n@pad_before else 0,
      speech_length = spoken,
      text = if (is.null(n)) "" else trimws(n@text),
      note = beat@note,
      source = if (is.null(n)) "script" else n@source,
      has_audio = !is.null(n) && !is.null(n@audio)
    )
    start <<- start + length
    cue
  })
}

srt_time <- function(seconds) {
  ms <- round(seconds * 1000)
  sprintf(
    "%02d:%02d:%02d,%03d",
    ms %/% 3600000, (ms %/% 60000) %% 60, (ms %/% 1000) %% 60, ms %% 1000
  )
}

format_srt <- function(cues) {
  cues <- Filter(function(cue) nzchar(cue$text), cues)
  out <- character()
  for (k in seq_along(cues)) {
    cue <- cues[[k]]
    out <- c(
      out, k,
      paste(srt_time(cue$speech_start), "-->", srt_time(cue$speech_start + cue$speech_length)),
      cue$text, ""
    )
  }
  out
}

clock_time <- function(seconds) {
  sprintf("%d:%05.2f", seconds %/% 60, seconds %% 60)
}

format_markdown <- function(cues) {
  total <- sum(vapply(cues, function(cue) cue$beat_length, numeric(1)))
  out <- c("# Voiceover script", "", sprintf("Total length: %s", clock_time(total)), "")
  for (cue in cues) {
    audio <- if (cue$has_audio) paste0("audio (", cue$source, ")") else "no audio"
    out <- c(
      out,
      sprintf("## Beat %d", cue$beat),
      "",
      sprintf("*%s, %.2f s, %s*", clock_time(cue$beat_start), cue$beat_length, audio),
      "",
      if (nzchar(cue$text)) cue$text else "_No narration._",
      ""
    )
  }
  out
}
