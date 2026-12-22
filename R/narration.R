words_per_second <- 2.5

Narration <- S7::new_class(
  "Narration",
  properties = list(
    text = S7::new_property(S7::class_character, default = ""),
    # NULL means the script has no recording yet.
    audio = S7::new_property(S7::new_union(S7::class_character, NULL), default = NULL),
    audio_duration = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    # Non-destructive c(start, end) seconds into the audio; NULL keeps it all.
    trim = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    pad_before = S7::new_property(S7::class_double, default = 0),
    pad_after = S7::new_property(S7::class_double, default = 0),
    source = S7::new_property(S7::class_character, default = "script")
  ),
  validator = function(self) {
    if (length(self@text) != 1L || is.na(self@text)) {
      return("@text must be a single string.")
    }
    if (!is.null(self@audio)) {
      if (length(self@audio) != 1L || is.na(self@audio)) {
        return("@audio must be a single file path.")
      }
      if (is.null(self@audio_duration) || length(self@audio_duration) != 1L ||
            is.na(self@audio_duration) || self@audio_duration <= 0) {
        return("@audio_duration must be a single positive number of seconds.")
      }
    }
    if (!is.null(self@trim)) {
      if (is.null(self@audio)) {
        return("@trim needs @audio.")
      }
      if (length(self@trim) != 2L || anyNA(self@trim) || self@trim[1] < 0 ||
            self@trim[2] <= self@trim[1] || self@trim[2] > self@audio_duration + 1e-6) {
        return("@trim must be c(start, end) in seconds within the audio, with start < end.")
      }
    }
    for (prop in c("pad_before", "pad_after")) {
      value <- S7::prop(self, prop)
      if (length(value) != 1L || is.na(value) || value < 0) {
        return(paste0("@", prop, " must be a single non-negative number of seconds."))
      }
    }
    if (length(self@source) != 1L || !self@source %in% narration_sources) {
      return(paste0("@source must be one of: ", paste(narration_sources, collapse = ", "), "."))
    }
    NULL
  }
)

narration_sources <- c("script", "tts", "recorded", "imported")

#' Narration for a beat
#'
#' Narration is the voiceover of a beat: a written script and, optionally, an
#' audio recording of it. **Audio always sets the beat length**: a narrated
#' beat lasts as long as its (trimmed) audio plus padding and the direction's
#' `vo_pause`, whatever `duration` the beat asks for. Without audio, the length
#' is estimated from the script at about 150 words per minute.
#'
#' Pass the result to the `narration` argument of [beat_show()] or
#' [beat_morph()]. Audio can be WAV, which is read directly, or any other
#' format that `ffmpeg` understands (MP3, M4A, OGG, ...), which is converted
#' to WAV once and cached. Set the path to `ffmpeg` with
#' `options(ggblender.ffmpeg_path = )` if it isn't on the `PATH`.
#'
#' @param text The script read aloud. Also exported as the beat's marker.
#' @param audio Path to a recording of the script, or `NULL` for none yet.
#' @param trim `c(start, end)` in seconds to keep from `audio`, or `NULL` to
#'   keep all of it. The file itself is never modified.
#' @param pad_before,pad_after Seconds of silence before and after the audio.
#' @param source Where the audio came from: `"imported"` (the default when
#'   `audio` is given), `"recorded"`, or `"tts"`. Without audio it is
#'   `"script"`.
#' @return A `Narration` object.
#' @export
#' @examples
#' narration("Heavier cars use more fuel.")
#'
#' wav <- tempfile(fileext = ".wav")
#' write_wav(sin(seq(0, 880 * pi, length.out = 22050)), wav, rate = 22050)
#' n <- narration("Heavier cars use more fuel.", audio = wav, trim = c(0, 0.5))
#' narration_duration(n)
narration <- function(
  text = "",
  audio = NULL,
  trim = NULL,
  pad_before = 0,
  pad_after = 0,
  source = NULL
) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    cli::cli_abort("{.arg text} must be a single string.")
  }
  duration <- NULL
  if (!is.null(audio)) {
    audio <- import_audio(audio)
    duration <- audio_duration(audio)
  }
  source <- source %||% if (is.null(audio)) "script" else "imported"
  Narration(
    text = text,
    audio = audio,
    audio_duration = duration,
    trim = if (is.null(trim)) NULL else as.double(trim),
    pad_before = as.double(pad_before),
    pad_after = as.double(pad_after),
    source = source
  )
}

as_narration <- function(x, arg = "narration") {
  if (is.null(x) || S7::S7_inherits(x, Narration)) {
    return(x)
  }
  if (is.character(x)) {
    return(narration(x))
  }
  cli::cli_abort("{.arg {arg}} must be a script string or a {.fn narration}.")
}

#' Length of a narration
#'
#' Seconds the narration occupies: the trimmed audio, or a script-based
#' estimate when there is no audio, plus padding.
#'
#' @param x A [narration()].
#' @return A number of seconds.
#' @export
#' @examples
#' narration_duration(narration("Heavier cars use more fuel."))
narration_duration <- function(x) {
  if (!S7::S7_inherits(x, Narration)) {
    cli::cli_abort("{.arg x} must be a {.cls Narration}.")
  }
  if (is.null(x@audio)) {
    words <- length(strsplit(trimws(x@text), "\\s+")[[1]])
    spoken <- words / words_per_second
  } else {
    trim <- x@trim %||% c(0, x@audio_duration)
    spoken <- trim[2] - trim[1]
  }
  spoken + x@pad_before + x@pad_after
}

S7::method(as_scene_list, Narration) <- function(x, ...) {
  trim <- x@trim %||% c(0, x@audio_duration %||% 0)
  list(
    text = x@text,
    audio = x@audio,
    trim_start = if (is.null(x@audio)) NULL else trim[1],
    trim_end = if (is.null(x@audio)) NULL else trim[2],
    offset = x@pad_before,
    duration = narration_duration(x),
    source = x@source
  )
}

# True when a narration has anything to time a beat by.
narration_times_beat <- function(x) {
  !is.null(x) && (!is.null(x@audio) || nzchar(trimws(x@text)))
}

#' Write a mono WAV file
#'
#' Writes 16-bit PCM audio. Handy for placeholders and tests; recordings
#' normally come from [narration()].
#'
#' @param samples Numeric samples between -1 and 1.
#' @param path Output `.wav` path.
#' @param rate Sample rate in Hz.
#' @return `path`, invisibly.
#' @export
#' @examples
#' path <- tempfile(fileext = ".wav")
#' write_wav(numeric(8000), path)
write_wav <- function(samples, path, rate = 44100) {
  if (!is.numeric(samples)) {
    cli::cli_abort("{.arg samples} must be numeric.")
  }
  pcm <- as.integer(round(pmax(-1, pmin(1, samples)) * 32767))
  con <- file(path, "wb")
  on.exit(close(con))
  bytes <- length(pcm) * 2L
  writeBin(charToRaw("RIFF"), con)
  writeBin(as.integer(36L + bytes), con, size = 4L, endian = "little")
  writeBin(charToRaw("WAVEfmt "), con)
  writeBin(16L, con, size = 4L, endian = "little")
  writeBin(c(1L, 1L), con, size = 2L, endian = "little")
  writeBin(c(as.integer(rate), as.integer(rate) * 2L), con, size = 4L, endian = "little")
  writeBin(c(2L, 16L), con, size = 2L, endian = "little")
  writeBin(charToRaw("data"), con)
  writeBin(as.integer(bytes), con, size = 4L, endian = "little")
  writeBin(pcm, con, size = 2L, endian = "little")
  invisible(path)
}

# Duration in seconds of a PCM WAV file, from its header alone.
audio_duration <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  size <- file.size(path)
  head <- readBin(con, "raw", 12L)
  if (length(head) < 12L || rawToChar(head[1:4]) != "RIFF" ||
        rawToChar(head[9:12]) != "WAVE") {
    cli::cli_abort("{.file {path}} is not a WAV file.")
  }
  byte_rate <- NULL
  repeat {
    id <- readBin(con, "raw", 4L)
    if (length(id) < 4L) {
      break
    }
    len <- readBin(con, "integer", 1L, size = 4L, endian = "little")
    if (length(len) == 0L) {
      break
    }
    id <- rawToChar(id)
    if (id == "fmt ") {
      fmt <- readBin(con, "raw", len)
      byte_rate <- readBin(fmt[9:12], "integer", 1L, size = 4L, endian = "little")
    } else if (id == "data") {
      # Streamed recordings leave the data length unset.
      remaining <- size - seek(con)
      bytes <- if (len <= 0L || len > remaining) remaining else len
      if (is.null(byte_rate) || byte_rate <= 0L) break
      return(as.double(bytes) / byte_rate)
    } else {
      seek(con, len + len %% 2L, origin = "current")
    }
  }
  cli::cli_abort("Can't read the duration of {.file {path}}: no audio data found.")
}

# Returns a WAV path for any supported audio file, converting with ffmpeg.
import_audio <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    cli::cli_abort("{.arg audio} must be a single file path.")
  }
  if (!file.exists(path)) {
    cli::cli_abort("Audio file {.file {path}} does not exist.")
  }
  path <- normalizePath(path, winslash = "/")
  if (tolower(tools::file_ext(path)) == "wav") {
    return(path)
  }
  ffmpeg <- find_ffmpeg()
  if (is.null(ffmpeg)) {
    cli::cli_abort(c(
      "Can't convert {.file {basename(path)}} to WAV without {.pkg ffmpeg}.",
      "i" = "Install ffmpeg, set {.code options(ggblender.ffmpeg_path = )}, or supply a WAV file."
    ))
  }
  cache <- file.path(tools::R_user_dir("ggblender", "cache"), "audio")
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  key <- unname(tools::md5sum(path))
  out <- file.path(cache, paste0(tools::file_path_sans_ext(basename(path)), "-", substr(key, 1, 8), ".wav"))
  if (!file.exists(out)) {
    result <- processx::run(
      ffmpeg, c("-y", "-i", path, "-ac", "2", "-ar", "48000", out),
      error_on_status = FALSE
    )
    if (result$status != 0L || !file.exists(out)) {
      cli::cli_abort(c(
        "ffmpeg couldn't convert {.file {basename(path)}}.",
        "x" = utils::tail(strsplit(result$stderr, "\n")[[1]], 1L)
      ))
    }
  }
  out
}

find_ffmpeg <- function() {
  path <- getOption("ggblender.ffmpeg_path") %||% Sys.getenv("GGBLENDER_FFMPEG", "")
  if (nzchar(path) && file.exists(path)) {
    return(path)
  }
  found <- Sys.which("ffmpeg")
  if (nzchar(found)) unname(found) else NULL
}
