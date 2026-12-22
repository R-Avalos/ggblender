#' Speak text to a WAV file with the system voice
#'
#' A stand-in voiceover generator that needs no accounts or packages: Windows
#' uses SAPI (through PowerShell), macOS uses `say`, and Linux uses
#' `espeak-ng` or `espeak`. Use [narration()] to attach the result to a beat,
#' or let [narrate()] do it for you.
#'
#' @param text The text to speak.
#' @param path Output `.wav` path.
#' @param voice Name of an installed system voice, or `NULL` for the default.
#'   Defaults to `getOption("ggblender.tts_voice")`.
#' @return `path`, invisibly.
#' @export
#' @examples
#' \dontrun{
#' tts_speak("Heavier cars use more fuel.", tempfile(fileext = ".wav"))
#' }
tts_speak <- function(text, path, voice = getOption("ggblender.tts_voice")) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(trimws(text))) {
    cli::cli_abort("{.arg text} must be a single non-empty string.")
  }
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  sysname <- Sys.info()[["sysname"]]
  # Text travels in the environment, never on a command line, so quotes and
  # shell characters in a script are harmless.
  env <- c(GGB_TTS_TEXT = text, GGB_TTS_OUT = path, GGB_TTS_VOICE = voice %||% "")
  if (sysname == "Windows") {
    script <- paste(
      "Add-Type -AssemblyName System.Speech;",
      "$s = New-Object System.Speech.Synthesis.SpeechSynthesizer;",
      "if ($env:GGB_TTS_VOICE) { $s.SelectVoice($env:GGB_TTS_VOICE) };",
      "$s.SetOutputToWaveFile($env:GGB_TTS_OUT);",
      "$s.Speak($env:GGB_TTS_TEXT); $s.Dispose()"
    )
    result <- processx::run(
      "powershell", c("-NoProfile", "-NonInteractive", "-Command", script),
      env = env, error_on_status = FALSE
    )
  } else if (sysname == "Darwin") {
    args <- c(if (!is.null(voice)) c("-v", voice), "-o", path, "--data-format=LEI16@22050", "--", text)
    result <- processx::run("say", args, error_on_status = FALSE)
  } else {
    espeak <- Sys.which(c("espeak-ng", "espeak"))
    espeak <- espeak[nzchar(espeak)][1]
    if (is.na(espeak)) {
      cli::cli_abort("No text-to-speech engine found. Install {.code espeak-ng}.")
    }
    args <- c(if (!is.null(voice)) c("-v", voice), "-w", path, "--", text)
    result <- processx::run(unname(espeak), args, error_on_status = FALSE)
  }
  if (result$status != 0L || !file.exists(path) || file.size(path) == 0L) {
    cli::cli_abort(c(
      "The system voice couldn't generate audio.",
      "x" = utils::tail(strsplit(trimws(result$stderr), "\n")[[1]], 1L)
    ))
  }
  invisible(path)
}
