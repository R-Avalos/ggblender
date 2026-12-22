manifest_name <- "narration.json"

narration_item <- function(n = NULL, text = "") {
  if (is.null(n)) {
    return(list(text = text, audio = NULL, audio_duration = NULL, trim = NULL,
                pad_before = 0, pad_after = 0, source = "script"))
  }
  list(text = n@text, audio = n@audio, audio_duration = n@audio_duration,
       trim = n@trim, pad_before = n@pad_before, pad_after = n@pad_after,
       source = n@source)
}

item_narration <- function(item) {
  if (is.null(item$audio) && !nzchar(trimws(item$text))) {
    return(NULL)
  }
  narration(
    item$text, audio = item$audio, trim = item$trim,
    pad_before = item$pad_before, pad_after = item$pad_after, source = item$source
  )
}

write_manifest <- function(items, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  entries <- lapply(items, function(item) {
    list(
      text = item$text,
      audio = if (is.null(item$audio)) NULL else basename(item$audio),
      trim = item$trim,
      pad_before = item$pad_before,
      pad_after = item$pad_after,
      source = item$source
    )
  })
  jsonlite::write_json(
    list(beats = entries), file.path(dir, manifest_name),
    auto_unbox = TRUE, pretty = TRUE, null = "null"
  )
}

manifest_narrations <- function(dir, n_beats) {
  path <- file.path(dir, manifest_name)
  out <- vector("list", n_beats)
  if (!file.exists(path)) {
    return(out)
  }
  beats <- jsonlite::read_json(path, simplifyVector = FALSE)$beats
  for (i in seq_len(min(n_beats, length(beats)))) {
    entry <- beats[[i]]
    audio <- if (is.null(entry$audio)) NULL else file.path(dir, entry$audio)
    if (!is.null(audio) && !file.exists(audio)) {
      cli::cli_warn("Narration audio {.file {audio}} for beat {i} is missing; using the script only.")
      audio <- NULL
    }
    trim <- if (is.null(audio) || is.null(entry$trim)) NULL else as.double(unlist(entry$trim))
    out[[i]] <- narration(
      entry$text %||% "", audio = audio, trim = trim,
      pad_before = entry$pad_before %||% 0, pad_after = entry$pad_after %||% 0,
      source = if (is.null(audio)) "script" else entry$source %||% "imported"
    )
  }
  out
}

check_story_beats <- function(story) {
  if (!S7::S7_inherits(story, Story)) {
    cli::cli_abort("{.arg story} must be a {.cls Story} from {.fn gg_story}.")
  }
  if (length(story@storyboard@beats) == 0L) {
    cli::cli_abort(c(
      "The story has no beats to narrate.",
      "i" = "Add beats with {.fn beat_show} or {.fn beat_morph}."
    ))
  }
}

#' Apply saved narration to a story
#'
#' Reads the `narration.json` manifest written by [narrate()] and attaches
#' each saved script, recording, trim, and padding to the story's beats (by
#' position). Use it in scripts and reports so a story picks up its recorded
#' voiceover without opening the editor.
#'
#' @param story A [gg_story()].
#' @param dir Folder holding `narration.json` and the audio files.
#' @return The story with narration on its beats.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' story <- gg_story(p) + beat_show("Heavier cars use more fuel.")
#' # Without a saved manifest the story is unchanged.
#' use_narration(story, dir = tempfile())
use_narration <- function(story, dir = "narration") {
  check_story_beats(story)
  narrations <- manifest_narrations(dir, length(story@storyboard@beats))
  has <- !vapply(narrations, is.null, logical(1))
  with_narrations_keep(story, narrations, has)
}

# Keeps a beat's own narration when the manifest has nothing for it.
with_narrations_keep <- function(story, narrations, has) {
  beats <- story@storyboard@beats
  for (i in which(has)) {
    beats[[i]]@narration <- narrations[[i]]
    if (!nzchar(beats[[i]]@note)) {
      beats[[i]]@note <- narrations[[i]]@text
    }
  }
  story@storyboard@beats <- beats
  story
}

#' Narrate a story: scripts, voices, recordings
#'
#' Opens an interactive editor for the voiceover of every beat. For each beat
#' you can:
#'
#' - write or edit the script;
#' - generate a placeholder voice from the system's text-to-speech;
#' - record your own voice with the microphone of your choice (pick the input,
#'   such as an audio interface, and watch the level meter; browser echo
#'   cancellation, noise suppression, and auto-gain are off), and re-record to
#'   overwrite;
#' - import an existing recording (WAV, MP3, M4A, ... anything your browser can
#'   play);
#' - drag handles to trim the audio and scrub through it, and set silence
#'   before and after.
#'
#' Beat lengths follow the audio as you edit: see the running timeline in the
#' sidebar. Trims are non-destructive; the full recording stays on disk.
#'
#' Everything is saved to `dir` (a `narration.json` manifest plus WAV files).
#' Click **Done** to get the story back with narration attached. Later,
#' [use_narration()] re-applies the saved narration without the editor.
#'
#' Microphone access needs a secure browser context, so the editor opens in
#' your web browser by default (`localhost` qualifies). Use
#' `viewer = "pane"` to try the IDE viewer pane, where the microphone may be
#' blocked; script, text-to-speech, import, and trimming still work there.
#'
#' @param story A [gg_story()] with at least one beat.
#' @param dir Folder for audio files and the manifest. Existing narration there
#'   is loaded first.
#' @param viewer `"browser"` (the default) or `"pane"`.
#' @return The story with narration attached to its beats, invisibly.
#' @export
#' @examples
#' if (interactive()) {
#'   p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#'   story <- gg_story(p) +
#'     beat_show("Heavier cars use more fuel.") +
#'     beat_show("But not always.")
#'   story <- narrate(story)
#' }
narrate <- function(story, dir = "narration", viewer = c("browser", "pane")) {
  rlang::check_installed(c("shiny", "bslib"), reason = "to run the narration editor.")
  check_story_beats(story)
  viewer <- match.arg(viewer)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir <- normalizePath(dir, winslash = "/")

  beats <- story@storyboard@beats
  saved <- manifest_narrations(dir, length(beats))
  items <- lapply(seq_along(beats), function(i) {
    n <- beats[[i]]@narration %||% saved[[i]]
    narration_item(n, text = beats[[i]]@note)
  })

  resource <- paste0("ggblender-narration-", Sys.getpid())
  shiny::addResourcePath(resource, dir)
  shiny::addResourcePath("ggblender-narrate", system.file("narrate", package = "ggblender"))

  app <- shiny::shinyApp(
    narrate_ui(beats),
    narrate_server(story, items, dir, resource)
  )
  runner <- if (viewer == "browser") shiny::browserViewer() else shiny::paneViewer()
  result <- shiny::runGadget(app, viewer = runner, stopOnCancel = FALSE)
  invisible(result %||% story)
}

beat_label <- function(beat, i) {
  note <- beat@note
  label <- if (nzchar(note)) substr(note, 1, 32) else "(no script)"
  paste0(i, ". ", label)
}

narrate_ui <- function(beats) {
  choices <- stats::setNames(seq_along(beats), vapply(seq_along(beats), function(i) {
    beat_label(beats[[i]], i)
  }, character(1)))
  bslib::page_sidebar(
    title = "ggblender narration",
    theme = bslib::bs_theme(version = 5),
    sidebar = bslib::sidebar(
      width = 300,
      shiny::radioButtons("beat", "Beats", choices = choices),
      shiny::tableOutput("timeline"),
      shiny::actionButton("done", "Done", class = "btn-primary w-100")
    ),
    shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", href = "ggblender-narrate/narrate.css"),
      shiny::tags$script(src = "ggblender-narrate/narrate.js")
    ),
    bslib::card(
      bslib::card_header("Script"),
      shiny::textAreaInput("script", NULL, rows = 4, width = "100%"),
      shiny::div(
        class = "ggb-actions",
        shiny::actionButton("tts", "Generate placeholder voice", icon = shiny::icon("robot")),
        shiny::tags$button(id = "ggb-record", type = "button", class = "btn btn-danger", "Record"),
        shiny::tags$label(
          class = "btn btn-outline-secondary mb-0", `for` = "ggb-import", "Import audio",
          shiny::tags$input(id = "ggb-import", type = "file", accept = "audio/*", hidden = NA)
        ),
        shiny::actionButton("remove", "Remove audio", icon = shiny::icon("trash"))
      ),
      shiny::div(
        class = "ggb-actions",
        shiny::tags$select(id = "ggb-device", class = "form-select ggb-device"),
        shiny::tags$button(id = "ggb-test", type = "button", class = "btn btn-outline-secondary", "Test level"),
        shiny::div(id = "ggb-meter", shiny::div(id = "ggb-meter-bar"))
      ),
      shiny::div(id = "ggb-status", class = "text-muted small")
    ),
    bslib::card(
      bslib::card_header("Audio"),
      shiny::tags$canvas(id = "ggb-wave", height = 140),
      shiny::div(
        class = "ggb-actions",
        shiny::tags$button(id = "ggb-play", type = "button", class = "btn btn-success", "Play"),
        shiny::tags$span(id = "ggb-time", class = "ggb-time", "0.00 / 0.00 s")
      ),
      shiny::div(
        class = "ggb-pads",
        shiny::numericInput("pad_before", "Silence before (s)", 0, min = 0, step = 0.1),
        shiny::numericInput("pad_after", "Silence after (s)", 0, min = 0, step = 0.1)
      ),
      shiny::textOutput("beat_length")
    )
  )
}

narrate_server <- function(story, items, dir, resource) {
  function(input, output, session) {
    beats <- story@storyboard@beats
    direction <- story@direction
    state <- shiny::reactiveValues(items = items, version = 0L)
    selected <- shiny::reactive(as.integer(input$beat %||% 1L))

    set_item <- function(i, ...) {
      items <- state$items
      updates <- list(...)
      for (name in names(updates)) {
        items[[i]][name] <- list(updates[[name]])
      }
      state$items <- items
    }

    audio_url <- function(item) {
      if (is.null(item$audio)) {
        return(NULL)
      }
      sprintf("%s/%s?v=%d", resource, basename(item$audio), state$version)
    }

    send_audio <- function(i) {
      item <- state$items[[i]]
      session$sendCustomMessage("ggb-load", list(
        url = audio_url(item),
        start = item$trim[1] %||% 0,
        end = item$trim[2] %||% item$audio_duration %||% 0
      ))
    }

    item_duration <- function(item) {
      n <- tryCatch(item_narration(item), error = function(e) NULL)
      if (!narration_times_beat(n)) {
        return(NA_real_)
      }
      narration_duration(n) + direction@vo_pause
    }

    # Switching beats loads that beat's script, padding, and audio.
    shiny::observeEvent(selected(), {
      item <- state$items[[selected()]]
      shiny::updateTextAreaInput(session, "script", value = item$text)
      shiny::updateNumericInput(session, "pad_before", value = item$pad_before)
      shiny::updateNumericInput(session, "pad_after", value = item$pad_after)
      send_audio(selected())
    })

    shiny::observeEvent(input$script, {
      i <- selected()
      if (!identical(input$script, state$items[[i]]$text)) {
        set_item(i, text = input$script)
      }
    }, ignoreInit = TRUE)

    pad_value <- function(x) {
      if (is.null(x) || is.na(x) || x < 0) 0 else as.double(x)
    }
    shiny::observeEvent(input$pad_before, set_item(selected(), pad_before = pad_value(input$pad_before)),
                        ignoreInit = TRUE)
    shiny::observeEvent(input$pad_after, set_item(selected(), pad_after = pad_value(input$pad_after)),
                        ignoreInit = TRUE)

    store_wav <- function(i, bytes, source) {
      path <- file.path(dir, sprintf("beat-%02d.wav", i))
      writeBin(bytes, path)
      duration <- tryCatch(audio_duration(path), error = function(e) NULL)
      if (is.null(duration)) {
        unlink(path)
        shiny::showNotification("That audio couldn't be read.", type = "error")
        return(invisible())
      }
      state$version <- state$version + 1L
      set_item(i, audio = path, audio_duration = duration, trim = NULL, source = source)
      send_audio(i)
    }

    shiny::observeEvent(input$upload, {
      upload <- input$upload
      store_wav(as.integer(upload$beat), jsonlite::base64_dec(upload$data), upload$source)
    })

    shiny::observeEvent(input$tts, {
      i <- selected()
      text <- state$items[[i]]$text
      if (!nzchar(trimws(text))) {
        shiny::showNotification("Write a script first.", type = "warning")
        return()
      }
      path <- file.path(dir, sprintf("beat-%02d.wav", i))
      result <- tryCatch(tts_speak(text, path), error = function(e) e)
      if (inherits(result, "error")) {
        shiny::showNotification(conditionMessage(result), type = "error")
        return()
      }
      store_wav(i, readBin(path, "raw", file.size(path)), "tts")
    })

    shiny::observeEvent(input$remove, {
      i <- selected()
      item <- state$items[[i]]
      if (!is.null(item$audio)) {
        unlink(item$audio)
      }
      set_item(i, audio = NULL, audio_duration = NULL, trim = NULL, source = "script")
      send_audio(i)
    })

    shiny::observeEvent(input$trim, {
      i <- as.integer(input$trim$beat)
      item <- state$items[[i]]
      if (is.null(item$audio)) {
        return()
      }
      start <- max(0, input$trim$start)
      end <- min(item$audio_duration, input$trim$end)
      full <- start <= 1e-3 && end >= item$audio_duration - 1e-3
      if (end - start < 0.05) {
        return()
      }
      set_item(i, trim = if (full) NULL else c(start, end))
    })

    output$timeline <- shiny::renderTable({
      seconds <- vapply(state$items, item_duration, numeric(1))
      fallback <- vapply(beats, function(b) resolve_beat_duration(b, direction), numeric(1))
      seconds <- ifelse(is.na(seconds), fallback, seconds)
      data.frame(
        Beat = seq_along(seconds),
        Seconds = sprintf("%.2f", seconds),
        Audio = ifelse(vapply(state$items, function(x) !is.null(x$audio), logical(1)), "yes", "-")
      ) |>
        rbind(data.frame(Beat = "Total", Seconds = sprintf("%.2f", sum(seconds)), Audio = ""))
    })

    output$beat_length <- shiny::renderText({
      seconds <- item_duration(state$items[[selected()]])
      if (is.na(seconds)) {
        "No script or audio: this beat keeps its own duration."
      } else {
        sprintf("This beat will last %.2f s (audio, padding, and the direction's voiceover pause).", seconds)
      }
    })

    finish <- function() {
      write_manifest(shiny::isolate(state$items), dir)
      narrations <- lapply(shiny::isolate(state$items), item_narration)
      with_narrations_keep(story, narrations, !vapply(narrations, is.null, logical(1)))
    }
    closed <- FALSE
    shiny::observeEvent(input$done, {
      closed <<- TRUE
      shiny::stopApp(finish())
    })
    # Closing the tab keeps the work, same as Done.
    session$onSessionEnded(function() {
      if (!closed) shiny::stopApp(finish())
    })
  }
}
