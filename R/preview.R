beat_timeline <- function(scene) {
  fps <- scene$storyboard$fps
  beats <- scene$storyboard$beats
  field <- function(name, type) vapply(beats, \(b) b[[name]], type)

  frames <- pmax(1L, as.integer(round(field("duration", numeric(1)) * fps)))
  end_frame <- cumsum(frames)
  start_frame <- end_frame - frames + 1L
  data.frame(
    beat = seq_along(beats),
    note = field("note", character(1)),
    camera = field("camera", character(1)),
    transition = field("transition", character(1)),
    state = as.integer(field("state", numeric(1))),
    start_frame = start_frame,
    end_frame = end_frame,
    mid_frame = start_frame + (frames - 1L) %/% 2L,
    start_s = (start_frame - 1L) / fps,
    end_s = end_frame / fps,
    stringsAsFactors = FALSE
  )
}

#' Print the beat timeline without rendering
#'
#' Compiles the scene in R and tabulates each beat's frames, seconds, camera
#' move, transition, and plot state. It never starts Blender, so it takes
#' milliseconds; use it to check pacing before paying for a render.
#'
#' @inheritParams compile_scene
#' @return A data frame with one row per beat, invisibly. It has the columns
#'   `beat`, `note`, `camera`, `transition`, `state`, `start_frame`,
#'   `end_frame`, `mid_frame`, `start_s`, and `end_s`.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' preview_timeline(gg_story(p) + beat_show("Opening", duration = 3))
preview_timeline <- function(
  x,
  storyboard = NULL,
  theme = NULL,
  direction = NULL
) {
  dir <- tempfile("ggblender")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  scene <- compile_scene(
    x,
    storyboard = storyboard,
    theme = theme,
    direction = direction,
    dir = dir
  )
  timeline <- beat_timeline(scene)

  fps <- scene$storyboard$fps
  total <- max(timeline$end_frame)
  cli::cli_h1("Timeline")
  cli::cli_text(
    "{nrow(timeline)} beat{?s}, {total} frame{?s} at {fps} fps ({round(total / fps, 2)} s)"
  )
  shown <- timeline
  shown$note <- ifelse(nzchar(shown$note), shown$note, "-")
  print(shown, row.names = FALSE)
  invisible(timeline)
}

#' Render a quick, low-cost preview and show it
#'
#' A fast edit-and-look loop: renders with EEVEE at low samples and reduced
#' size, writes a small HTML page, and displays it in the Viewer pane (Positron
#' or RStudio) or your browser.
#'
#' * `mode = "keyframes"` renders one still per beat (its midpoint) and shows a
#'   captioned contact sheet. This is the cheapest way to check composition,
#'   camera, and theme.
#' * `mode = "video"` renders an MP4 and shows it in a looping player. Use
#'   `frames = c(start, end)` to render only part of the story.
#'
#' Some Viewer panes cannot decode H.264 video. If the video is blank, use
#' `open = "browser"`.
#'
#' @inheritParams render_blender
#' @param mode `"keyframes"` for a contact sheet or `"video"` for a looping
#'   clip.
#' @param scale,samples Size and quality; the defaults are much cheaper than
#'   [render_blender()] with `preview = TRUE`.
#' @param open Where to show the result: the `"viewer"` pane (falls back to
#'   the browser when there is none), the `"browser"`, or `"none"`.
#' @return The rendered media paths, invisibly, with the HTML page as the
#'   `"html"` attribute and the beat timeline as the `"timeline"` attribute.
#' @export
#' @examplesIf has_blender()
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' preview_blender(gg_story(p) + beat_show("Opening", duration = 2))
preview_blender <- function(
  x,
  storyboard = NULL,
  theme = NULL,
  direction = NULL,
  mode = c("keyframes", "video"),
  scale = 0.35,
  samples = 8,
  frames = NULL,
  open = c("viewer", "browser", "none"),
  blender_path = find_blender(),
  timeout = 3600
) {
  mode <- rlang::arg_match(mode)
  open <- rlang::arg_match(open)

  dir <- file.path(tempdir(), "ggblender-preview", basename(tempfile("p")))
  dir.create(dir, recursive = TRUE)

  video <- mode == "video"
  media <- render_blender(
    x,
    storyboard = storyboard,
    theme = theme,
    direction = direction,
    output = file.path(dir, "preview"),
    format = if (video) "mp4" else "png",
    preview = TRUE,
    scale = scale,
    samples = samples,
    frames = if (video) frames else frames %||% "beats",
    blender_path = blender_path,
    timeout = timeout
  )
  timeline <- attr(media, "timeline")
  if (video) {
    rows <- seq_len(nrow(timeline))
    captions <- vapply(rows, \(i) preview_caption(timeline[i, ]), character(1))
  } else {
    shown <- resolve_still_frames(frames %||% "beats", timeline)
    rows <- findInterval(shown, timeline$start_frame)
    captions <- vapply(seq_along(rows), \(i) {
      sprintf("%s [frame %d]", preview_caption(timeline[rows[i], ]), shown[i])
    }, character(1))
  }

  html <- file.path(dir, "index.html")
  writeLines(preview_html(basename(media), captions, video), html, useBytes = TRUE)
  if (open != "none") {
    show_preview(html, open)
  }
  structure(as.vector(media), html = html, timeline = timeline) |> invisible()
}

show_preview <- function(html, open) {
  viewer <- getOption("viewer")
  if (open == "viewer" && is.function(viewer)) {
    viewer(html)
  } else {
    utils::browseURL(html)
  }
  invisible(html)
}

html_escape <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  gsub(">", "&gt;", text, fixed = TRUE)
}

preview_caption <- function(row) {
  label <- if (nzchar(row$note)) row$note else paste("Beat", row$beat)
  sprintf(
    "Beat %d: %s (%s, %.1f-%.1f s)",
    row$beat, label, row$camera, row$start_s, row$end_s
  )
}

preview_html <- function(files, captions, video) {
  captions <- html_escape(captions)
  body <- if (video) {
    c(
      sprintf("<video src=\"%s\" controls loop autoplay muted playsinline></video>", files),
      paste0("<p>", captions, "</p>")
    )
  } else {
    sprintf("<figure><img src=\"%s\"><figcaption>%s</figcaption></figure>", files, captions)
  }
  c(
    "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><style>",
    "body{background:#111;color:#ddd;font:13px sans-serif;margin:8px}",
    "video,img{width:100%;display:block}",
    "figure{margin:0 0 12px}figcaption,p{padding:4px 0}",
    "</style></head><body>",
    body,
    "</body></html>"
  )
}
