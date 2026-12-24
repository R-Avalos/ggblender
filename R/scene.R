scene_schema_version <- 1L

#' Compile a scene description
#'
#' Combines a stage, story board, direction, and theme into a plain list ready
#' for `scene.json`. A bare ggplot (or plot entity) is wrapped in a default
#' stage, a single-beat story board, [direct_editorial()], and the `"studio"`
#' theme.
#'
#' Beat durations are scaled by the direction's pacing, and voiceover pauses
#' are added after beats with a note.
#'
#' @param x A [gg_story()], [blender_stage()], [plot_entity()], or ggplot.
#' @param storyboard A [story_board()], or `NULL` to use the story's beats
#'   (or a single default beat).
#' @param theme A [theme_cinema()], or `NULL` to use the story's theme (or the
#'   default).
#' @param direction A [direct_editorial()]-style direction, or `NULL` to use
#'   the story's direction (or the default).
#' @param dir Directory for binary data buffers (written under `data/` when a
#'   layer has more than 2,000 elements).
#' @return A named list.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' str(compile_scene(p))
#' str(compile_scene(gg_story(p) + direct_social())$direction)
compile_scene <- function(
  x,
  storyboard = NULL,
  theme = NULL,
  direction = NULL,
  dir = tempfile("ggblender")
) {
  if (S7::S7_inherits(x, Story)) {
    storyboard <- storyboard %||% x@storyboard
    theme <- theme %||% x@theme
    direction <- direction %||% x@direction
    stage <- x@stage
  } else {
    stage <- if (S7::S7_inherits(x, Stage)) x else blender_stage(x)
  }
  theme <- theme %||% theme_cinema()
  direction <- direction %||% direct_editorial()

  if (length(stage@plots) == 0L) {
    cli::cli_abort("The stage has no plots; add one with {.fn add_plot}.")
  }
  if (!is.null(storyboard) && !S7::S7_inherits(storyboard, StoryBoard)) {
    cli::cli_abort("{.arg storyboard} must be a {.cls StoryBoard}.")
  }
  if (is.null(storyboard) || length(storyboard@beats) == 0L) {
    storyboard <- add_beat(storyboard %||% story_board())
  }
  if (!S7::S7_inherits(theme, CinemaTheme)) {
    cli::cli_abort("{.arg theme} must be a {.cls CinemaTheme}.")
  }
  if (!S7::S7_inherits(direction, Direction)) {
    cli::cli_abort("{.arg direction} must be a {.cls Direction}.")
  }
  validate_morph_states(stage, storyboard)
  storyboard_list <- as_scene_list(storyboard, direction = direction, stage = stage)
  list(
    schema_version = scene_schema_version,
    theme = as_scene_list(theme, dir = dir, aspect = storyboard_list$aspect),
    direction = as_scene_list(direction),
    stage = as_scene_list(stage, dir = dir),
    storyboard = storyboard_list
  )
}

validate_morph_states <- function(stage, storyboard) {
  beats <- storyboard@beats
  max_state <- max(1L, vapply(stage@plots, \(p) length(p@states) + 1L, integer(1)))

  morphs <- which(vapply(beats, \(b) b@transition == "morph", logical(1)))
  if (length(morphs) > 0L && max_state == 1L) {
    cli::cli_abort(c(
      "{.fn transition_morph} needs at least two plot states.",
      "i" = "Add a second state with {.fn add_state}."
    ))
  }

  too_high <- which(vapply(beats, \(b) b@state > max_state, logical(1)))
  if (length(too_high) > 0L) {
    cli::cli_abort(c(
      "Beat {too_high[1]} shows state {beats[[too_high[1]]]@state}, but the stage has {max_state} state{?s}.",
      "i" = "Add states with {.fn add_state}."
    ))
  }

  if (length(beats) %in% morphs) {
    cli::cli_abort(
      "The last beat cannot use {.fn transition_morph}; there is no next beat to morph into."
    )
  }
  invisible()
}

#' Write a scene description to disk
#'
#' @inheritParams compile_scene
#' @param dir Output directory, created if needed. Binary buffers go in its
#'   `data/` subdirectory.
#' @return The path to `scene.json`, invisibly.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' write_scene(p, dir = tempfile("scene"))
write_scene <- function(
  x,
  storyboard = NULL,
  theme = NULL,
  direction = NULL,
  dir = tempfile("ggblender")
) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  scene <- compile_scene(x, storyboard = storyboard, theme = theme, direction = direction, dir = dir)
  invisible(write_scene_json(scene, dir))
}

write_scene_json <- function(scene, dir) {
  path <- file.path(dir, "scene.json")
  jsonlite::write_json(scene, path, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  path
}
