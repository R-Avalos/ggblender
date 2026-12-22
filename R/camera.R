camera_kinds <- c("static", "push_in", "orbit", "follow_path")

# Deliberately conservative limits: the camera glides, nudges, and tracks, but
# never circles or dives into the data.
max_orbit_sweep <- 45
max_push_in <- 0.5
max_follow_zoom <- 3

CameraMove <- S7::new_class(
  "CameraMove",
  properties = list(
    kind = S7::class_character,
    options = S7::new_property(S7::class_list, default = list())
  ),
  validator = function(self) {
    single_number <- function(v) is.numeric(v) && length(v) == 1L && !is.na(v)
    if (length(self@kind) != 1L || !self@kind %in% camera_kinds) {
      return(paste0("@kind must be one of: ", paste(camera_kinds, collapse = ", "), "."))
    }
    opts <- self@options
    switch(
      self@kind,
      orbit = {
        sweep <- opts$sweep
        if (!single_number(sweep) || sweep == 0 || abs(sweep) > max_orbit_sweep) {
          return(sprintf(
            "@sweep must be a non-zero number of degrees no larger than %s either way; the camera never circles the data.",
            max_orbit_sweep
          ))
        }
      },
      push_in = {
        amount <- opts$amount
        if (!single_number(amount) || amount <= 0 || amount > max_push_in) {
          return(sprintf("@amount must be a number in (0, %s].", max_push_in))
        }
      },
      follow_path = {
        if (!is.character(opts$plot) || length(opts$plot) != 1L || is.na(opts$plot)) {
          return("@plot must be the id of the plot to follow a path across.")
        }
        if (length(opts$x) < 2L || length(opts$x) != length(opts$y)) {
          return("@x and @y must give the same number of waypoints, at least two.")
        }
        if (!single_number(opts$zoom) || opts$zoom < 1 || opts$zoom > max_follow_zoom) {
          return(sprintf("@zoom must be a number between 1 and %s.", max_follow_zoom))
        }
      }
    )
    NULL
  }
)

#' Camera moves
#'
#' Pass these to the `camera` argument of [beat_show()], [beat_morph()], or
#' [add_beat()]. The moves are deliberately restrained: data is easiest to read
#' from a steady, frontal viewpoint, so the camera may drift, nudge, or track
#' but can never spin around the plot.
#'
#' - `camera_static()` holds still.
#' - `camera_push_in()` glides slowly toward the plot. `amount` is the share of
#'   the viewing distance closed, up to 0.5.
#' - `camera_orbit()` swings gently across `sweep` degrees in total, centred on
#'   the framing angle. Capped at 45 degrees; there is no way to orbit further.
#' - `camera_follow_path()` tracks across the plot through waypoints given in
#'   data coordinates, at a constant `zoom` up to 3x and without rotating. Use
#'   it to walk the viewer along a route or from one observation to the next.
#'
#' The strings `"static"`, `"push_in"`, and `"orbit"` are shorthand for the
#' default move of each kind.
#'
#' @param amount Share of the camera distance closed over the beat, in (0, 0.5].
#' @param sweep Total orbit arc in degrees, between -45 and 45 (not 0). A
#'   negative value swings the other way.
#' @param plot Id of the plot whose data coordinates `x` and `y` use.
#' @param x,y Waypoints in the data coordinates of `plot`: at least two values
#'   each, which must fall inside the plot panel. Discrete scales take levels.
#' @param zoom Magnification while following the path, from 1 (the full frame)
#'   to 3.
#' @return A `CameraMove` object.
#' @export
#' @name camera
#' @examples
#' camera_push_in()
#' camera_orbit(sweep = 30)
#' camera_follow_path("plot_1", x = c(2, 3, 4.5), y = c(30, 22, 15))
camera_static <- function() {
  CameraMove(kind = "static")
}

#' @rdname camera
#' @export
camera_push_in <- function(amount = 0.2) {
  CameraMove(kind = "push_in", options = list(amount = amount))
}

#' @rdname camera
#' @export
camera_orbit <- function(sweep = 20) {
  CameraMove(kind = "orbit", options = list(sweep = sweep))
}

#' @rdname camera
#' @export
camera_follow_path <- function(plot, x, y, zoom = 1.5) {
  if (!is.character(plot)) {
    cli::cli_abort("{.arg plot} must be the id of a plot, not {.obj_type_friendly {plot}}.")
  }
  CameraMove(
    kind = "follow_path",
    options = list(plot = plot, x = as.list(x), y = as.list(y), zoom = zoom)
  )
}

as_camera_move <- function(camera) {
  if (S7::S7_inherits(camera, CameraMove)) {
    return(camera)
  }
  shorthand <- setdiff(camera_kinds, "follow_path")
  if (is.character(camera) && length(camera) == 1L && camera %in% shorthand) {
    return(switch(
      camera,
      static = camera_static(),
      push_in = camera_push_in(),
      orbit = camera_orbit()
    ))
  }
  cli::cli_abort(c(
    "@camera must be one of {.val {shorthand}} or a camera move.",
    "i" = "Use {.fn camera_push_in}, {.fn camera_orbit}, or {.fn camera_follow_path}."
  ))
}

S7::method(as_scene_list, CameraMove) <- function(x, stage = NULL, ...) {
  opts <- x@options
  if (x@kind != "follow_path") {
    return(opts)
  }
  if (is.null(stage)) {
    cli::cli_abort("{.fn camera_follow_path} needs a stage to resolve its waypoints.")
  }
  ids <- vapply(stage@plots, function(p) p@id, character(1))
  if (!opts$plot %in% ids) {
    cli::cli_abort(c(
      "{.fn camera_follow_path} follows plot {.val {opts$plot}}, which is not on the stage.",
      "i" = "Plots on the stage: {.val {ids}}."
    ))
  }
  target <- stage@plots[[match(opts$plot, ids)]]
  what <- "a camera_follow_path() waypoint"
  unit <- function(axis) {
    vapply(
      opts[[axis]],
      function(v) data_to_unit(target@built, axis, v, target@id, what),
      numeric(1)
    )
  }
  list(plot = opts$plot, x = unit("x"), y = unit("y"), zoom = opts$zoom)
}
