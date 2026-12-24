point_modes <- c("sphere", "flat", "native_cloud")

PlotEntity <- S7::new_class(
  "PlotEntity",
  properties = list(
    id = S7::class_character,
    plot = S7::class_any,
    built = S7::class_any,
    position = S7::new_property(S7::class_double, default = quote(c(0, 0, 0))),
    point_mode = S7::new_property(S7::class_character, default = "sphere"),
    states = S7::new_property(S7::class_list, default = list()),
    anchor = S7::new_property(S7::new_union(Anchor, NULL), default = NULL)
  ),
  validator = function(self) {
    if (!all(vapply(self@states, inherits, logical(1), "ggplot_built"))) {
      return("@states must contain only ggplot_build() results.")
    }
    if (length(self@point_mode) != 1L || !self@point_mode %in% point_modes) {
      return(sprintf("@point_mode must be one of %s.", toString(dQuote(point_modes, FALSE))))
    }
    if (!ggplot2::is_ggplot(self@plot)) {
      return("@plot must be a ggplot object.")
    }
    if (!inherits(self@built, "ggplot_built")) {
      return("@built must be the result of ggplot2::ggplot_build().")
    }
    if (length(self@id) != 1L || is.na(self@id) || !nzchar(self@id)) {
      return("@id must be a single non-empty string.")
    }
    if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", self@id)) {
      return("@id must start with a letter and contain only letters, digits, or underscores.")
    }
    if (length(self@position) != 3L || anyNA(self@position)) {
      return("@position must be a numeric vector of length 3 (x, y, z).")
    }
    NULL
  }
)

#' Wrap a ggplot as a plot entity
#'
#' Compiles a ggplot with [ggplot2::ggplot_build()] and attaches a semantic id
#' and a position in the 3D stage.
#'
#' @param plot A [ggplot2::ggplot()] object.
#' @param id Semantic identifier, e.g. `"flyway_map"`.
#' @param position Numeric `c(x, y, z)` anchor in stage units.
#' @param point_mode How points are drawn: `"sphere"` (the default, lit 3D
#'   spheres), `"flat"` (discs facing the camera, closest to the 2D plot), or
#'   `"native_cloud"` for very large point counts (up to ~1M). `NULL` uses the
#'   mode set with [point_style()] on the plot, or `"sphere"`.
#' @param anchor An optional [anchor_data()] that places the plot as a popup
#'   relative to a data point of another plot. It overrides `position`.
#' @return A `PlotEntity` object.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' plot_entity(p, id = "cars")
plot_entity <- function(
  plot,
  id = "plot_1",
  position = c(0, 0, 0),
  point_mode = NULL,
  anchor = NULL
) {
  if (!ggplot2::is_ggplot(plot)) {
    cli::cli_abort("{.arg plot} must be a {.cls ggplot} object, not {.obj_type_friendly {plot}}.")
  }
  point_mode <- point_mode %||% point_style_of(plot)$mode %||% "sphere"
  PlotEntity(
    id = id,
    plot = plot,
    built = ggplot2::ggplot_build(plot),
    position = as.double(position),
    point_mode = point_mode,
    anchor = anchor
  )
}

#' Add a morph state to a plot entity
#'
#' Appends another plot as the next state (`state_2`, `state_3`, ...) of an
#' entity. Observations are matched across states by the `element_id`
#' aesthetic, or by row index when every state has the same number of rows, so
#' a [transition_morph()] between beats can interpolate each point.
#'
#' @param entity A [plot_entity()], or a ggplot (wrapped with id `"plot_1"`).
#' @param plot A [ggplot2::ggplot()] with the same layers (geoms) as `entity`.
#' @return The updated `PlotEntity`.
#' @export
#' @examples
#' base <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' later <- ggplot2::ggplot(mtcars, ggplot2::aes(hp, mpg)) + ggplot2::geom_point()
#' plot_entity(base, id = "cars") |> add_state(later)
add_state <- function(entity, plot) {
  if (!S7::S7_inherits(entity, PlotEntity)) {
    entity <- plot_entity(entity)
  }
  if (!ggplot2::is_ggplot(plot)) {
    cli::cli_abort("{.arg plot} must be a {.cls ggplot} object, not {.obj_type_friendly {plot}}.")
  }
  geoms <- function(p) vapply(p@layers, \(l) class(l$geom)[1], character(1))
  if (!identical(geoms(plot), geoms(entity@plot))) {
    cli::cli_abort(c(
      "A new state must have the same layers as the original plot.",
      "i" = "Expected geoms {.cls {geoms(entity@plot)}}, got {.cls {geoms(plot)}}."
    ))
  }
  S7::set_props(
    entity,
    states = c(entity@states, list(ggplot2::ggplot_build(plot)))
  )
}

S7::method(as_scene_list, PlotEntity) <- function(x, dir = NULL, ...) {
  panel <- x@built@layout$panel_params[[1]]
  list(
    id = x@id,
    position = x@position,
    state_count = length(x@states) + 1L,
    x_range = as.numeric(panel$x.range),
    y_range = as.numeric(panel$y.range),
    axes = compile_axes(x@built),
    legend = compile_legend(x@built),
    layers = compile_layers(x, dir = dir),
    callouts = unname(compile_callouts(x))
  )
}
