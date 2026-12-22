Anchor <- S7::new_class(
  "Anchor",
  properties = list(
    plot = S7::class_character,
    x = S7::class_any,
    y = S7::class_any,
    z_offset = S7::new_property(S7::class_double, default = 0.3),
    depth = S7::new_property(S7::class_double, default = 0.5),
    scale = S7::new_property(S7::class_double, default = 0.45),
    leader = S7::new_property(S7::class_logical, default = TRUE)
  ),
  validator = function(self) {
    single <- function(v) length(v) == 1L && !is.na(v)
    if (!single(self@plot) || !nzchar(self@plot)) {
      return("@plot must be the id of the plot to anchor to.")
    }
    for (axis in c("x", "y")) {
      v <- S7::prop(self, axis)
      if (!(is.numeric(v) || is.character(v) || is.factor(v)) || !single(v)) {
        return(sprintf("@%s must be a single data value (number or discrete level).", axis))
      }
    }
    if (!single(self@z_offset) || self@z_offset < 0) {
      return("@z_offset must be a single non-negative number of stage units.")
    }
    if (!single(self@depth) || self@depth < 0) {
      return("@depth must be a single non-negative number of stage units.")
    }
    if (!single(self@scale) || self@scale <= 0 || self@scale > 1) {
      return("@scale must be a single number in (0, 1].")
    }
    if (!single(self@leader)) {
      return("@leader must be TRUE or FALSE.")
    }
    NULL
  }
)

#' Anchor a popup chart to a data point
#'
#' Places a plot in a [blender_stage()] relative to a data point of another
#' plot, so a small popup chart floats just above the observation it explains.
#' Coordinates are in the data units of the plot being anchored to, so no 3D
#' math is needed. Pass the result to the `anchor` argument of [add_plot()] or
#' [plot_entity()].
#'
#' The popup is centred horizontally on the data point, drawn at a reduced
#' `scale`, and joined to the point by a thin leader line. The plot being
#' anchored to must be added to the stage first.
#'
#' @param plot Id of the plot to anchor to, e.g. `"flyway_map"` (or
#'   `"plot_1"` for an unnamed first plot).
#' @param x,y Data coordinates in the anchored-to plot: numbers for continuous
#'   scales, or a level for discrete scales. Must fall inside the plot panel.
#' @param z_offset Vertical gap in stage units between the data point and the
#'   lower edge of the popup, including its axis labels.
#' @param depth How far in front of the anchored-to plot the popup floats, in
#'   stage units.
#' @param scale Size of the popup relative to a full-size plot, in (0, 1].
#' @param leader Whether to draw a leader line from the data point to the popup.
#' @return An `Anchor` object.
#' @export
#' @examples
#' library(ggplot2)
#' map <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#' popup <- ggplot(mtcars, aes(factor(cyl))) + geom_bar()
#' blender_stage(plot_entity(map, id = "flyway_map")) |>
#'   add_plot(
#'     plot_entity(popup, id = "popup"),
#'     anchor = anchor_data("flyway_map", x = 3, y = 20, z_offset = 0.5)
#'   )
anchor_data <- function(
  plot,
  x,
  y,
  z_offset = 0.3,
  depth = 0.5,
  scale = 0.45,
  leader = TRUE
) {
  if (!is.character(plot)) {
    cli::cli_abort("{.arg plot} must be the id of a plot, not {.obj_type_friendly {plot}}.")
  }
  Anchor(
    plot = plot,
    x = x,
    y = y,
    z_offset = as.double(z_offset),
    depth = as.double(depth),
    scale = as.double(scale),
    leader = leader
  )
}

# Data coordinates -> position within the panel, 0 (left/bottom) to 1.
data_to_unit <- function(built, axis, value, plot_id, what) {
  panel <- built@layout$panel_params[[1]]
  scale <- if (axis == "x") {
    built@layout$panel_scales_x[[1]]
  } else {
    built@layout$panel_scales_y[[1]]
  }
  if (scale$is_discrete()) {
    pos <- as.numeric(scale$map(as.character(value)))
  } else if (is.numeric(value)) {
    pos <- as.numeric(scale$transform(value))
  } else {
    pos <- NA_real_
  }
  if (is.na(pos)) {
    cli::cli_abort(
      "{.arg {axis}} of {what} is {.val {value}}, which is not on the {axis} scale of plot {.val {plot_id}}."
    )
  }
  unit <- rescale_to_panel(pos, panel[[paste0(axis, ".range")]])
  if (unit < -1e-8 || unit > 1 + 1e-8) {
    cli::cli_abort(c(
      "{.arg {axis}} of {what} falls outside the panel of plot {.val {plot_id}}.",
      "i" = "Use a data value within the plotted range."
    ))
  }
  unit
}

# Position of the anchor in the target plot's panel, as plain scene data.
resolve_anchor <- function(anchor, target, plot_id) {
  what <- sprintf("the anchor of plot %s", plot_id)
  list(
    plot = anchor@plot,
    x = data_to_unit(target@built, "x", anchor@x, target@id, what),
    y = data_to_unit(target@built, "y", anchor@y, target@id, what),
    z_offset = anchor@z_offset,
    depth = anchor@depth,
    leader = anchor@leader
  )
}
