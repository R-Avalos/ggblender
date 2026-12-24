#' @importFrom ggplot2 update_ggplot
NULL

max_callouts <- 50L

FocusSubset <- S7::new_class(
  "FocusSubset",
  properties = list(expr = S7::class_any),
  validator = function(self) {
    if (!rlang::is_quosure(self@expr)) {
      return("@expr must be a quosure.")
    }
    NULL
  }
)

CalloutPoint <- S7::new_class(
  "CalloutPoint",
  properties = list(expr = S7::class_any, label = S7::class_any),
  validator = function(self) {
    if (!rlang::is_quosure(self@expr)) {
      return("@expr must be a quosure.")
    }
    if (!is.null(self@label) && !rlang::is_quosure(self@label)) {
      return("@label must be NULL or a quosure.")
    }
    NULL
  }
)

#' Narrative modifiers for a plot
#'
#' Add these to a ggplot with `+` to say which observations matter. They do
#' not change the 2D plot; they are read when the plot is rendered in Blender.
#'
#' - `focus_subset()` marks the rows where `expr` is `TRUE` as the focus. The
#'   rest are dimmed and the focus is lit by a spotlight, to a degree set by
#'   the `spotlight` of the direction (see [direct_forensic()]). Several
#'   `focus_subset()` calls combine: a row is focused if any of them match.
#' - `callout_point()` floats a label above each row where `expr` is `TRUE`.
#'   Its size is set by the `callout_scale` of the direction (see
#'   [direct_social()]). Callouts are placed on the first point layer and
#'   are not supported on plots with morph states (see [add_state()]); they
#'   are skipped with a warning.
#'
#' Both evaluate their arguments against the layer data, like
#' [dplyr::filter()]. The layer must keep one row per observation (the
#' identity stat), so that rows can be matched to points.
#'
#' @param expr An expression evaluated against the layer data that returns a
#'   logical vector with one value per row, e.g. `cyl == 8`.
#' @param label An expression evaluated against the layer data for the callout
#'   text, e.g. `"Heaviest"` or `paste(name, mpg)`. `NULL` (the default)
#'   shows the y value.
#' @return A plot modifier to add to a ggplot with `+`.
#' @export
#' @name plot-modifiers
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   focus_subset(cyl == 8) +
#'   callout_point(mpg == max(mpg), label = "Most efficient")
focus_subset <- function(expr) {
  FocusSubset(expr = rlang::enquo(expr))
}

#' @rdname plot-modifiers
#' @export
callout_point <- function(expr, label = NULL) {
  label <- rlang::enquo(label)
  CalloutPoint(
    expr = rlang::enquo(expr),
    label = if (rlang::quo_is_null(label)) NULL else label
  )
}

add_modifier <- function(plot, key, modifier) {
  meta <- plot@meta
  meta$ggblender[[key]] <- c(meta$ggblender[[key]], list(modifier))
  plot@meta <- meta
  plot
}

S7::method(update_ggplot, list(FocusSubset, ggplot2::class_ggplot)) <-
  function(object, plot, ...) {
    add_modifier(plot, "focus", object)
  }

S7::method(update_ggplot, list(CalloutPoint, ggplot2::class_ggplot)) <-
  function(object, plot, ...) {
    add_modifier(plot, "callouts", object)
  }

PointStyle <- S7::new_class(
  "PointStyle",
  properties = list(
    mode = S7::class_any,
    scale = S7::new_property(S7::class_double, default = 1)
  ),
  validator = function(self) {
    if (!is.null(self@mode) &&
          (!is.character(self@mode) || length(self@mode) != 1L || !self@mode %in% point_modes)) {
      return(sprintf("@mode must be NULL or one of %s.", toString(dQuote(point_modes, FALSE))))
    }
    if (length(self@scale) != 1L || is.na(self@scale) || self@scale <= 0) {
      return("@scale must be a single positive number.")
    }
    NULL
  }
)

#' Style the points of a plot in 3D
#'
#' Add this to a ggplot with `+` to choose how `geom_point()` is drawn in
#' Blender. Without it, points are lit spheres sized by the ggplot `size`
#' aesthetic. A third dimension is opt-in: map `aes(z = ...)` and points are
#' pushed towards or away from the camera. Plots without a `z` mapping stay
#' flat.
#'
#' @param mode `"sphere"` (lit 3D spheres), `"flat"` (discs facing the camera),
#'   or `"native_cloud"` (unlit point cloud for up to ~1M points). `NULL`
#'   keeps the default, `"sphere"`.
#' @param scale A single positive number that multiplies every point radius.
#' @return A plot modifier to add to a ggplot with `+`.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg, size = hp, z = disp)) +
#'   geom_point() +
#'   point_style(mode = "sphere", scale = 1.5)
point_style <- function(mode = NULL, scale = 1) {
  PointStyle(mode = mode, scale = as.double(scale))
}

S7::method(update_ggplot, list(PointStyle, ggplot2::class_ggplot)) <-
  function(object, plot, ...) {
    add_modifier(plot, "point_style", object)
  }

# Later point_style() calls override the mode; scales multiply.
point_style_of <- function(plot) {
  out <- list(mode = NULL, scale = 1)
  for (mod in plot@meta$ggblender$point_style) {
    out$mode <- mod@mode %||% out$mode
    out$scale <- out$scale * mod@scale
  }
  out
}

# The data a layer's expressions see: one row per built row, or an error.
layer_frame <- function(built, layer_index, plot_id) {
  plot <- built@plot
  frame <- plot@layers[[layer_index]]$layer_data(plot@data)
  if (!is.data.frame(frame) || nrow(frame) != nrow(built@data[[layer_index]])) {
    cli::cli_abort(c(
      "Can't match rows of layer {layer_index} of plot {.val {plot_id}} to its points.",
      "i" = "{.fn focus_subset} and {.fn callout_point} need a layer that draws one point per data row."
    ))
  }
  frame
}

eval_rows <- function(quo, frame, fn, plot_id, layer_index) {
  tryCatch(
    rlang::eval_tidy(quo, frame),
    error = function(cnd) {
      cli::cli_abort(
        "Can't evaluate {.code {rlang::as_label(quo)}} in {.fn {fn}} on layer {layer_index} of plot {.val {plot_id}}.",
        parent = cnd
      )
    }
  )
}

logical_rows <- function(quo, frame, fn, plot_id, layer_index) {
  value <- eval_rows(quo, frame, fn, plot_id, layer_index)
  if (!is.logical(value) || !length(value) %in% c(1L, nrow(frame))) {
    cli::cli_abort(c(
      "{.fn {fn}} needs a logical expression with one value per row.",
      "x" = "{.code {rlang::as_label(quo)}} gave {.obj_type_friendly {value}} of length {length(value)}, not {nrow(frame)}."
    ))
  }
  value <- rep_len(value, nrow(frame))
  value[is.na(value)] <- FALSE
  value
}

# 1 for focused rows and 0 otherwise; every row is focused without
# focus_subset(), so spotlighting only acts when a plot asks for it.
focus_mask <- function(built, layer_index, plot_id) {
  n <- nrow(built@data[[layer_index]])
  mods <- built@plot@meta$ggblender$focus
  if (length(mods) == 0L) {
    return(rep(1, n))
  }
  frame <- layer_frame(built, layer_index, plot_id)
  focused <- rep(FALSE, n)
  for (mod in mods) {
    focused <- focused |
      logical_rows(mod@expr, frame, "focus_subset", plot_id, layer_index)
  }
  as.numeric(focused)
}

# Callouts as normalised (x, y) positions with label text, on the first point
# layer of the plot.
compile_callouts <- function(entity) {
  mods <- entity@built@plot@meta$ggblender$callouts
  if (length(mods) == 0L) {
    return(list())
  }
  if (length(entity@states) > 0L) {
    cli::cli_warn(c(
      "{.fn callout_point} is not supported on plot {.val {entity@id}}, which has morph states.",
      "i" = "Its callouts are skipped."
    ))
    return(list())
  }
  geoms <- vapply(entity@plot@layers, \(l) class(l$geom)[1], character(1))
  layer_index <- match("GeomPoint", geoms)
  if (is.na(layer_index)) {
    return(list())
  }

  built <- entity@built
  frame <- layer_frame(built, layer_index, entity@id)
  data <- built@data[[layer_index]]
  panel <- built@layout$panel_params[[1]]

  callouts <- list()
  for (mod in mods) {
    rows <- which(
      logical_rows(mod@expr, frame, "callout_point", entity@id, layer_index)
    )
    text <- if (is.null(mod@label)) {
      format(signif(data$y, 4), trim = TRUE)
    } else {
      as.character(
        eval_rows(mod@label, frame, "callout_point", entity@id, layer_index)
      )
    }
    if (!length(text) %in% c(1L, nrow(frame))) {
      cli::cli_abort(
        "{.arg label} of {.fn callout_point} must give one value or one per row, not {length(text)}."
      )
    }
    text <- rep_len(text, nrow(frame))
    for (row in rows) {
      callouts[[length(callouts) + 1L]] <- list(
        x = rescale_to_panel(data$x[row], panel$x.range),
        y = rescale_to_panel(data$y[row], panel$y.range),
        label = text[row]
      )
    }
  }
  if (length(callouts) > max_callouts) {
    cli::cli_abort(c(
      "Plot {.val {entity@id}} has {length(callouts)} callouts; the limit is {max_callouts}.",
      "i" = "Callouts are for a few points. Narrow the expression in {.fn callout_point}."
    ))
  }
  callouts
}
