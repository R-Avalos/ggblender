Stage <- S7::new_class(
  "Stage",
  properties = list(
    plots = S7::class_list
  ),
  validator = function(self) {
    ok <- vapply(self@plots, S7::S7_inherits, logical(1), class = PlotEntity)
    if (!all(ok)) {
      return("@plots must contain only PlotEntity objects.")
    }
    ids <- vapply(self@plots, function(p) p@id, character(1))
    if (anyDuplicated(ids)) {
      return(paste0(
        "@plots must have unique ids; duplicated: ",
        paste(unique(ids[duplicated(ids)]), collapse = ", "),
        "."
      ))
    }
    for (i in seq_along(self@plots)) {
      anchor <- self@plots[[i]]@anchor
      if (!is.null(anchor) && !anchor@plot %in% ids[seq_len(i - 1L)]) {
        return(paste0(
          "plot \"", ids[i], "\" is anchored to \"", anchor@plot,
          "\", which must be added to the stage before it."
        ))
      }
    }
    NULL
  }
)

#' Create a stage
#'
#' A stage is a shared 3D world hosting one or more plot entities.
#'
#' @param ... Optional [plot_entity()] objects, or ggplots (wrapped with
#'   automatic ids `plot_1`, `plot_2`, ...).
#' @return A `Stage` object.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' blender_stage(p)
blender_stage <- function(...) {
  stage <- Stage(plots = list())
  for (x in list(...)) {
    stage <- add_plot(stage, x)
  }
  stage
}

#' Add a plot to a stage
#'
#' @param stage A [blender_stage()].
#' @param plot A [plot_entity()] or a ggplot. A ggplot is wrapped with the
#'   next automatic id.
#' @param anchor An optional [anchor_data()] that floats the plot as a popup
#'   chart next to a data point of a plot already on the stage.
#' @return The updated `Stage`.
#' @export
add_plot <- function(stage, plot, anchor = NULL) {
  if (!S7::S7_inherits(stage, Stage)) {
    cli::cli_abort("{.arg stage} must be a {.cls Stage}.")
  }
  if (!S7::S7_inherits(plot, PlotEntity)) {
    plot <- plot_entity(plot, id = paste0("plot_", length(stage@plots) + 1L))
  }
  if (!is.null(anchor)) {
    if (!S7::S7_inherits(anchor, Anchor)) {
      cli::cli_abort("{.arg anchor} must come from {.fn anchor_data}.")
    }
    plot <- S7::set_props(plot, anchor = anchor)
  }
  Stage(plots = c(stage@plots, list(plot)))
}

S7::method(as_scene_list, Stage) <- function(x, ...) {
  ids <- vapply(x@plots, function(p) p@id, character(1))
  plots <- lapply(x@plots, function(entity) {
    out <- as_scene_list(entity, ...)
    anchor <- entity@anchor
    if (!is.null(anchor)) {
      target <- x@plots[[match(anchor@plot, ids)]]
      out$anchor <- resolve_anchor(anchor, target, entity@id)
      out$scale <- anchor@scale
    }
    out
  })
  list(plots = unname(plots))
}
