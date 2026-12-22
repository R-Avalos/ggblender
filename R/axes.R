# Axis titles, tick breaks, and tick labels for a built plot, with break
# positions normalised to [0, 1] like point positions (see point_matrix()).
compile_axes <- function(built) {
  panel <- built@layout$panel_params[[1]]
  labs <- ggplot2::get_labs(built@plot)
  list(
    title = scalar_label(labs$title),
    subtitle = scalar_label(labs$subtitle),
    x = compile_axis(panel$x, panel$x.range, labs$x),
    y = compile_axis(panel$y, panel$y.range, labs$y)
  )
}

compile_axis <- function(view_scale, range, title) {
  breaks <- tryCatch(view_scale$get_breaks(), error = \(e) NULL)
  labels <- tryCatch(view_scale$get_labels(), error = \(e) NULL)
  out <- list(
    title = scalar_label(title),
    breaks = I(numeric()),
    labels = I(character())
  )
  if (is.null(breaks) || is.null(labels) || length(range) != 2L || diff(range) == 0) {
    return(out)
  }
  breaks <- as.numeric(breaks)
  labels <- as.character(unlist(labels))
  pos <- (breaks - range[1]) / diff(range)
  keep <- !is.na(pos) & pos >= -1e-8 & pos <= 1 + 1e-8 & !is.na(labels)
  out$breaks <- I(pos[keep])
  out$labels <- I(labels[keep])
  out
}

# Plot titles may be NULL, waiver(), or an expression; keep plain strings only.
scalar_label <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)) x else NULL
}

# Colour legend as parallel title / label / colour entries, or NULL when the
# plot has no colour scale or hides its legend.
compile_legend <- function(built) {
  plot <- built@plot
  if (identical(plot@theme$legend.position, "none")) {
    return(NULL)
  }
  scale <- plot@scales$get_scales("colour")
  if (is.null(scale)) {
    return(NULL)
  }
  breaks <- tryCatch(scale$get_breaks(), error = \(e) NULL)
  if (is.null(breaks)) {
    return(NULL)
  }
  if (!scale$is_discrete()) {
    limits <- scale$get_limits()
    breaks <- breaks[!is.na(breaks) & breaks >= limits[1] & breaks <= limits[2]]
  }
  breaks <- breaks[!is.na(breaks)]
  if (length(breaks) == 0L) {
    return(NULL)
  }
  colours <- as.character(scale$map(breaks))
  labels <- as.character(unlist(scale$get_labels(breaks)))
  rgb <- t(grDevices::col2rgb(colours)) / 255
  list(
    title = scalar_label(ggplot2::get_labs(plot)$colour),
    labels = I(labels),
    r = I(unname(rgb[, 1])),
    g = I(unname(rgb[, 2])),
    b = I(unname(rgb[, 3]))
  )
}
