binary_threshold <- 2000L
instanced_warn_threshold <- 100000L
buffer_floats <- 10L

# Compile every supported layer of a built plot into scene-ready lists.
compile_layers <- function(entity, dir = NULL) {
  builts <- c(list(entity@built), entity@states)
  panels <- lapply(builts, \(b) b@layout$panel_params[[1]])
  layers <- list()
  radius_scale <- point_style_of(entity@plot)$scale

  for (i in seq_along(entity@plot@layers)) {
    geom <- class(entity@plot@layers[[i]]$geom)[1]
    if (geom != "GeomPoint") {
      cli::cli_warn(c(
        "Layer {i} of plot {.val {entity@id}} uses unsupported geom {.cls {geom}}.",
        "i" = "It will be skipped; only {.cls GeomPoint} is supported so far."
      ))
      next
    }
    layers[[length(layers) + 1L]] <- if (length(builts) == 1L) {
      compile_point_layer(
        builts[[1]]@data[[i]],
        panel = panels[[1]],
        plot_id = entity@id,
        layer_index = i,
        point_mode = entity@point_mode,
        dir = dir,
        radius_scale = radius_scale,
        focus = focus_mask(builts[[1]], i, entity@id)
      )
    } else {
      compile_morph_layer(
        lapply(builts, \(b) b@data[[i]]),
        panels = panels,
        plot_id = entity@id,
        layer_index = i,
        point_mode = entity@point_mode,
        dir = dir,
        radius_scale = radius_scale,
        focuses = lapply(builts, focus_mask, layer_index = i, plot_id = entity@id)
      )
    }
  }
  layers
}

warn_if_too_dense <- function(n, plot_id, point_mode) {
  if (n > instanced_warn_threshold && point_mode != "native_cloud") {
    cli::cli_warn(c(
      "Plot {.val {plot_id}} has {format(n, big.mark = ',')} unaggregated points drawn as instanced meshes.",
      "i" = "Use {.code point_mode = \"native_cloud\"} (up to ~1M points) or pre-bin the data in R."
    ))
  }
}

# Every state shares one element order, so Blender can interpolate attributes
# index-by-index. `data` is state_1; `states` lists state_1..state_K.
compile_morph_layer <- function(datas, panels, plot_id, layer_index, point_mode, dir, focuses, radius_scale = 1) {
  mats <- align_states(datas, panels, plot_id, layer_index, focuses, radius_scale)
  n <- nrow(mats[[1]])
  warn_if_too_dense(n, plot_id, point_mode)

  states <- lapply(seq_along(mats), function(k) {
    if (n > binary_threshold) {
      write_point_buffer(mats[[k]], plot_id, layer_index, dir, state = k)
    } else {
      inline_point_data(mats[[k]])
    }
  })
  names(states) <- paste0("state_", seq_along(states))

  list(
    geom = "GeomPoint",
    point_mode = point_mode,
    count = n,
    data = states[[1]],
    states = states
  )
}

# Match observations across states by element_id (or row index when every state
# has the same row count). Elements absent from a state keep the position and
# colour of their nearest state that has them, with alpha 0, so they fade.
align_states <- function(datas, panels, plot_id, layer_index, focuses = NULL, radius_scale = 1) {
  k <- length(datas)
  has_id <- vapply(datas, \(d) !is.null(d[["element_id"]]), logical(1))
  rows <- vapply(datas, nrow, integer(1))

  if (any(has_id) && !all(has_id)) {
    cli::cli_abort(c(
      "Layer {layer_index} of plot {.val {plot_id}} sets {.field element_id} in only some states.",
      "i" = "Map {.code aes(element_id = ...)} in every state, or in none."
    ))
  }
  if (!any(has_id) && length(unique(rows)) > 1L) {
    cli::cli_abort(c(
      "States of layer {layer_index} in plot {.val {plot_id}} have different row counts ({toString(rows)}).",
      "i" = "Map {.code aes(element_id = ...)} so observations can be matched across states."
    ))
  }

  keys <- lapply(datas, function(d) as.character(d[["element_id"]] %||% seq_len(nrow(d))))
  for (j in seq_len(k)) {
    if (anyDuplicated(keys[[j]])) {
      cli::cli_abort(
        "{.field element_id} values must be unique within state {j} of layer {layer_index} in plot {.val {plot_id}}."
      )
    }
  }
  universe <- unique(unlist(keys))
  n <- length(universe)

  numeric_ids <- all(has_id) && all(vapply(datas, \(d) is.numeric(d[["element_id"]]), logical(1)))
  ids <- if (numeric_ids) {
    unlist(lapply(datas, \(d) d[["element_id"]]))[match(universe, unlist(keys))]
  } else {
    seq_len(n)
  }

  mats <- vector("list", k)
  present <- matrix(FALSE, n, k)
  for (j in seq_len(k)) {
    idx <- match(universe, keys[[j]])
    present[, j] <- !is.na(idx)
    mat <- point_matrix(
      datas[[j]], panels[[j]],
      id = ids[match(keys[[j]], universe)],
      focus = focuses[[j]],
      radius_scale = radius_scale
    )
    mats[[j]] <- mat[idx, , drop = FALSE]
  }

  filled <- present
  for (d in seq_len(k - 1L)) {
    for (j in seq_len(k)) {
      for (src in c(j - d, j + d)) {
        if (src < 1L || src > k) next
        take <- which(!filled[, j] & present[, src])
        if (length(take) == 0L) next
        mats[[j]][take, ] <- mats[[src]][take, ]
        filled[take, j] <- TRUE
      }
    }
  }
  for (j in seq_len(k)) {
    mats[[j]][, "element_id"] <- ids
    mats[[j]][!present[, j], "a"] <- 0
  }
  mats
}

compile_point_layer <- function(data, panel, plot_id, layer_index, point_mode, dir, focus = NULL, radius_scale = 1) {
  n <- nrow(data)
  mat <- point_matrix(data, panel, focus = focus, radius_scale = radius_scale)
  warn_if_too_dense(n, plot_id, point_mode)

  list(
    geom = "GeomPoint",
    point_mode = point_mode,
    count = n,
    data = if (n > binary_threshold) {
      write_point_buffer(mat, plot_id, layer_index, dir)
    } else {
      inline_point_data(mat)
    }
  )
}

# Columns: x, y, z, r, g, b, a, element_id, focus, radius. Positions are
# normalised to [0, 1]; z is a depth offset in [-0.5, 0.5] (0 unless `z` is
# mapped); focus is 1 for spotlit rows; radius is relative to the default
# point radius (ggplot's default `size` of 1.5 gives 1).
default_point_size <- 1.5

rescale_to_panel <- function(v, rng) {
  if (is.null(rng) || length(rng) != 2L || diff(rng) == 0) {
    rng <- range(v, na.rm = TRUE)
  }
  if (diff(rng) == 0) {
    return(rep(0.5, length(v)))
  }
  (v - rng[1]) / diff(rng)
}

point_depth <- function(data) {
  z <- data[["z"]]
  if (!is.numeric(z) || all(is.na(z))) {
    return(rep(0, nrow(data)))
  }
  depth <- rescale_to_panel(z, NULL) - 0.5
  depth[is.na(depth)] <- 0
  depth
}

point_radius <- function(data, radius_scale) {
  size <- data[["size"]]
  rel <- if (is.numeric(size)) size / default_point_size else rep(1, nrow(data))
  rel[is.na(rel) | rel < 0] <- 1
  rel * radius_scale
}

point_matrix <- function(data, panel, id = NULL, focus = NULL, radius_scale = 1) {
  n <- nrow(data)
  rescale01 <- rescale_to_panel

  colour <- data[["colour"]] %||% rep("black", n)
  colour[is.na(colour)] <- "grey50"
  rgba <- t(grDevices::col2rgb(colour, alpha = TRUE)) / 255
  if (!is.null(data[["alpha"]])) {
    rgba[, 4] <- rgba[, 4] * ifelse(is.na(data[["alpha"]]), 1, data[["alpha"]])
  }

  id <- id %||% data[["element_id"]] %||% seq_len(n)
  if (!is.numeric(id)) {
    id <- as.integer(factor(id))
  }

  cbind(
    x = rescale01(data$x, panel$x.range),
    y = rescale01(data$y, panel$y.range),
    z = point_depth(data),
    r = rgba[, 1],
    g = rgba[, 2],
    b = rgba[, 3],
    a = rgba[, 4],
    element_id = id,
    focus = focus %||% rep(1, n),
    radius = point_radius(data, radius_scale)
  )
}

inline_point_data <- function(mat) {
  list(
    storage = "inline",
    x = unname(mat[, "x"]),
    y = unname(mat[, "y"]),
    z = unname(mat[, "z"]),
    r = unname(mat[, "r"]),
    g = unname(mat[, "g"]),
    b = unname(mat[, "b"]),
    a = unname(mat[, "a"]),
    element_id = unname(mat[, "element_id"]),
    focus = unname(mat[, "focus"]),
    radius = unname(mat[, "radius"])
  )
}

write_point_buffer <- function(mat, plot_id, layer_index, dir, state = NULL) {
  if (is.null(dir)) {
    cli::cli_abort("{.arg dir} is required to write binary buffers for more than {binary_threshold} elements.")
  }
  suffix <- if (is.null(state)) "" else sprintf("_state%d", state)
  rel_path <- file.path("data", sprintf("%s_layer%d%s.bin", plot_id, layer_index, suffix))
  abs_path <- file.path(dir, rel_path)
  dir.create(dirname(abs_path), recursive = TRUE, showWarnings = FALSE)
  write_float32(as.numeric(t(mat)), abs_path)

  stride <- buffer_floats * 4L
  list(
    storage = "binary",
    path = gsub("\\\\", "/", rel_path),
    dtype = "float32",
    endian = "little",
    count = nrow(mat),
    stride_bytes = stride,
    attributes = list(
      position = list(offset_bytes = 0L, components = 3L),
      color = list(offset_bytes = 12L, components = 4L),
      element_id = list(offset_bytes = 28L, components = 1L),
      focus = list(offset_bytes = 32L, components = 1L),
      radius = list(offset_bytes = 36L, components = 1L)
    )
  )
}

write_float32 <- function(values, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeBin(as.numeric(values), con, size = 4L, endian = "little")
  invisible(path)
}

read_float32 <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  readBin(con, "numeric", n = file.size(path) %/% 4L, size = 4L, endian = "little")
}
