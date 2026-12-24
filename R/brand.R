brand_file_names <- c("_brand.yml", "_brand.yaml", "brand.yml", "brand.yaml")
overlay_corners <- c("bottom_right", "bottom_left", "top_right", "top_left")

find_brand_file <- function(path = NULL, call = rlang::caller_env()) {
  if (!is.null(path)) {
    if (dir.exists(path)) {
      hit <- file.path(path, brand_file_names)
      hit <- hit[file.exists(hit)]
      if (length(hit) == 0L) {
        cli::cli_abort("No brand file found in {.path {path}}.", call = call)
      }
      return(normalizePath(hit[1], winslash = "/"))
    }
    if (!file.exists(path)) {
      cli::cli_abort("Brand file {.path {path}} does not exist.", call = call)
    }
    return(normalizePath(path, winslash = "/"))
  }

  dir <- normalizePath(getwd(), winslash = "/")
  repeat {
    hit <- file.path(dir, brand_file_names)
    hit <- hit[file.exists(hit)]
    if (length(hit) > 0L) {
      return(hit[1])
    }
    parent <- dirname(dir)
    if (identical(parent, dir)) {
      break
    }
    dir <- parent
  }
  cli::cli_abort(
    c(
      "Can't find a {.file _brand.yml} in the working directory or its parents.",
      "i" = "Pass the path to one with {.arg brand}."
    ),
    call = call
  )
}

hex_color <- function(x, palette, call) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    return(NULL)
  }
  x <- if (is.null(palette[[x]])) x else palette[[x]]
  tryCatch(
    grDevices::rgb(t(grDevices::col2rgb(x)), maxColorValue = 255),
    error = function(e) {
      cli::cli_abort("Can't read {.val {x}} as a colour in the brand file.", call = call)
    }
  )
}

font_family <- function(x) {
  if (is.character(x)) x[[1]] else x$family
}

is_absolute_path <- function(path) {
  grepl("^([A-Za-z]:|/|~|\\\\)", path)
}

resolve_brand_logos <- function(logo, dir) {
  images <- logo$images %||% list()
  find_path <- function(ref) {
    if (is.null(ref)) {
      return(NULL)
    }
    entry <- if (is.character(ref) && !is.null(images[[ref]])) images[[ref]] else ref
    path <- if (is.list(entry)) entry$path else entry
    if (!is.character(path) || length(path) != 1L) {
      return(NULL)
    }
    if (!is_absolute_path(path)) {
      path <- file.path(dir, path)
    }
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }

  out <- list()
  for (size in c("small", "medium", "large")) {
    ref <- logo[[size]]
    if (is.null(ref)) {
      next
    }
    variants <- if (is.list(ref) && (!is.null(ref$light) || !is.null(ref$dark))) {
      list(light = find_path(ref$light), dark = find_path(ref$dark))
    } else {
      path <- find_path(ref)
      list(light = path, dark = path)
    }
    variants$light <- variants$light %||% variants$dark
    variants$dark <- variants$dark %||% variants$light
    out[[size]] <- variants
  }
  out
}

# Reads a brand.yml file into resolved colours (as hex), font families, and
# logo paths. Colours may name entries in `color.palette`.
read_brand <- function(path = NULL, call = rlang::caller_env()) {
  rlang::check_installed("yaml", "to read a brand.yml file.")
  file <- find_brand_file(path, call)
  raw <- yaml::read_yaml(file)
  if (!is.list(raw)) {
    cli::cli_abort("{.path {file}} is not a valid brand.yml file.", call = call)
  }

  palette <- as.list(raw$color$palette %||% list())
  named <- raw$color[setdiff(names(raw$color), "palette")]
  colors <- lapply(named, hex_color, palette = palette, call = call)
  colors <- Filter(Negate(is.null), colors)

  name <- raw$meta$name
  if (is.list(name)) {
    name <- name$full %||% name$short
  }
  list(
    path = file,
    name = name,
    color = colors,
    fonts = list(
      base = font_family(raw$typography$base),
      headings = font_family(raw$typography$headings)
    ),
    logo = resolve_brand_logos(raw$logo, dirname(file))
  )
}

# Rough light/dark test on gamma-encoded values; enough to pick a logo variant
# or readable text colour.
color_luminance <- function(hex) {
  rgb <- grDevices::col2rgb(hex)[, 1] / 255
  sum(rgb * c(0.2126, 0.7152, 0.0722))
}

readable_on <- function(hex) {
  if (color_luminance(hex) > 0.55) "#111111" else "#FFFFFF"
}

has_dark_background <- function(brand, preset) {
  background <- brand$color$background
  if (is.null(background)) {
    return(preset %in% c("documentary", "neon_editorial"))
  }
  color_luminance(background) < 0.5
}

# The brand.yml `light` variant is meant for light backgrounds, `dark` for dark.
pick_brand_logo <- function(brand, dark) {
  for (size in c("medium", "small", "large")) {
    variants <- brand$logo[[size]]
    path <- if (dark) variants$dark else variants$light
    if (!is.null(path)) {
      return(path)
    }
  }
  NULL
}

LowerThird <- S7::new_class(
  "LowerThird",
  properties = list(
    title = S7::class_character,
    subtitle = S7::new_property(S7::class_character, default = ""),
    start = S7::new_property(S7::class_double, default = 0.5),
    duration = S7::new_property(S7::new_union(S7::class_double, NULL), default = 5),
    position = S7::new_property(S7::class_character, default = "bottom_left"),
    fade = S7::new_property(S7::class_double, default = 0.4)
  ),
  validator = function(self) {
    single <- function(x) length(x) == 1L && !is.na(x)
    if (!single(self@title) || !nzchar(self@title)) {
      return("@title must be a single non-empty string.")
    }
    if (!single(self@subtitle)) {
      return("@subtitle must be a single string.")
    }
    if (!single(self@start) || self@start < 0) {
      return("@start must be a single number of seconds, 0 or more.")
    }
    if (!is.null(self@duration) && (!single(self@duration) || self@duration <= 0)) {
      return("@duration must be a single positive number of seconds, or NULL.")
    }
    if (!single(self@position) || !self@position %in% c("bottom_left", "bottom_right")) {
      return("@position must be \"bottom_left\" or \"bottom_right\".")
    }
    if (!single(self@fade) || self@fade < 0) {
      return("@fade must be a single number of seconds, 0 or more.")
    }
    NULL
  }
)

#' A lower-third title graphic
#'
#' A name-and-caption banner that fades in over the finished video, styled with
#' the colours and fonts of a [theme_brand()]. Pass it to the `lower_third`
#' argument of [theme_brand()].
#'
#' The banner is drawn on top of the rendered frames, after colour management,
#' so its colours match the brand exactly. A still image shows it only if the
#' frame falls inside its window, so choose a frame with `frames` in
#' [render_blender()].
#'
#' @param title The main line of text.
#' @param subtitle An optional second line.
#' @param start Seconds into the video when the banner begins to fade in.
#' @param duration Seconds the banner stays up, including its fades. `NULL`
#'   keeps it on screen until the end.
#' @param position `"bottom_left"` (the default) or `"bottom_right"`.
#' @param fade Seconds for the fade in and out.
#' @return A `LowerThird` object.
#' @export
#' @examples
#' lower_third("Flyway report", "Spring migration, 2026", start = 1, duration = 4)
lower_third <- function(
  title,
  subtitle = "",
  start = 0.5,
  duration = 5,
  position = "bottom_left",
  fade = 0.4
) {
  LowerThird(
    title = title,
    subtitle = subtitle,
    start = as.double(start),
    duration = if (is.null(duration)) NULL else as.double(duration),
    position = position,
    fade = as.double(fade)
  )
}

S7::method(as_scene_list, LowerThird) <- function(x, ...) {
  list(start = x@start, duration = x@duration, fade = x@fade, position = x@position)
}

#' Brand-aware themes
#'
#' Builds a [theme_cinema()] from a
#' [brand.yml](https://posit-dev.github.io/brand-yml/) file so a story matches
#' an organisation's look. The brand's `background` colour becomes the studio
#' backdrop and its `foreground` colour the axes and text. A logo and a
#' [lower_third()] banner can be laid over the finished video.
#'
#' Lighting, grain, and colour management still come from `preset` and the
#' other [theme_cinema()] arguments, so any brand works with any look. Because
#' the view transform changes how flat colours render, see the "Colour
#' management" section of [theme_cinema()] if exact brand colours matter.
#'
#' Brand fonts are used for the lower third (they must be installed on this
#' machine; otherwise a default sans-serif is used). Logos must be raster
#' images such as PNG, since Blender cannot load SVG.
#'
#' Reading brand files needs the yaml package. Drawing a lower third needs the
#' ragg package.
#'
#' @inheritParams theme_cinema
#' @param brand Path to a `_brand.yml` file, or to a directory containing one.
#'   `NULL` (the default) searches the working directory and its parents.
#' @param logo Which logo to overlay: `"auto"` (the default) picks the brand's
#'   medium, small, or large logo, using its `dark` variant on dark
#'   backgrounds; a path to an image file; or `NULL` for none.
#' @param logo_position Corner for the logo: `"bottom_right"` (default),
#'   `"bottom_left"`, `"top_right"`, or `"top_left"`.
#' @param logo_size Logo width as a fraction of the frame width, in (0, 1].
#' @param logo_opacity Logo opacity between 0 and 1.
#' @param lower_third A [lower_third()], or `NULL` for none.
#' @return A `CinemaTheme` object, usable anywhere [theme_cinema()] is.
#' @export
#' @examplesIf requireNamespace("yaml", quietly = TRUE)
#' brand_file <- tempfile(fileext = ".yml")
#' writeLines(c(
#'   "color:",
#'   "  palette:",
#'   "    navy: '#12355B'",
#'   "  background: white",
#'   "  foreground: navy",
#'   "  primary: navy"
#' ), brand_file)
#' theme_brand(brand_file, logo = NULL)
theme_brand <- function(
  brand = NULL,
  preset = "studio",
  grain = NULL,
  lighting_mood = "neutral",
  lighting = NULL,
  view_transform = NULL,
  look = "none",
  exposure = 0,
  logo = "auto",
  logo_position = "bottom_right",
  logo_size = 0.1,
  logo_opacity = 1,
  lower_third = NULL
) {
  brand <- read_brand(brand)
  logo_position <- rlang::arg_match(logo_position, overlay_corners)
  if (!is.numeric(logo_size) || length(logo_size) != 1L || is.na(logo_size) ||
        logo_size <= 0 || logo_size > 1) {
    cli::cli_abort("{.arg logo_size} must be a single number in (0, 1].")
  }
  if (!is.numeric(logo_opacity) || length(logo_opacity) != 1L || is.na(logo_opacity) ||
        logo_opacity < 0 || logo_opacity > 1) {
    cli::cli_abort("{.arg logo_opacity} must be a single number between 0 and 1.")
  }
  if (!is.null(lower_third) && !S7::S7_inherits(lower_third, LowerThird)) {
    cli::cli_abort("{.arg lower_third} must be made with {.fn lower_third}.")
  }

  logo_path <- if (is.null(logo) || isFALSE(logo)) {
    NULL
  } else if (identical(logo, "auto")) {
    pick_brand_logo(brand, has_dark_background(brand, preset))
  } else if (is.character(logo) && length(logo) == 1L) {
    logo
  } else {
    cli::cli_abort("{.arg logo} must be {.val auto}, a path to an image, or {.code NULL}.")
  }
  if (!is.null(logo_path)) {
    check_logo_file(logo_path)
  }

  if (!is.null(logo_path) && !is.null(lower_third) &&
        identical(logo_position, lower_third@position)) {
    cli::cli_warn(c(
      "The logo and the lower third share the {.val {logo_position}} corner.",
      "i" = "Move one with {.arg logo_position} or the lower third's {.arg position}."
    ))
  }

  CinemaTheme(
    preset = preset,
    grain = if (is.null(grain)) NULL else as.double(grain),
    lighting_mood = lighting_mood,
    lighting = lighting,
    view_transform = view_transform,
    look = look,
    exposure = as.double(exposure),
    brand = brand,
    logo = if (is.null(logo_path)) {
      NULL
    } else {
      list(
        path = normalizePath(logo_path, winslash = "/"),
        position = logo_position,
        size = as.double(logo_size),
        opacity = as.double(logo_opacity)
      )
    },
    lower_third = lower_third
  )
}

check_logo_file <- function(path, call = rlang::caller_env()) {
  if (!file.exists(path)) {
    cli::cli_abort("Logo file {.path {path}} does not exist.", call = call)
  }
  if (tolower(tools::file_ext(path)) %in% c("svg", "svgz")) {
    cli::cli_abort(
      c(
        "Blender can't load SVG logos: {.path {path}}.",
        "i" = "Export the logo as a PNG and pass it with {.arg logo}."
      ),
      call = call
    )
  }
  invisible(path)
}

# Copies the logo and draws the lower third next to scene.json; returns the
# overlay entries with paths relative to it.
theme_overlays <- function(theme, dir, aspect) {
  out <- list()
  if (!is.null(theme@logo)) {
    dir.create(file.path(dir, "overlays"), recursive = TRUE, showWarnings = FALSE)
    file <- paste0("logo.", tools::file_ext(theme@logo$path))
    file.copy(theme@logo$path, file.path(dir, "overlays", file), overwrite = TRUE)
    out$logo <- c(list(image = paste0("overlays/", file)), theme@logo[c("position", "size", "opacity")])
  }
  if (!is.null(theme@lower_third)) {
    image <- render_lower_third(theme@lower_third, theme@brand, aspect, dir)
    out$lower_third <- c(list(image = image), as_scene_list(theme@lower_third))
  }
  if (length(out) == 0L) NULL else out
}

# Draws the banner on a transparent frame-shaped canvas, so Blender only has to
# stretch it over the render. Sizes are in pixels of a 1920-wide canvas.
render_lower_third <- function(x, brand, aspect, dir) {
  rlang::check_installed("ragg", "to draw the lower third.")
  width <- 1920L
  height <- as.integer(round(width / aspect))
  base <- min(width, height)
  dir.create(file.path(dir, "overlays"), recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, "overlays", "lower_third.png")

  fill <- brand$color$primary %||% "#1F2937"
  ink <- readable_on(fill)
  accent <- brand$color$secondary %||% ink
  title_font <- brand$fonts$headings %||% brand$fonts$base %||% "sans"
  body_font <- brand$fonts$base %||% "sans"

  title_size <- 0.05 * base
  body_size <- 0.034 * base
  pad <- 0.03 * base
  margin <- 0.06 * base
  stripe <- 0.007 * base

  ragg::agg_png(path, width, height, units = "px", res = 72, background = "transparent")
  on.exit(grDevices::dev.off(), add = TRUE)
  grid::grid.newpage()

  px <- function(value) grid::unit(value, "bigpts")
  title_gp <- grid::gpar(col = ink, fontsize = title_size, fontfamily = title_font, fontface = "bold")
  body_gp <- grid::gpar(col = ink, fontsize = body_size, fontfamily = body_font)
  text_width <- function(label, gp) {
    grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = gp)), "bigpts", valueOnly = TRUE)
  }

  has_body <- nzchar(x@subtitle)
  text_w <- max(text_width(x@title, title_gp), if (has_body) text_width(x@subtitle, body_gp) else 0)
  bar_w <- min(text_w + 2 * pad + stripe, width - 2 * margin)
  bar_h <- 2 * pad + title_size + if (has_body) body_size * 1.35 else 0
  left <- if (x@position == "bottom_left") margin else width - margin - bar_w
  top <- margin + bar_h

  grid::grid.rect(
    px(left), px(margin), px(bar_w), px(bar_h),
    just = c("left", "bottom"), gp = grid::gpar(fill = fill, col = NA)
  )
  grid::grid.rect(
    px(left), px(margin), px(stripe), px(bar_h),
    just = c("left", "bottom"), gp = grid::gpar(fill = accent, col = NA)
  )
  grid::grid.text(
    x@title, px(left + stripe + pad), px(top - pad),
    just = c("left", "top"), gp = title_gp
  )
  if (has_body) {
    grid::grid.text(
      x@subtitle, px(left + stripe + pad), px(top - pad - title_size * 1.35),
      just = c("left", "top"), gp = body_gp
    )
  }
  "overlays/lower_third.png"
}
