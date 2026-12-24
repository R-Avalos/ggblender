cinema_presets <- c("studio", "documentary", "watercolor", "neon_editorial", "glass")
lighting_moods <- c("neutral", "warm", "cool", "dramatic")

# Look defaults per preset; `grain` can be overridden by the user.
preset_looks <- list(
  studio = list(grain = 0, bloom = 0, vignette = 0.15, view_transform = "agx"),
  documentary = list(grain = 0.25, bloom = 0.1, vignette = 0.35, view_transform = "agx"),
  watercolor = list(grain = 0.4, bloom = 0.05, vignette = 0.1, view_transform = "standard"),
  neon_editorial = list(grain = 0.1, bloom = 0.8, vignette = 0.5, view_transform = "agx"),
  glass = list(grain = 0, bloom = 0.3, vignette = 0.1, view_transform = "agx")
)

# Friendly names for Blender's view transforms and AgX looks.
view_transforms <- c(
  agx = "AgX",
  neutral = "Khronos PBR Neutral",
  aces = "ACES 2.0",
  standard = "Standard"
)
agx_looks <- c(
  none = "None",
  punchy = "AgX - Punchy",
  very_high_contrast = "AgX - Very High Contrast",
  high_contrast = "AgX - High Contrast",
  medium_high_contrast = "AgX - Medium High Contrast",
  base_contrast = "AgX - Base Contrast",
  medium_low_contrast = "AgX - Medium Low Contrast",
  low_contrast = "AgX - Low Contrast",
  very_low_contrast = "AgX - Very Low Contrast"
)

CinemaTheme <- S7::new_class(
  "CinemaTheme",
  properties = list(
    preset = S7::class_character,
    grain = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    lighting_mood = S7::new_property(S7::class_character, default = "neutral"),
    # NULL takes the preset's own lighting rig.
    lighting = S7::new_property(S7::new_union(S7::class_character, NULL), default = NULL),
    # NULL takes the preset's own view transform.
    view_transform = S7::new_property(S7::new_union(S7::class_character, NULL), default = NULL),
    look = S7::new_property(S7::class_character, default = "none"),
    exposure = S7::new_property(S7::class_double, default = 0),
    # Resolved brand.yml values, plus overlays drawn over the finished frames.
    brand = S7::new_property(S7::new_union(NULL, S7::class_list), default = NULL),
    logo = S7::new_property(S7::new_union(NULL, S7::class_list), default = NULL),
    lower_third = S7::new_property(S7::new_union(NULL, LowerThird), default = NULL)
  ),
  validator = function(self) {
    if (!is.null(self@view_transform) &&
          (length(self@view_transform) != 1L || !self@view_transform %in% names(view_transforms))) {
      return(paste0(
        "@view_transform must be one of: ",
        paste(names(view_transforms), collapse = ", "),
        "."
      ))
    }
    if (length(self@look) != 1L || !self@look %in% names(agx_looks)) {
      return(paste0("@look must be one of: ", paste(names(agx_looks), collapse = ", "), "."))
    }
    if (self@look != "none" &&
          !identical(self@view_transform %||% preset_looks[[self@preset]]$view_transform, "agx")) {
      return("@look only applies to the \"agx\" view transform.")
    }
    if (length(self@exposure) != 1L || is.na(self@exposure) || abs(self@exposure) > 10) {
      return("@exposure must be a single number between -10 and 10 (stops).")
    }
    if (length(self@preset) != 1L || !self@preset %in% cinema_presets) {
      return(paste0(
        "@preset must be one of: ",
        paste(cinema_presets, collapse = ", "),
        "."
      ))
    }
    if (!is.null(self@grain) && (length(self@grain) != 1L || is.na(self@grain) ||
          self@grain < 0 || self@grain > 1)) {
      return("@grain must be a single number between 0 and 1.")
    }
    if (length(self@lighting_mood) != 1L ||
          !self@lighting_mood %in% lighting_moods) {
      return(paste0(
        "@lighting_mood must be one of: ",
        paste(lighting_moods, collapse = ", "),
        "."
      ))
    }
    if (!is.null(self@lighting) &&
          (length(self@lighting) != 1L || !self@lighting %in% lighting_rig_names)) {
      return(paste0(
        "@lighting must be one of: ",
        paste(lighting_rig_names, collapse = ", "),
        "."
      ))
    }
    NULL
  }
)

#' Visual themes
#'
#' A theme decides how a story *looks*: palette, materials, lighting, grain,
#' and compositing. It is independent of how the story is *filmed*, which is
#' the job of a direction such as [direct_editorial()]. Any theme can be
#' combined with any direction. Overrides adjust the preset without exposing
#' raw shader parameters.
#'
#' `theme_cinema()` selects a preset by name; the other constructors are
#' shortcuts for one preset each.
#'
#' @param preset One of `"studio"`, `"documentary"`, `"watercolor"`,
#'   `"neon_editorial"`, or `"glass"`.
#' @param grain Film grain amount between 0 and 1. `NULL` (the default) uses
#'   the preset's own grain.
#' @param lighting_mood One of `"neutral"`, `"warm"`, `"cool"`, or
#'   `"dramatic"`.
#' @param lighting The lighting rig. `NULL` (the default) uses the preset's own:
#'   `"softbox"` for `"studio"` (a large overhead softbox with soft ground
#'   occlusion, for clean readability), `"low_key"` for `"documentary"` (a dim
#'   room, an overhead spot, and a cool rim light from behind), and
#'   `"north_window"` for `"watercolor"` (one huge diffuse window light).
#'   `"key_fill"` is a plain two-light setup, and `"none"` adds no lights.
#'   `lighting_mood` tints and balances whichever rig is used. Labels and axes
#'   are kept legible under every rig.
#' @param view_transform How scene light becomes screen colour. `NULL` (the
#'   default) uses the preset's choice, which is `"agx"` for every preset but
#'   `"watercolor"` (`"standard"`). `"agx"` rolls bright highlights off
#'   smoothly instead of clipping them, so strong lights and glowing points
#'   stay filmic rather than blowing out to flat white. `"neutral"` (Khronos
#'   PBR Neutral) leaves mid-tones alone, which keeps flat brand colours
#'   closest to their source values. `"aces"` is a more contrasty film look,
#'   and `"standard"` applies no tone mapping.
#' @param look A contrast look for the `"agx"` view transform: `"none"`
#'   (default), `"punchy"`, or a contrast level from `"very_low_contrast"` to
#'   `"very_high_contrast"`.
#' @param exposure Exposure compensation in stops, applied after rendering.
#'   Useful for nudging overall brightness without touching the lighting.
#' @return A `CinemaTheme` object. Add it to a [gg_story()] with `+`, or pass
#'   it to [render_blender()].
#' @section Colour management:
#' Colours from ggplot2 are treated as sRGB and converted to Blender's linear
#' working space before shading, and the render is encoded for an sRGB display.
#' Between the two sits the view transform. AgX is a good default for cinematic
#' work because it compresses highlights gracefully, but it also slightly
#' desaturates and lowers the brightness of pure colours: a plain white
#' (`#FFFFFF`) background will not render as exactly `#FFFFFF`. When matching a
#' brand colour exactly matters more than highlight roll-off, use
#' `view_transform = "neutral"`. Logos and lower thirds from [theme_brand()]
#' are added after the view transform, so they are never altered by it.
#' @export
#' @name theme_cinema
#' @examples
#' theme_cinema("documentary", grain = 0.2)
#' theme_watercolor()
#' theme_cinema("studio", view_transform = "agx", look = "punchy", exposure = -0.3)
theme_cinema <- function(
  preset = "studio",
  grain = NULL,
  lighting_mood = "neutral",
  lighting = NULL,
  view_transform = NULL,
  look = "none",
  exposure = 0
) {
  CinemaTheme(
    preset = preset,
    grain = if (is.null(grain)) NULL else as.double(grain),
    lighting_mood = lighting_mood,
    lighting = lighting,
    view_transform = view_transform,
    look = look,
    exposure = as.double(exposure)
  )
}

#' @rdname theme_cinema
#' @param ... Further arguments passed to `theme_cinema()`: `lighting`,
#'   `view_transform`, `look`, and `exposure`.
#' @export
theme_studio <- function(grain = NULL, lighting_mood = "neutral", ...) {
  theme_cinema("studio", grain = grain, lighting_mood = lighting_mood, ...)
}

#' @rdname theme_cinema
#' @export
theme_documentary <- function(grain = NULL, lighting_mood = "neutral", ...) {
  theme_cinema("documentary", grain = grain, lighting_mood = lighting_mood, ...)
}

#' @rdname theme_cinema
#' @export
theme_watercolor <- function(grain = NULL, lighting_mood = "neutral", ...) {
  theme_cinema("watercolor", grain = grain, lighting_mood = lighting_mood, ...)
}

#' @rdname theme_cinema
#' @export
theme_neon <- function(grain = NULL, lighting_mood = "neutral", ...) {
  theme_cinema("neon_editorial", grain = grain, lighting_mood = lighting_mood, ...)
}

#' @rdname theme_cinema
#' @export
theme_glass <- function(grain = NULL, lighting_mood = "neutral", ...) {
  theme_cinema("glass", grain = grain, lighting_mood = lighting_mood, ...)
}

# `dir` and `aspect` are needed only to write overlay images next to
# scene.json; without them overlays are omitted.
S7::method(as_scene_list, CinemaTheme) <- function(x, dir = NULL, aspect = 16 / 9, ...) {
  look <- preset_looks[[x@preset]]
  brand <- x@brand
  Filter(Negate(is.null), list(
    preset = x@preset,
    grain = x@grain %||% look$grain,
    bloom = look$bloom,
    vignette = look$vignette,
    lighting_mood = x@lighting_mood,
    lighting = resolve_lighting(x@preset, x@lighting, x@lighting_mood),
    view_transform = unname(view_transforms[x@view_transform %||% look$view_transform]),
    look = unname(agx_looks[x@look]),
    display_device = "sRGB",
    exposure = x@exposure,
    world_color = brand$color$background,
    axis_color = brand$color$foreground,
    overlays = if (is.null(dir)) NULL else theme_overlays(x, dir, aspect)
  ))
}
