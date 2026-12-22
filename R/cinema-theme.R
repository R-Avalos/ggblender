cinema_presets <- c("studio", "documentary", "watercolor", "neon_editorial", "glass")
lighting_moods <- c("neutral", "warm", "cool", "dramatic")

# Look defaults per preset; `grain` can be overridden by the user.
preset_looks <- list(
  studio = list(grain = 0, bloom = 0, vignette = 0.15),
  documentary = list(grain = 0.25, bloom = 0.1, vignette = 0.35),
  watercolor = list(grain = 0.4, bloom = 0.05, vignette = 0.1),
  neon_editorial = list(grain = 0.1, bloom = 0.8, vignette = 0.5),
  glass = list(grain = 0, bloom = 0.3, vignette = 0.1)
)

CinemaTheme <- S7::new_class(
  "CinemaTheme",
  properties = list(
    preset = S7::class_character,
    grain = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    lighting_mood = S7::new_property(S7::class_character, default = "neutral")
  ),
  validator = function(self) {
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
#' @return A `CinemaTheme` object. Add it to a [gg_story()] with `+`, or pass
#'   it to [render_blender()].
#' @export
#' @name theme_cinema
#' @examples
#' theme_cinema("documentary", grain = 0.2)
#' theme_watercolor()
theme_cinema <- function(
  preset = "studio",
  grain = NULL,
  lighting_mood = "neutral"
) {
  CinemaTheme(
    preset = preset,
    grain = if (is.null(grain)) NULL else as.double(grain),
    lighting_mood = lighting_mood
  )
}

#' @rdname theme_cinema
#' @export
theme_studio <- function(grain = NULL, lighting_mood = "neutral") {
  theme_cinema("studio", grain = grain, lighting_mood = lighting_mood)
}

#' @rdname theme_cinema
#' @export
theme_documentary <- function(grain = NULL, lighting_mood = "neutral") {
  theme_cinema("documentary", grain = grain, lighting_mood = lighting_mood)
}

#' @rdname theme_cinema
#' @export
theme_watercolor <- function(grain = NULL, lighting_mood = "neutral") {
  theme_cinema("watercolor", grain = grain, lighting_mood = lighting_mood)
}

#' @rdname theme_cinema
#' @export
theme_neon <- function(grain = NULL, lighting_mood = "neutral") {
  theme_cinema("neon_editorial", grain = grain, lighting_mood = lighting_mood)
}

#' @rdname theme_cinema
#' @export
theme_glass <- function(grain = NULL, lighting_mood = "neutral") {
  theme_cinema("glass", grain = grain, lighting_mood = lighting_mood)
}

S7::method(as_scene_list, CinemaTheme) <- function(x, ...) {
  look <- preset_looks[[x@preset]]
  list(
    preset = x@preset,
    grain = x@grain %||% look$grain,
    bloom = look$bloom,
    vignette = look$vignette,
    lighting_mood = x@lighting_mood
  )
}
