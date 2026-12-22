camera_angles <- c("front", "isometric", "high")

Direction <- S7::new_class(
  "Direction",
  properties = list(
    preset = S7::new_property(S7::class_character, default = "editorial"),
    pacing = S7::new_property(S7::class_double, default = 1),
    camera_shake = S7::new_property(S7::class_double, default = 0),
    camera_angle = S7::new_property(S7::class_character, default = "isometric"),
    focal_length = S7::new_property(S7::class_double, default = 35),
    aperture = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    spotlight = S7::new_property(S7::class_double, default = 0),
    vo_pause = S7::new_property(S7::class_double, default = 0),
    callout_scale = S7::new_property(S7::class_double, default = 1),
    aspect = S7::new_property(S7::class_double, default = 16 / 9)
  ),
  validator = function(self) {
    single <- function(x) length(x) == 1L && !is.na(x)
    if (!single(self@preset) || !nzchar(self@preset)) {
      return("@preset must be a single non-empty string.")
    }
    if (!single(self@pacing) || self@pacing <= 0) {
      return("@pacing must be a single positive number (1 = normal speed).")
    }
    if (!single(self@camera_shake) || self@camera_shake < 0 || self@camera_shake > 1) {
      return("@camera_shake must be a single number between 0 and 1.")
    }
    if (!single(self@camera_angle) || !self@camera_angle %in% camera_angles) {
      return(paste0(
        "@camera_angle must be one of: ",
        paste(camera_angles, collapse = ", "),
        "."
      ))
    }
    if (!single(self@focal_length) || self@focal_length <= 0) {
      return("@focal_length must be a single positive number of millimetres.")
    }
    if (!is.null(self@aperture) && (!single(self@aperture) || self@aperture <= 0)) {
      return("@aperture must be NULL or a single positive f-stop.")
    }
    if (!single(self@spotlight) || self@spotlight < 0 || self@spotlight > 1) {
      return("@spotlight must be a single number between 0 and 1.")
    }
    if (!single(self@vo_pause) || self@vo_pause < 0) {
      return("@vo_pause must be a single non-negative number of seconds.")
    }
    if (!single(self@callout_scale) || self@callout_scale <= 0) {
      return("@callout_scale must be a single positive number.")
    }
    if (!single(self@aspect) || self@aspect <= 0) {
      return("@aspect must be a single positive number (width / height).")
    }
    NULL
  }
)

new_direction <- function(
  preset,
  pacing,
  camera_shake,
  camera_angle,
  focal_length,
  aperture,
  spotlight,
  vo_pause,
  callout_scale,
  aspect
) {
  Direction(
    preset = preset,
    pacing = as.double(pacing),
    camera_shake = as.double(camera_shake),
    camera_angle = camera_angle,
    focal_length = as.double(focal_length),
    aperture = if (is.null(aperture)) NULL else as.double(aperture),
    spotlight = as.double(spotlight),
    vo_pause = as.double(vo_pause),
    callout_scale = as.double(callout_scale),
    aspect = as.double(aspect)
  )
}

#' Direction presets
#'
#' A direction decides how a story is *filmed*: pacing, camera movement, lens,
#' framing, and format. It is independent of how the story *looks*, which is
#' the job of a theme such as [theme_cinema()]. Any direction can be combined
#' with any theme.
#'
#' - `direct_editorial()`: calm, data-first pacing with smooth glides, no
#'   camera shake, and isometric angles.
#' - `direct_forensic()`: documentary style with generous pauses for voiceover,
#'   tight 85 mm telephoto framing, high-contrast spotlighting on focused rows,
#'   and shallow depth of field.
#' - `direct_social()`: fast, punchy, vertical format with larger callout
#'   values.
#'
#' Every argument overrides the preset, so `direct_social(aspect = 1)` makes a
#' square cut.
#'
#' @param pacing Speed multiplier for beat durations; `2` plays beats twice as
#'   fast and `0.5` half as fast.
#' @param camera_shake Handheld shake amount between 0 (none) and 1.
#' @param camera_angle One of `"front"`, `"isometric"`, or `"high"` (a slight look down).
#' @param focal_length Lens focal length in millimetres.
#' @param aperture Lens f-stop for depth of field (smaller is shallower), or
#'   `NULL` to keep everything in focus.
#' @param spotlight Contrast of the spotlight on rows picked by
#'   [focus_subset()], between 0 (no spotlight) and 1. Other rows are dimmed
#'   and a spot light is aimed at the focus. Has no effect on plots without
#'   [focus_subset()].
#' @param vo_pause Seconds of silence added after each beat that has a
#'   voiceover note.
#' @param callout_scale Size multiplier for the labels and leader lines of
#'   [callout_point()].
#' @param aspect Frame aspect ratio as width / height.
#' @return A `Direction` object. Add it to a [gg_story()] with `+`, or pass it
#'   to [render_blender()].
#' @export
#' @name direct
#' @examples
#' direct_editorial()
#' direct_forensic(aperture = 4)
#' direct_social(aspect = 1)
direct_editorial <- function(
  pacing = 0.8,
  camera_shake = 0,
  camera_angle = "isometric",
  focal_length = 35,
  aperture = NULL,
  spotlight = 0,
  vo_pause = 0.5,
  callout_scale = 1,
  aspect = 16 / 9
) {
  new_direction(
    "editorial", pacing, camera_shake, camera_angle, focal_length,
    aperture, spotlight, vo_pause, callout_scale, aspect
  )
}

#' @rdname direct
#' @export
direct_forensic <- function(
  pacing = 0.7,
  camera_shake = 0,
  camera_angle = "front",
  focal_length = 85,
  aperture = 2,
  spotlight = 0.8,
  vo_pause = 1.5,
  callout_scale = 1,
  aspect = 2.39
) {
  new_direction(
    "forensic", pacing, camera_shake, camera_angle, focal_length,
    aperture, spotlight, vo_pause, callout_scale, aspect
  )
}

#' @rdname direct
#' @export
direct_social <- function(
  pacing = 1.6,
  camera_shake = 0.15,
  camera_angle = "front",
  focal_length = 50,
  aperture = NULL,
  spotlight = 0.4,
  vo_pause = 0,
  callout_scale = 1.8,
  aspect = 9 / 16
) {
  new_direction(
    "social", pacing, camera_shake, camera_angle, focal_length,
    aperture, spotlight, vo_pause, callout_scale, aspect
  )
}

S7::method(as_scene_list, Direction) <- function(x, ...) {
  list(
    preset = x@preset,
    pacing = x@pacing,
    camera_shake = x@camera_shake,
    camera_angle = x@camera_angle,
    focal_length = x@focal_length,
    depth_of_field = !is.null(x@aperture),
    aperture = x@aperture %||% 2.8,
    spotlight = x@spotlight,
    vo_pause = x@vo_pause,
    callout_scale = x@callout_scale,
    aspect = x@aspect
  )
}
