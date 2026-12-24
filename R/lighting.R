lighting_rig_names <- c("softbox", "low_key", "north_window", "key_fill", "none")

# Which rig each preset uses unless the user picks one.
preset_rigs <- c(
  studio = "softbox",
  documentary = "low_key",
  watercolor = "north_window",
  neon_editorial = "key_fill",
  glass = "key_fill"
)

# Light offsets are in plot widths from the stage centre (x right, y away from
# the camera, z up) and sizes are in plot widths, so a rig scales with the
# stage. Energy is watts for a one-unit-wide plot; Blender-side code scales it
# by the squared plot width so irradiance stays constant. `tint` lights take the `lighting_mood` colour; the
# rest keep their own.
make_light <- function(name, kind, offset, energy, size = 1, color = c(1, 1, 1),
                       tint = TRUE, cone = NULL, blend = NULL) {
  Filter(Negate(is.null), list(
    name = name,
    kind = kind,
    offset = offset,
    energy = energy,
    size = size,
    color = color,
    tint = tint,
    cone = cone,
    blend = blend
  ))
}

# `ambient = NULL` keeps the preset's own world colour and strength.
lighting_rigs <- list(
  # Large overhead softbox, gentle ambient, soft ground occlusion: flat and
  # shadow-light so the data reads first.
  softbox = list(
    lights = list(
      make_light("Key", "AREA", c(0, -0.15, 1.2), 50, size = 1.5),
      make_light("Fill", "AREA", c(0.8, -1, 0.3), 12, size = 1.5)
    ),
    ambient = list(color = c(0.9, 0.9, 0.92), strength = 0.7),
    ambient_occlusion = list(enabled = TRUE, distance = 0.15, factor = 0.8),
    shadow_softness = 1,
    text = list(emissive_floor = 0, min_contrast = 4.5)
  ),
  # Dark room, one overhead spot and a cool rim from behind to separate dark
  # marks from the background. The beat spotlight is a direction, not a rig.
  low_key = list(
    lights = list(
      make_light("Key", "SPOT", c(0, -0.2, 1.5), 80, size = 0.1, cone = 50, blend = 0.8),
      make_light("Rim", "AREA", c(0, 1.2, 0.6), 35, size = 0.8,
                 color = c(0.7, 0.82, 1), tint = FALSE)
    ),
    ambient = list(color = c(0.12, 0.1, 0.09), strength = 0.08),
    ambient_occlusion = list(enabled = TRUE, distance = 0.1, factor = 0.5),
    shadow_softness = 0.3,
    text = list(emissive_floor = 0.25, min_contrast = 4.5)
  ),
  # One very large diffuse window light and a broad bounce, with weak
  # occlusion; the wash itself belongs to the compositor.
  north_window = list(
    lights = list(
      make_light("Key", "AREA", c(-1.2, -0.4, 0.6), 45, size = 2.5, color = c(1, 0.97, 0.92)),
      make_light("Fill", "AREA", c(1, -0.8, 0.4), 18, size = 2)
    ),
    ambient = list(color = c(0.97, 0.95, 0.9), strength = 0.8),
    ambient_occlusion = list(enabled = TRUE, distance = 0.3, factor = 0.3),
    shadow_softness = 1,
    text = list(emissive_floor = 0.05, min_contrast = 4.5)
  ),
  # Classic key and fill, used by presets without a dedicated rig yet.
  key_fill = list(
    lights = list(
      make_light("Key", "AREA", c(-0.5, -0.8, 0.6), 45),
      make_light("Fill", "AREA", c(0.7, -0.7, 0.1), 15)
    ),
    ambient = NULL,
    ambient_occlusion = list(enabled = FALSE, distance = 0.1, factor = 0),
    shadow_softness = 0.5,
    text = list(emissive_floor = 0.1, min_contrast = 4.5)
  ),
  none = list(
    lights = list(),
    ambient = NULL,
    ambient_occlusion = list(enabled = FALSE, distance = 0.1, factor = 0),
    shadow_softness = 0.5,
    text = list(emissive_floor = 0.1, min_contrast = 4.5)
  )
)

# Mood tint colour, key energy scale, and fill/ambient energy scale.
mood_adjustments <- list(
  neutral = list(color = c(1, 1, 1), key = 1, fill = 1),
  warm = list(color = c(1, 0.85, 0.7), key = 1, fill = 1),
  cool = list(color = c(0.75, 0.85, 1), key = 1, fill = 1),
  dramatic = list(color = c(1, 0.95, 0.9), key = 1.8, fill = 0.2)
)

# Resolves a rig and mood into the plain parameters Blender applies as-is.
resolve_lighting <- function(preset, rig = NULL, mood = "neutral") {
  rig <- rig %||% preset_rigs[[preset]]
  spec <- lighting_rigs[[rig]]
  adjust <- mood_adjustments[[mood]]

  lights <- lapply(spec$lights, function(light) {
    key <- identical(light$name, "Key")
    if (isTRUE(light$tint)) {
      light$color <- light$color * adjust$color
    }
    light$energy <- light$energy * if (key) adjust$key else adjust$fill
    light$tint <- NULL
    light
  })

  ambient <- spec$ambient
  if (!is.null(ambient)) {
    ambient$strength <- ambient$strength * adjust$fill^0.5
  }

  list(
    rig = rig,
    lights = unname(lights),
    ambient = ambient,
    ambient_occlusion = spec$ambient_occlusion,
    shadow_softness = spec$shadow_softness,
    text = spec$text
  )
}
