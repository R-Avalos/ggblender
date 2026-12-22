transitions <- c("cut", "morph")

Beat <- S7::new_class(
  "Beat",
  properties = list(
    note = S7::new_property(S7::class_character, default = ""),
    duration = S7::new_property(S7::class_double, default = 4),
    camera = S7::new_property(CameraMove, default = quote(camera_push_in())),
    transition = S7::new_property(S7::class_character, default = "cut"),
    transition_duration = S7::new_property(S7::class_double, default = 1),
    narration = S7::new_property(S7::new_union(Narration, NULL), default = NULL),
    # NULL continues from the previous beat once the beat joins a story board.
    state = S7::new_property(S7::new_union(S7::class_integer, NULL), default = NULL)
  ),
  validator = function(self) {
    if (length(self@note) != 1L || is.na(self@note)) {
      return("@note must be a single string.")
    }
    if (length(self@duration) != 1L || is.na(self@duration) ||
          self@duration <= 0) {
      return("@duration must be a single positive number of seconds.")
    }
    if (length(self@transition) != 1L || !self@transition %in% transitions) {
      return(paste0("@transition must be one of: ", paste(transitions, collapse = ", "), "."))
    }
    if (length(self@transition_duration) != 1L || is.na(self@transition_duration) ||
          self@transition_duration <= 0) {
      return("@transition_duration must be a single positive number of seconds.")
    }
    if (self@transition == "morph" && self@transition_duration > self@duration) {
      return("@transition_duration must not exceed the beat @duration for a morph.")
    }
    if (!is.null(self@state) &&
          (length(self@state) != 1L || is.na(self@state) || self@state < 1L)) {
      return("@state must be a single positive integer.")
    }
    NULL
  }
)

StoryBoard <- S7::new_class(
  "StoryBoard",
  properties = list(
    fps = S7::new_property(S7::class_double, default = 24),
    # NULL takes the aspect ratio from the direction.
    aspect = S7::new_property(S7::new_union(S7::class_double, NULL), default = NULL),
    beats = S7::class_list
  ),
  validator = function(self) {
    if (length(self@fps) != 1L || is.na(self@fps) || self@fps <= 0) {
      return("@fps must be a single positive number.")
    }
    if (!is.null(self@aspect) &&
          (length(self@aspect) != 1L || is.na(self@aspect) || self@aspect <= 0)) {
      return("@aspect must be a single positive number (width / height).")
    }
    ok <- vapply(self@beats, S7::S7_inherits, logical(1), class = Beat)
    if (!all(ok)) {
      return("@beats must contain only Beat objects.")
    }
    NULL
  }
)

#' Create a story board
#'
#' A story board sequences narrative beats over time. Most users don't need
#' it: add [beat_show()] and [beat_morph()] to a [gg_story()] instead.
#'
#' @param fps Frames per second.
#' @param aspect Aspect ratio as width / height. `NULL` (the default) uses the
#'   aspect ratio of the direction (see [direct_editorial()]).
#' @return A `StoryBoard` object with no beats.
#' @export
#' @examples
#' story_board(fps = 30) |> add_beat("Opening shot", duration = 3)
story_board <- function(fps = 24, aspect = NULL) {
  StoryBoard(
    fps = as.double(fps),
    aspect = if (is.null(aspect)) NULL else as.double(aspect),
    beats = list()
  )
}

#' Add a beat to a story board
#'
#' A lower-level alternative to adding [beat_show()] or [beat_morph()] to a
#' [gg_story()] with `+`.
#'
#' @param storyboard A [story_board()].
#' @param note Note text for the beat, shown as a timeline marker. Defaults to
#'   the narration script.
#' @param duration Beat length in seconds. Narration audio overrides it, and a
#'   narration script without audio overrides it with an estimate (see
#'   [narration()]).
#' @param narration Voiceover for the beat: a script string or a
#'   [narration()] with a recording. Its length sets the beat length.
#' @param camera A camera move such as [camera_push_in()], [camera_orbit()], or
#'   [camera_follow_path()], or the shorthand `"static"`, `"push_in"`, or
#'   `"orbit"`.
#' @param transition How the beat leads into the next one: [transition_cut()]
#'   (the default), [transition_morph()], or the strings `"cut"` / `"morph"`.
#' @param state Which plot state (see [add_state()]) the beat shows, counted
#'   from 1. By default a beat continues the previous beat's state, advancing
#'   by one when the previous beat ended in a [transition_morph()].
#' @return The updated `StoryBoard`.
#' @export
#' @examples
#' story_board() |>
#'   add_beat("Before", transition = transition_morph(1)) |>
#'   add_beat("After")
add_beat <- function(
  storyboard,
  note = "",
  duration = 4,
  camera = "push_in",
  transition = transition_cut(),
  state = NULL,
  narration = NULL
) {
  if (!S7::S7_inherits(storyboard, StoryBoard)) {
    cli::cli_abort("{.arg storyboard} must be a {.cls StoryBoard}.")
  }
  if (is.character(transition)) {
    transition <- list(type = transition, duration = 1)
  }
  narration <- as_narration(narration)
  beat <- Beat(
    note = beat_note(note, narration),
    duration = as.double(duration),
    camera = as_camera_move(camera),
    transition = transition$type,
    transition_duration = as.double(transition$duration),
    narration = narration,
    state = if (is.null(state)) NULL else as.integer(state)
  )
  append_beat(storyboard, beat)
}

beat_note <- function(note, narration) {
  if (!nzchar(note) && !is.null(narration)) narration@text else note
}

# Resolves a beat's state (continuing from the previous beat) and appends it.
append_beat <- function(storyboard, beat) {
  if (is.null(beat@state)) {
    state <- 1L
    if (length(storyboard@beats) > 0L) {
      prev <- storyboard@beats[[length(storyboard@beats)]]
      state <- prev@state + as.integer(prev@transition == "morph")
    }
    beat@state <- as.integer(state)
  }
  StoryBoard(
    fps = storyboard@fps,
    aspect = storyboard@aspect,
    beats = c(storyboard@beats, list(beat))
  )
}

#' Narrative beats
#'
#' A beat is one step of a story. Add beats to a [gg_story()] with `+`; they
#' play in the order added.
#'
#' `beat_show()` shows the plot and then cuts to the next beat. `beat_morph()`
#' shows the plot and then morphs every matched observation into the next
#' state (see [add_state()]) over its final `morph` seconds.
#'
#' @inheritParams add_beat
#' @param morph Morph length in seconds for `beat_morph()`; must not exceed the
#'   beat `duration`.
#' @return A `Beat` object.
#' @export
#' @name beat
#' @examples
#' beat_show("Opening shot", duration = 3)
#' beat_morph("Before", morph = 1.5)
beat_show <- function(
  note = "",
  duration = 4,
  camera = "push_in",
  state = NULL,
  narration = NULL
) {
  narration <- as_narration(narration)
  Beat(
    note = beat_note(note, narration),
    narration = narration,
    duration = as.double(duration),
    camera = as_camera_move(camera),
    transition = "cut",
    state = if (is.null(state)) NULL else as.integer(state)
  )
}

#' @rdname beat
#' @export
beat_morph <- function(
  note = "",
  duration = 4,
  camera = "push_in",
  morph = 1,
  state = NULL,
  narration = NULL
) {
  if (!is.numeric(morph) || length(morph) != 1L || is.na(morph) || morph <= 0) {
    cli::cli_abort("{.arg morph} must be a single positive number of seconds.")
  }
  narration <- as_narration(narration)
  Beat(
    note = beat_note(note, narration),
    narration = narration,
    duration = as.double(duration),
    camera = as_camera_move(camera),
    transition = "morph",
    transition_duration = as.double(morph),
    state = if (is.null(state)) NULL else as.integer(state)
  )
}

#' Beat transitions
#'
#' Pass to the `transition` argument of [add_beat()] to choose how a beat
#' leads into the next one.
#'
#' `transition_cut()` switches instantly. `transition_morph()` interpolates
#' every matched observation (position and colour) from this beat's plot state
#' to the next beat's state over the final `duration` seconds of the beat.
#'
#' @param duration Morph length in seconds; must not exceed the beat duration.
#' @return A transition specification for [add_beat()].
#' @export
#' @name transition
#' @examples
#' transition_cut()
#' transition_morph(duration = 1.5)
transition_cut <- function() {
  structure(list(type = "cut", duration = 1), class = "ggblender_transition")
}

#' @rdname transition
#' @export
transition_morph <- function(duration = 1) {
  if (!is.numeric(duration) || length(duration) != 1L || is.na(duration) || duration <= 0) {
    cli::cli_abort("{.arg duration} must be a single positive number of seconds.")
  }
  structure(
    list(type = "morph", duration = as.double(duration)),
    class = "ggblender_transition"
  )
}

# Narration owns the length of a narrated beat; otherwise the direction's
# pacing scales the beat's own duration.
resolve_beat_duration <- function(beat, direction = NULL) {
  vo_pause <- if (is.null(direction)) 0 else direction@vo_pause
  if (narration_times_beat(beat@narration)) {
    return(narration_duration(beat@narration) + vo_pause)
  }
  if (is.null(direction)) {
    return(beat@duration)
  }
  beat@duration / direction@pacing + if (nzchar(beat@note)) vo_pause else 0
}

S7::method(as_scene_list, Beat) <- function(x, direction = NULL, stage = NULL, ...) {
  duration <- resolve_beat_duration(x, direction)
  transition_duration <- min(x@transition_duration, duration)
  list(
    note = x@note,
    duration = duration,
    camera = x@camera@kind,
    camera_options = as_scene_list(x@camera, stage = stage),
    transition = x@transition,
    transition_duration = transition_duration,
    narration = if (is.null(x@narration)) NULL else as_scene_list(x@narration),
    state = x@state
  )
}

S7::method(as_scene_list, StoryBoard) <- function(x, direction = NULL, stage = NULL, ...) {
  list(
    fps = x@fps,
    aspect = x@aspect %||% (if (is.null(direction)) 16 / 9 else direction@aspect),
    beats = unname(lapply(x@beats, as_scene_list, direction = direction, stage = stage))
  )
}
