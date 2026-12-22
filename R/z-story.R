Story <- S7::new_class(
  "Story",
  properties = list(
    stage = Stage,
    storyboard = StoryBoard,
    direction = S7::new_property(Direction, default = quote(direct_editorial())),
    theme = S7::new_property(CinemaTheme, default = quote(theme_cinema()))
  )
)

#' Start a story
#'
#' `gg_story()` is the entry point of the grammar. Build a story by adding a
#' direction (how it is filmed), a theme (how it looks), and beats (what
#' happens, in order) with `+`:
#'
#' ```
#' gg_story(p) +
#'   direct_forensic() +
#'   theme_watercolor() +
#'   beat_show("Setup") +
#'   beat_show("Payoff")
#' ```
#'
#' Direction and theme are independent, so any combination works. Without
#' them a story uses [direct_editorial()] and [theme_cinema()]; without beats
#' it plays a single default beat. Render it with [render_blender()].
#'
#' @param x A ggplot, [plot_entity()], or [blender_stage()].
#' @param ... Components to add straight away: a [direct_editorial()]-style
#'   direction, a [theme_cinema()]-style theme, or beats such as [beat_show()].
#' @return A `Story` object.
#' @export
#' @examples
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' gg_story(p) + direct_social() + theme_neon() + beat_show("Heavier cars use more fuel")
gg_story <- function(x, ...) {
  stage <- if (S7::S7_inherits(x, Stage)) x else blender_stage(x)
  story <- Story(
    stage = stage,
    storyboard = story_board(),
    direction = direct_editorial(),
    theme = theme_cinema()
  )
  for (component in list(...)) {
    story <- add_to_story(story, component)
  }
  story
}

add_to_story <- function(story, component) {
  if (S7::S7_inherits(component, Direction)) {
    story@direction <- component
  } else if (S7::S7_inherits(component, CinemaTheme)) {
    story@theme <- component
  } else if (S7::S7_inherits(component, Beat)) {
    story@storyboard <- append_beat(story@storyboard, component)
  } else {
    cli::cli_abort(c(
      "Can't add {.obj_type_friendly {component}} to a story.",
      "i" = "Add a direction ({.fn direct_editorial}), a theme ({.fn theme_cinema}), or a beat ({.fn beat_show})."
    ))
  }
  story
}

S7::method(`+`, list(Story, S7::class_any)) <- function(e1, e2) {
  add_to_story(e1, e2)
}

S7::method(as_scene_list, Story) <- function(x, ...) {
  list(
    direction = as_scene_list(x@direction),
    theme = as_scene_list(x@theme),
    stage = as_scene_list(x@stage, ...),
    storyboard = as_scene_list(x@storyboard, direction = x@direction, stage = x@stage)
  )
}
