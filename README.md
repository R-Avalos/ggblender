
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggblender

<!-- badges: start -->

[![R-CMD-check](https://github.com/R-Avalos/ggblender/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/R-Avalos/ggblender/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

ggblender turns a ggplot2 plot into a cinematic 3D story rendered by
[Blender](https://www.blender.org/) (5.0 or later), without opening
Blender or writing any Python. An explanatory addition so audiences get
to feel and engage with data in a more immersive way, while you stay in
R and the grammar of graphics.

## Installation

You can install the development version of ggblender from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("R-Avalos/ggblender")
```

You also need Blender installed. ggblender finds it automatically, or
you can point to it with `options(ggblender.blender_path = "<path>")` or
the `GGBLENDER_BLENDER_PATH` environment variable.

## A story in four parts

A story is built with `+` from a plot and three kinds of parts:

| Part | Question it answers | Functions |
|----|----|----|
| `gg_story()` | What is the story about? | a ggplot, `plot_entity()` or `blender_stage()` |
| `direct_*()` | How is it **filmed**? | `direct_editorial()`, `direct_forensic()`, `direct_social()` |
| `theme_*()` | How does it **look**? | `theme_studio()`, `theme_documentary()`, `theme_watercolor()`, `theme_neon()`, `theme_glass()` |
| `beat_*()` | What happens, in order? | `beat_show()`, `beat_morph()` |

Directions never touch colour or materials, and themes never touch
camera or timing, so any direction combines with any theme.

``` r
library(ggblender)
library(ggplot2)

p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point(size = 3) +
  focus_subset(cyl == 8) +
  callout_point(mpg == max(mpg), label = "Most efficient")

story <- gg_story(p) +
  direct_forensic() +
  theme_neon(lighting_mood = "cool") +
  beat_show("Heavier cars use more fuel", duration = 4) +
  beat_show("Eight cylinders stand out", duration = 5)

scene <- compile_scene(story)
vapply(scene$storyboard$beats, \(b) b$note, character(1))
#> [1] "Heavier cars use more fuel" "Eight cylinders stand out"
```

Render a still or an animation with `render_blender()`:

``` r
render_blender(story, output = "cars.png", preview = TRUE)
render_blender(story, output = "cars", format = "mp4")
```

### Fast previews

Keep the edit-and-look loop cheap. `preview_timeline()` tabulates beats
without starting Blender, and `preview_blender()` renders low-cost EEVEE
output and shows it in the Viewer pane: a captioned contact sheet with
one frame per beat by default, or a looping clip with `mode = "video"`.

``` r
preview_timeline(story)
preview_blender(story)
preview_blender(story, mode = "video", frames = c(1, 48))
```

### One-liners

A bare ggplot works too. It gets a default stage, one beat,
`direct_editorial()` and `theme_cinema()`:

``` r
render_blender(p, preview = TRUE)
```

### Mix and match

Override any argument of a preset, or swap the direction and theme
freely:

``` r
gg_story(p) + direct_social(aspect = 1) + theme_watercolor(grain = 0.3)
gg_story(p) + direct_editorial(aperture = 4) + theme_glass()
```

### Morphing between states

Give a plot entity several states with `add_state()`, and let
`beat_morph()` interpolate each observation into the next state.
Observations are matched by `aes(element_id = ...)`, or by row when
every state has the same row count.

``` r
later <- ggplot(mtcars, aes(hp, mpg)) + geom_point()
base <- ggplot(mtcars, aes(wt, mpg)) + geom_point()

plot_entity(base, id = "cars") |>
  add_state(later) |>
  gg_story() +
  beat_morph("Weight...", morph = 1.5) +
  beat_show("...and horsepower")
```

### Voiceover

Narration drives timing: a beat lasts as long as its (trimmed) audio, so
you never hand-adjust beat lengths. Open the editor to write scripts,
generate a placeholder voice, record your own, import an existing
recording (WAV, MP3, …), then trim and scrub it. Everything is saved to
`narration/`.

``` r
story <- gg_story(p) +
  beat_show("Heavier cars use more fuel.") +
  beat_show("Eight cylinders stand out.")

story <- narrate(story)           # interactive editor; click Done
story <- use_narration(story)     # later: re-apply saved narration in a script
```

Or attach audio directly with
`beat_show(narration = narration("Script", audio = "take1.mp3"))`.
Non-WAV files need [ffmpeg](https://ffmpeg.org) outside the editor.

Export captions or a read-along script timed to the same beats:

``` r
export_script(story, "captions.srt")
export_script(story, "script.md")
```

See `vignette("ggblender")` for a longer walkthrough.
