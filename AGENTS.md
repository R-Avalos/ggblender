# AGENTS.md — ggblender Development Guide

## Project Mission & Design Philosophy
`ggblender` is an R package that bridges `ggplot2`’s Grammar of Graphics with Blender 5.2+ LTS to produce cinematic 3D visualizations and documentary sequences.
- **Core Goal:** Minimize transaction and coordination costs for data analysts. Users must never have to open Blender, write `bpy` Python, or perform 3D coordinate/shader math to produce polished, broadcast-ready visual stories. 
- **Sensible Cinematic Defaults:** Any standard 2D `ggplot` passed to `render_blender()` must work as a one-liner by automatically wrapping it in a default `PlotEntity`, `Stage`, `StoryBoard`, and `CinemaTheme`.

## Architecture: 4-Layer S7 Domain Model + Headless Blender CLI
Do **NOT** use `reticulate` or C++ OpenGL bindings. Follow a strict decoupled pipeline:

### 1. R Grammar & S7 Domain Model (`R/`)
All internal IR objects are **S7 classes** (`S7::new_class()`) with strict property types and `validator` functions so invalid configurations fail fast in R before invoking Blender:
- **`PlotEntity` (Within-Plot Grammar via `+`):** Wraps a single `ggplot` compiled via `ggplot2::ggplot_build()`, a semantic `id` (e.g., `"flyway_map"`), spatial transform/anchoring, and within-plot narrative modifiers (`reveal_path()`, `reveal_stagger()`, `focus_subset()`, `callout_point()`) attached via `S7::method(ggplot2::ggplot_add, ...)`. Never re-implement `ggplot2` scale math or statistical summaries manually.
- **`Stage` (Spatial Composition via `|>`):** Represents a shared 3D Blender world hosting one or more `PlotEntity` objects simultaneously (e.g., a horizontal base map plus a floating popup chart positioned via `anchor_data("flyway_map", x = ..., y = ..., z_offset = ...)`), along with shared lighting and world environment.
- **`StoryBoard` (Temporal Choreography via `|>`):** Orchestrates a sequence of narrative `Beat`s across time (`fps`, `aspect`), directing camera movements (`camera_follow_path()`, `camera_orbit()`, `camera_push_in()`), entity visibility/reveals (`show()`, `reveal()`), cross-stage cuts/transitions (`transition_cut()`, `transition_morph()`), and optional voiceover `beat` text notes (exportable as Markdown/SRT markers).
- **`Direction` (How it is filmed, via `+`):** Pacing, camera shake/angle, lens (`focal_length`, `aperture`), spotlight, voiceover pauses, callout scale, and `aspect`. Presets are `direct_editorial()`, `direct_forensic()`, `direct_social()`. Directions never touch palette or materials; themes never touch camera or timing. Any direction combines with any theme.
- **`CinemaTheme` (How it looks, via `+`):** High-level aesthetic presets (`theme_cinema("studio")`, `theme_watercolor()`, `theme_neon()`, `theme_glass()`, `theme_documentary()`) with user-friendly overrides (`grain`, `lighting_mood`). Maps `ggplot_build()` palette colors into cohesive Blender materials, lighting, and compositor presets without exposing raw shader parameters to analysts.
- **Core verbs:** `gg_story()` builds a `Story`; add `direct_*()`, `theme_*()`, and `beat_*()` objects with `+`.

### 2. Data Morphing & Scaling Rules (`R/compiler.R`)
- **Persistent `element_id` for Morphs:** When consecutive beats use `transition_morph()`, track observations via `aes(element_id = ...)` (defaulting to row index when row counts match) and pre-compute target `(x, y, z)` coordinates, scales, and colors in R across states (`state_1`, `state_2`, ...) so Blender interpolates via Geometry Nodes attributes rather than re-computing statistical bins in Python.
- **Binary Buffer Threshold (`> 2,000` elements):** Never serialize dense coordinate/color arrays into `scene.json` text when element count exceeds `2,000`. Write raw little-endian `float32` binary buffers (`writeBin(as.numeric(vec), con, size = 4, endian = "little")`) into `data/*.bin` and reference their relative paths, byte offsets, and strides in `scene.json`.
- **Scale Guardrails:** Emit an actionable `cli::cli_warn()` if an unaggregated dataset exceeds `100,000` elements while using instanced meshes, recommending `point_mode = "native_cloud"` (for up to ~1M points) or pre-binning in R.

### 3. Process Bridge (`R/blender-cli.R`)
- Locate the local Blender executable via `options(ggblender.blender_path)`, environment variables, or standard OS paths.
- Check `blender --version` and emit an actionable `cli::cli_warn()` if the installed version is older than **Blender 5.0.0**.
- Execute headlessly via `processx::run()`: `blender --background --python <pkg>/blender/main.py -- <path/to/scene.json>`.
- Support `preview = TRUE` (fast EEVEE low-sample viewport render) alongside production `Cycles` stills, MP4 sequences, and optional `.blend` export.

### 4. Blender 5.2+ Scene Builder (`inst/blender/`)
- Modular Python scripts (`main.py`, `builders.py`, `studio.py`, `materials.py`, `compositor.py`, `timeline.py`) using only Blender 5.2’s built-in Python 3.13 stdlib and `bpy` APIs—zero external `pip` packages.

## R Package & S7 Coding Standards
- **Workflow:** Use `devtools`, `usethis`, `roxygen2`, and `testthat` (edition 3).
- **Style:** Follow the Tidyverse Style Guide (`<-` for assignment, `snake_case` for functions/variables, native pipe `|>`). Use `UpperCamelCase` for internal S7 classes (`PlotEntity`, `Stage`, `StoryBoard`, `CinemaTheme`) and `snake_case` for exported user functions (`gg_story()`, `direct_*()`, `theme_*()`, `beat_*()`, `blender_stage()`, `add_plot()`).
- **S7 Lifecycle:**
  - Always call `S7::methods_register()` inside `.onLoad()` in `R/zzz.R`.
  - Implement an `as_scene_list()` S7 generic on every Scene IR class to serialize deterministically into plain R lists for `jsonlite::write_json()`.
  - If adding custom `ggplot2` geoms or stats later, subclass `ggproto` per `ggplot2` conventions rather than S7.
- **Dependencies:** Keep `Imports` lean (`ggplot2`, `S7`, `jsonlite`, `processx`, `cli`, `rlang`, `vctrs`). Put optional formats (`nanoparquet`, `arrow`) in `Suggests` with `rlang::check_installed()`.
- **Documentation & Errors:** Complete `roxygen2` docs (`@param`, `@return`, `@export`, `@examples`) on all exports; wrap Blender execution examples in `if (has_blender())`. Use `cli::cli_abort()` and `cli::cli_inform()` for user messages.

## Python (`inst/blender/`) Standards
- Target **Blender 5.2+ LTS (`bpy` 5.x API)** conventions. Never use legacy 3.x/4.x patterns (`bgl`, dict-style `scene['cycles']` access, or pre-5.0 Geometry Nodes `modifier["Input_2"]` IDProperty indexing).
- Never instantiate separate `bpy.data.objects` per data row. Represent point/bar/morph datasets as single mesh or `POINTCLOUD` data-blocks populated via `foreach_set()` and driven by Geometry Nodes attributes.
- Organize every generated `.blend` file into deterministic Collections (`Data_Geometry/<plot_id>`, `Axes_Typography/<plot_id>`, `Studio_Rig`) so scenes remain clean and inspectable.

## Testing & CI Strategy
- **Unit Tests (`tests/testthat/`):** Test S7 validators, `+` and `|>` composition, data-coordinate anchoring math (`anchor_data()`), `element_id` morph state alignment, `float32` binary buffer round-trips, and multi-beat `scene.json` serialization in pure R without requiring Blender installed.
- **Integration Tests:** Guard tests that execute the Blender binary behind `skip_if_not(has_blender())`.

## Agent Behavior Rules
- Start minimal and incremental: ensure single-plot `render_blender(p)` works end-to-end first, then layer on multi-plot `Stage` anchoring, `StoryBoard` beats, `transition_morph()`, and additional `CinemaTheme` presets cleanly.
- Keep R S7 classes, `scene.json` schema, and `inst/blender/` builders synchronized whenever adding features.
- Run or remind to run `devtools::document()` and `devtools::test()` after editing R source files.
