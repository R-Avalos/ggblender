---
name: blender-5-bpy
description: >-
  Write, edit, and debug Blender 5.2+ LTS Python (`bpy`) scripts inside
  `inst/blender/` for `ggblender`. Use whenever creating or modifying Python
  scene builders, multi-plot collections, Geometry Nodes morphing, binary
  foreach_set buffer loaders, CinemaTheme shader/compositor presets, camera
  rigs, timeline keyframes, or headless renders.
compatibility: Requires Blender 5.2+ LTS (bundled Python 3.13+) run via CLI --background
---

# Blender 5.2+ LTS (`bpy`) Scripting Rules for `ggblender`

## Core Constraints & Environment
- **Zero external dependencies:** Use only Blender 5.2's bundled Python 3.13 standard library (`array`, `json`, `math`, `pathlib`, `struct`, `sys`) and built-in modules (`bpy`, `bmesh`, `mathutils`, `gpu`). Never assume external `pip` packages are installed.
- **Data API first (`bpy.data`), avoid operators (`bpy.ops`):** In `--background` mode, context-sensitive `bpy.ops.*` calls frequently fail or run slowly. Construct meshes, point clouds, objects, collections, materials, lights, cameras, and node trees directly via `bpy.data.*.new()` and link them to collections.
- **Clean startup state:** Purge default objects (`Cube`, `Light`, `Camera`) and orphan data blocks at the start of `main.py` before reading `scene.json`.

## Mandatory Blender 5.0 / 5.2 API Rules (Avoid Legacy 3.x/4.x Patterns)
1. **No dict-style access to `bpy.props` storage:** Blender 5.0 removed dictionary access to RNA-defined property groups.
   - **Never write:** `scene['cycles']` or `obj['my_prop_group']`
   - **Always write:** `scene.cycles.samples = 64` (direct attribute access)
2. **Geometry Nodes modifier inputs (Blender 5.2+ RNA API):** Blender 5.2 replaced legacy `modifier["socket_1"]` IDProperty paths with proper RNA properties.
   - **Never write:** `mod["Input_2"] = 5.0` or `mod["Input_2_attribute_name"] = "height"`
   - **Always write:**
     ```python
     mod.properties.inputs.identifier.value = 5.0
     mod.properties.inputs.identifier.type = "ATTRIBUTE"
     mod.properties.inputs.identifier.attribute_name = "height"
     ```
3. **No `bgl` module:** `bgl` was removed in Blender 5.0. If GPU initialization is needed in `--background` mode, use `gpu.init()`.
4. **Principled BSDF (Blender 4.0+ / 5.x sockets):**
   - Use `"Base Color"`, `"Roughness"`, `"Metallic"`, `"IOR"`, `"Alpha"`.
   - For emissive elements (e.g., `"neon_editorial"` theme or `focus_subset(glow=True)`), set `"Emission Color"` and `"Emission Strength"`.
   - For specular highlights, use `"Specular IOR Level"`.
5. **Annotations API:** For lightweight 3D guide strokes via Python, use `frame.strokes.new()` and `stroke.points.add(...)`.

## High-Performance Geometry, Binary Buffers (`foreach_set`) & Morphing
- **Never create one `bpy.data.objects` per data row:** Looping to create thousands of separate objects stalls Blender's dependency graph. Always represent a plot layer as a **single** `Mesh` or `PointCloud` data-block with N points/vertices driven by a Geometry Nodes modifier.
- **Scaling modes by element count:**
  - `N <= 100,000`: Single `Mesh` with vertices at origin + Geometry Nodes `Instance on Points` (instancing a shared low-poly primitive such as a bevelled cube or 16-face icosphere).
  - `N > 100,000` (up to `1,000,000+`): Use `bpy.data.pointclouds.new(...)` (`POINTCLOUD` data-block) with `radius` attribute—Cycles renders native point clouds as true spheres with minimal VRAM overhead.
- **Fast binary `float32` loading via `array` + `foreach_set()`:**
  When `scene.json` points to a `.bin` little-endian `float32` buffer, load it directly into named domain attributes without Python `for` loops:
  ```python
  import array
  from pathlib import Path

  def load_vec3_attribute(data_block, attr_name: str, bin_path: Path, count: int):
      buf = array.array("f")
      with open(bin_path, "rb") as f:
          buf.fromfile(f, count * 3)
      attr = data_block.attributes.new(name=attr_name, type="FLOAT_VECTOR", domain="POINT")
      attr.data.foreach_set("vector", buf)
      return attr
  ```
- **Data Morphing (`transition_morph`):** Store consecutive states as named attributes (`pos_state_0`, `pos_state_1`, `color_state_0`, `color_state_1`, `scale_state_0`, `scale_state_1`) on the same data-block. Drive a Geometry Nodes `Mix` (Vector/Color/Float) tree using a keyframed `morph_progress` input (with optional per-point `Index` stagger offset) so transitions interpolate smoothly on the GPU/CPU.

## `CinemaTheme` Shader, Lighting & Compositor Presets (`materials.py`, `compositor.py`)
`scene.json` passes a `cinema_theme` block (`preset` + `overrides`) rather than raw Blender node graphs. Implement modular preset builders that coordinate four subsystems:
- **Materials (`materials.py`):** Build reusable node groups driven by per-element `ggplot` RGB/RGBA attributes (`Base Color`):
  - `"studio"`: Clean satin Principled BSDF (`Roughness = 0.45`, subtle bevel/AO).
  - `"documentary"`: Tactile matte clay/paper shader (`Roughness = 0.78`, fine procedural noise bump, subtle ambient occlusion).
  - `"watercolor"`: Procedural paper grain bump + translucent layered pigment shader with darkened edge falloff (`Layer Weight` / `Fresnel`).
  - `"neon_editorial"`: Low-roughness dark base (`Roughness = 0.2`) with glowing `Emission Color` edges/accents.
- **Color Management & Compositor (`compositor.py`):**
  - Enable `scene.use_nodes = True` and configure `scene.view_settings.view_transform = 'AgX'` (default for cinematic rolloff) or `'Standard'` for `"watercolor"` pastel accuracy.
  - Build compositor node trees (`CompositorNodeGlare`, `CompositorNodeLensdist`, procedural film grain, vignette) controlled by `cinema_theme.overrides` (e.g., `grain`, `bloom`).
- **Camera Optics (`cameras.py`):** Configure focal length (`35mm`–`85mm`), depth-of-field (`cam.dof.use_dof = True`, `focus_object` tracked to the active beat target empty, `aperture_fstop`), and smooth Bezier keyframe interpolation.

## Multi-Plot Scene Organization & Timeline Keyframes (`timeline.py`)
- **Collections:** Create top-level `Data_Geometry` and `Axes_Typography` collections, with child sub-collections per `PlotEntity` `id` (e.g., `Data_Geometry/flyway_map`, `Data_Geometry/stopover_chart`), plus `Studio_Rig`.
- **Anchoring:** Parent each `PlotEntity` root empty to its target world coordinates or data-anchor empty so popup charts move/scale cleanly from their anchor origin.
- **Beat Keyframes:** Animate visibility (`obj.hide_render` and `obj.hide_viewport` with `CONSTANT` interpolation) and reveal/camera transforms across `frame_start` to `frame_end` defined in `scene.json`.

## CLI Argument Parsing Pattern
```python
import sys
from pathlib import Path

def get_scene_json_path() -> Path:
    if "--" not in sys.argv:
        raise ValueError("Expected '-- <path/to/scene.json>' in Blender CLI args.")
    idx = sys.argv.index("--") + 1
    return Path(sys.argv[idx]).resolve()
```
