"""Headless entry point: build a ggblender scene from scene.json and render it.

Usage: blender --background --python main.py -- <path/to/scene.json>
"""

import json
import sys
import traceback
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import bpy  # noqa: E402

import builders  # noqa: E402
import compositor  # noqa: E402
import materials  # noqa: E402
import studio  # noqa: E402
import timeline  # noqa: E402


def get_scene_json_path() -> Path:
    if "--" not in sys.argv:
        raise ValueError("Expected '-- <path/to/scene.json>' in Blender CLI args.")
    idx = sys.argv.index("--") + 1
    return Path(sys.argv[idx]).resolve()


def clear_scene() -> None:
    for obj in list(bpy.data.objects):
        bpy.data.objects.remove(obj, do_unlink=True)
    for collection in list(bpy.data.collections):
        bpy.data.collections.remove(collection)
    bpy.data.orphans_purge(do_local_ids=True, do_linked_ids=True, do_recursive=True)


def configure_render(scene, render: dict, aspect: float) -> Path:
    preview = bool(render.get("preview"))
    output = Path(render["output"])

    scale = render.get("scale") or (0.5 if preview else 1.0)
    samples = render.get("samples")

    if preview:
        scene.render.engine = "BLENDER_EEVEE"
        scene.eevee.taa_render_samples = samples or 16
    else:
        scene.render.engine = "CYCLES"
        scene.cycles.samples = samples or 128
        scene.cycles.use_denoising = True

    # Even dimensions keep H.264 happy at any scale.
    width = max(2, round(1920 * scale / 2) * 2)
    scene.render.resolution_x = width
    scene.render.resolution_y = max(2, round(width / aspect / 2) * 2)
    scene.render.resolution_percentage = 100

    if render["format"] == "mp4":
        scene.render.image_settings.media_type = "VIDEO"
        scene.render.image_settings.file_format = "FFMPEG"
        scene.render.ffmpeg.format = "MPEG4"
        scene.render.ffmpeg.codec = "H264"
        scene.render.ffmpeg.constant_rate_factor = "MEDIUM"
        scene.render.ffmpeg.audio_codec = "AAC"
        scene.render.ffmpeg.audio_channels = "STEREO"
        scene.render.ffmpeg.audio_mixrate = 48000
        scene.render.ffmpeg.audio_bitrate = 192
    else:
        scene.render.image_settings.file_format = "PNG"
        scene.render.image_settings.color_mode = "RGB"

    # Blender appends the file extension itself.
    scene.render.filepath = str(output.with_suffix(""))
    return output


def finalize_movie(output: Path) -> None:
    """Blender appends the frame range to movie names; restore the requested name."""
    rendered = sorted(output.parent.glob(f"{output.stem}[0-9][0-9][0-9][0-9]-*.mp4"))
    if rendered:
        output.unlink(missing_ok=True)
        rendered[-1].replace(output)


def clamp_frame(scene, frame: int) -> int:
    return min(max(int(frame), scene.frame_start), scene.frame_end)


def render_stills(scene, stills: list) -> None:
    """Render one still per requested frame, each to its own file."""
    for still in stills:
        scene.frame_set(clamp_frame(scene, still["frame"]))
        scene.render.filepath = str(Path(still["output"]).with_suffix(""))
        bpy.ops.render.render(write_still=True)


def main() -> None:
    scene_path = get_scene_json_path()
    data = json.loads(scene_path.read_text(encoding="utf-8"))
    base_dir = scene_path.parent

    clear_scene()
    scene = bpy.context.scene
    theme = data["theme"]
    aspect = data["storyboard"]["aspect"]
    render = data["render"]
    direction = data["direction"]

    output = configure_render(scene, render, aspect)

    point_material = materials.build_point_material(theme, direction["spotlight"])
    axis_material = materials.build_axis_material(theme)
    layout = builders.build_stage(
        data["stage"], base_dir, point_material, axis_material, aspect,
        direction["callout_scale"],
    )

    rig = studio.build_rig(scene, theme, direction, layout)
    timeline.apply(scene, data["storyboard"], rig, layout["morphs"], layout["plots"])
    compositor.apply(scene, theme, base_dir)

    if render.get("stills"):
        render_stills(scene, render["stills"])
    elif render["format"] == "mp4":
        frames = render.get("frames")
        if frames:
            end = clamp_frame(scene, frames[1])
            scene.frame_start = clamp_frame(scene, frames[0])
            scene.frame_end = max(scene.frame_start, end)
        bpy.ops.render.render(animation=True)
        finalize_movie(output)
    else:
        scene.frame_set(scene.frame_start)
        bpy.ops.render.render(write_still=True)

    if render.get("save_blend"):
        bpy.ops.wm.save_as_mainfile(
            filepath=str(output.with_suffix(".blend")), copy=True
        )


if __name__ == "__main__":
    try:
        main()
    except Exception:
        traceback.print_exc()
        sys.exit(1)
