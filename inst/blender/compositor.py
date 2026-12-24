"""Colour management and compositor presets for the cinema themes.

Colour is handled in three steps: ggplot colours are converted from sRGB to
Blender's linear working space when they are built, the compositor chain
(Render Layers -> bloom -> vignette -> film grain) runs in linear light, and a
view transform (AgX by default) turns the result into display colour. Brand
overlays such as logos are added after the view transform, so it never alters
them. Strengths and settings are resolved in R and passed through
``scene.json``.
"""

from pathlib import Path

import bpy

GRAIN_SCALE = 0.1
BLOOM_THRESHOLD = 0.6
VIGNETTE_FEATHER = 0.12
OVERLAY_MARGIN = 0.04


def set_enum(owner, prop: str, value: str) -> None:
    """Set an enum, tolerating names missing from this Blender build."""
    try:
        setattr(owner, prop, value)
    except TypeError as exc:
        print(f"ggblender: {prop} {value!r} is unavailable ({exc})")


def configure_view(view, display, theme: dict, with_exposure: bool = True) -> None:
    """Apply the theme's view transform, look, and (optionally) exposure."""
    set_enum(display, "display_device", theme["display_device"])
    set_enum(view, "view_transform", theme["view_transform"])
    set_enum(view, "look", theme["look"])
    if with_exposure:
        view.exposure = theme["exposure"]
        view.gamma = 1.0


def new_mix(nodes, blend_type):
    mix = nodes.new("ShaderNodeMix")
    mix.data_type = "RGBA"
    mix.blend_type = blend_type
    mix.clamp_result = False
    return mix


def add_bloom(tree, source, strength):
    glare = tree.nodes.new("CompositorNodeGlare")
    glare.inputs["Type"].default_value = "Bloom"
    glare.inputs["Strength"].default_value = strength
    glare.inputs["Threshold"].default_value = BLOOM_THRESHOLD
    tree.links.new(source, glare.inputs["Image"])
    return glare.outputs["Image"]


def add_vignette(tree, source, strength, resolution):
    nodes, links = tree.nodes, tree.links
    width, height = resolution
    ellipse = nodes.new("CompositorNodeEllipseMask")
    ellipse.inputs["Position"].default_value = (0.5, 0.5)
    # Ellipse sizes are relative to the image width on both axes.
    ellipse.inputs["Size"].default_value = (0.95, 0.95 * height / width)

    blur = nodes.new("CompositorNodeBlur")
    feather = VIGNETTE_FEATHER * width
    blur.inputs["Size"].default_value = (feather, feather)
    links.new(ellipse.outputs["Mask"], blur.inputs["Image"])

    # factor = strength * (1 - mask): darkening grows toward the edges.
    factor = nodes.new("ShaderNodeMath")
    factor.operation = "MULTIPLY_ADD"
    links.new(blur.outputs["Image"], factor.inputs[0])
    factor.inputs[1].default_value = -strength
    factor.inputs[2].default_value = strength

    darken = new_mix(nodes, "MULTIPLY")
    darken.inputs[7].default_value = (0.0, 0.0, 0.0, 1.0)
    links.new(factor.outputs["Value"], darken.inputs[0])
    links.new(source, darken.inputs[6])
    return darken.outputs[2]


def add_grain(tree, source, strength, width):
    nodes, links = tree.nodes, tree.links
    coords = nodes.new("CompositorNodeImageCoordinates")
    noise = nodes.new("ShaderNodeTexNoise")
    noise.inputs["Scale"].default_value = float(width)
    noise.inputs["Detail"].default_value = 0.0
    links.new(source, coords.inputs["Image"])
    links.new(coords.outputs["Normalized"], noise.inputs["Vector"])

    # Linear light keeps mean brightness while adding +/- noise.
    grain = new_mix(nodes, "LINEAR_LIGHT")
    grain.inputs[0].default_value = strength * GRAIN_SCALE
    links.new(source, grain.inputs[6])
    links.new(noise.outputs["Factor"], grain.inputs[7])
    return grain.outputs[2]


def load_overlay(tree, base_dir, relative: str):
    image = bpy.data.images.load(str(Path(base_dir) / relative))
    # Overlays are already display colour, so their values must pass untouched.
    image.colorspace_settings.name = "Non-Color"
    image.alpha_mode = "STRAIGHT"
    node = tree.nodes.new("CompositorNodeImage")
    node.image = image
    return node, image


def add_alpha_over(tree, background, foreground, opacity, straight=True):
    over = tree.nodes.new("CompositorNodeAlphaOver")
    over.inputs["Straight Alpha"].default_value = straight
    over.inputs["Fac"].default_value = opacity
    tree.links.new(background, over.inputs["Background"])
    tree.links.new(foreground, over.inputs["Foreground"])
    return over


def add_gain(tree, source, stops: float):
    """Scale linear light by 2**stops."""
    gain = new_mix(tree.nodes, "MULTIPLY")
    gain.inputs[0].default_value = 1.0
    factor = 2.0**stops
    gain.inputs[7].default_value = (factor, factor, factor, 1.0)
    tree.links.new(source, gain.inputs[6])
    return gain.outputs[2]


def add_backdrop(tree, source, theme: dict):
    """Fill the empty background with the brand colour, exactly.

    The brand colour is run through the inverse view transform so that the
    forward transform at the end of the chain returns it unchanged. Placing it
    before the vignette and grain keeps those effects working on it.
    """
    digits = theme["world_color"].lstrip("#")
    flat = tree.nodes.new("CompositorNodeRGB")
    flat.outputs[0].default_value = tuple(
        int(digits[i : i + 2], 16) / 255 for i in (0, 2, 4)
    ) + (1.0,)

    invert = tree.nodes.new("CompositorNodeConvertToDisplay")
    configure_view(invert.view_settings, invert.display_settings, theme, with_exposure=False)
    invert.inputs["Invert"].default_value = True
    tree.links.new(flat.outputs[0], invert.inputs["Image"])

    color = invert.outputs["Image"]
    if theme["exposure"] != 0:
        # The exposure gain comes later, so undo it here.
        color = add_gain(tree, color, -theme["exposure"])
    return add_alpha_over(tree, color, source, 1.0, straight=False).outputs["Image"]


def add_logo(tree, source, spec: dict, base_dir, resolution):
    width, height = resolution
    node, image = load_overlay(tree, base_dir, spec["image"])
    image_w, image_h = image.size
    target_w = spec["size"] * width
    target_h = target_w * image_h / image_w

    scale = tree.nodes.new("CompositorNodeScale")
    scale.inputs["Type"].default_value = "Absolute"
    scale.inputs["X"].default_value = target_w
    scale.inputs["Y"].default_value = target_h
    tree.links.new(node.outputs["Image"], scale.inputs["Image"])

    # Transform offsets are in pixels from the frame centre.
    margin = OVERLAY_MARGIN * width
    vertical, horizontal = spec["position"].split("_")
    move = tree.nodes.new("CompositorNodeTransform")
    move.inputs["X"].default_value = (1 if horizontal == "right" else -1) * (
        width / 2 - margin - target_w / 2
    )
    move.inputs["Y"].default_value = (1 if vertical == "top" else -1) * (
        height / 2 - margin - target_h / 2
    )
    tree.links.new(scale.outputs["Image"], move.inputs["Image"])
    over = add_alpha_over(tree, source, move.outputs["Image"], spec["opacity"])
    return over.outputs["Image"]


def key_fade(scene, over, spec: dict) -> None:
    """Fade the overlay in at `start` and out after `duration`, in seconds."""
    fps = scene.render.fps / scene.render.fps_base
    first = scene.frame_start + round(spec["start"] * fps)
    ramp = max(1, round(spec["fade"] * fps))
    keys = [(first, 0.0), (first + ramp, 1.0)]
    if spec.get("duration"):
        last = first + max(2 * ramp, round(spec["duration"] * fps))
        keys += [(last - ramp, 1.0), (last, 0.0)]
    fac = over.inputs["Fac"]
    for frame, value in keys:
        fac.default_value = value
        fac.keyframe_insert("default_value", frame=frame)


def add_lower_third(scene, tree, source, spec: dict, base_dir):
    node, _ = load_overlay(tree, base_dir, spec["image"])
    # The banner is drawn on a frame-shaped canvas, so it only needs stretching.
    fit = tree.nodes.new("CompositorNodeScale")
    fit.inputs["Type"].default_value = "Render Size"
    tree.links.new(node.outputs["Image"], fit.inputs["Image"])
    over = add_alpha_over(tree, source, fit.outputs["Image"], 1.0)
    key_fade(scene, over, spec)
    return over.outputs["Image"]


def add_display_stage(scene, tree, source, theme: dict, base_dir):
    """Tone-map in the compositor, then lay brand overlays over the result."""
    convert = tree.nodes.new("CompositorNodeConvertToDisplay")
    # The node has no exposure control, so apply it as a gain in linear light.
    configure_view(convert.view_settings, convert.display_settings, theme, with_exposure=False)
    if theme["exposure"] != 0:
        source = add_gain(tree, source, theme["exposure"])
    tree.links.new(source, convert.inputs["Image"])
    current = convert.outputs["Image"]

    overlays = theme.get("overlays") or {}
    resolution = (scene.render.resolution_x, scene.render.resolution_y)
    if "logo" in overlays:
        current = add_logo(tree, current, overlays["logo"], base_dir, resolution)
    if "lower_third" in overlays:
        current = add_lower_third(scene, tree, current, overlays["lower_third"], base_dir)
    return current


def needs_display_stage(theme: dict) -> bool:
    return bool(theme.get("overlays") or theme.get("world_color"))


def build_tree(scene, theme: dict, base_dir) -> None:
    scene.render.use_compositing = True
    tree = bpy.data.node_groups.new("GG_Compositor", "CompositorNodeTree")
    tree.interface.new_socket("Image", in_out="OUTPUT", socket_type="NodeSocketColor")
    scene.compositing_node_group = tree

    render_layers = tree.nodes.new("CompositorNodeRLayers")
    group_out = tree.nodes.new("NodeGroupOutput")
    current = render_layers.outputs["Image"]

    if theme["bloom"] > 0:
        current = add_bloom(tree, current, theme["bloom"])
    if theme.get("world_color"):
        scene.render.film_transparent = True
        current = add_backdrop(tree, current, theme)
    if theme["vignette"] > 0:
        current = add_vignette(
            tree, current, theme["vignette"],
            (scene.render.resolution_x, scene.render.resolution_y),
        )
    if theme["grain"] > 0:
        current = add_grain(tree, current, theme["grain"], scene.render.resolution_x)
    if needs_display_stage(theme):
        current = add_display_stage(scene, tree, current, theme, base_dir)

    tree.links.new(current, group_out.inputs[0])


def apply(scene, theme: dict, base_dir) -> None:
    configure_view(scene.view_settings, scene.display_settings, theme)
    try:
        build_tree(scene, theme, base_dir)
    except Exception as exc:  # cosmetic effects must not block the render
        print(f"ggblender: compositor effects skipped ({exc})")
        scene.compositing_node_group = None
        scene.render.film_transparent = False
        return
    if needs_display_stage(theme):
        # The compositor has already tone-mapped; the scene must not do it again.
        set_enum(scene.view_settings, "look", "None")
        scene.view_settings.exposure = 0.0
        set_enum(scene.view_settings, "view_transform", "Raw")
