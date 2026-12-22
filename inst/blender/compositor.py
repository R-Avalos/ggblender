"""Colour management and compositor presets for the cinema themes.

The compositor chain is Render Layers -> bloom -> vignette -> film grain, with
strengths resolved in R and passed through ``scene.json``.
"""

import bpy

VIEW_TRANSFORMS = {
    "studio": "AgX",
    "documentary": "AgX",
    "watercolor": "Standard",
    "neon_editorial": "AgX",
    "glass": "AgX",
}

GRAIN_SCALE = 0.1
BLOOM_THRESHOLD = 0.6
VIGNETTE_FEATHER = 0.12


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


def build_tree(scene, theme: dict) -> None:
    scene.render.use_compositing = True
    tree = bpy.data.node_groups.new("GG_Compositor", "CompositorNodeTree")
    tree.interface.new_socket("Image", in_out="OUTPUT", socket_type="NodeSocketColor")
    scene.compositing_node_group = tree

    render_layers = tree.nodes.new("CompositorNodeRLayers")
    group_out = tree.nodes.new("NodeGroupOutput")
    current = render_layers.outputs["Image"]

    if theme["bloom"] > 0:
        current = add_bloom(tree, current, theme["bloom"])
    if theme["vignette"] > 0:
        current = add_vignette(
            tree, current, theme["vignette"],
            (scene.render.resolution_x, scene.render.resolution_y),
        )
    if theme["grain"] > 0:
        current = add_grain(tree, current, theme["grain"], scene.render.resolution_x)

    tree.links.new(current, group_out.inputs[0])


def apply(scene, theme: dict) -> None:
    scene.view_settings.view_transform = VIEW_TRANSFORMS[theme["preset"]]
    try:
        build_tree(scene, theme)
    except Exception as exc:  # cosmetic effects must not block the render
        print(f"ggblender: compositor effects skipped ({exc})")
        scene.compositing_node_group = None
