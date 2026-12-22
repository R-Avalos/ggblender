"""Theme-driven materials: per-element ggplot colours feed a Principled BSDF."""

import bpy

PRESETS = {
    "studio": {"roughness": 0.45, "emission": 0.0, "bump": 0.0},
    "documentary": {"roughness": 0.78, "emission": 0.0, "bump": 0.15},
    "watercolor": {"roughness": 0.9, "emission": 0.0, "bump": 0.08},
    "neon_editorial": {"roughness": 0.2, "emission": 1.5, "bump": 0.0},
    "glass": {"roughness": 0.05, "emission": 0.0, "bump": 0.0, "transmission": 0.9},
}

# At full spotlight, unfocused points keep (1 - SPOT_DIM) of their colour and
# focused points glow with SPOT_GLOW emission strength.
SPOT_DIM = 0.85
SPOT_GLOW = 0.6


def new_material(name: str):
    material = bpy.data.materials.new(name)
    if material.node_tree is None:
        material.use_nodes = True
    return material


def math_node(nodes, operation: str, a=None, b=None):
    """Math node whose inputs are either sockets to link or constants."""
    node = nodes.new("ShaderNodeMath")
    node.operation = operation
    for index, value in enumerate((a, b)):
        if value is None:
            continue
        if isinstance(value, (int, float)):
            node.inputs[index].default_value = float(value)
        else:
            node.id_data.links.new(value, node.inputs[index])
    return node.outputs["Value"]


def build_point_material(theme: dict, spotlight: float = 0.0):
    preset = PRESETS[theme["preset"]]
    material = new_material("GG_Points")
    nodes, links = material.node_tree.nodes, material.node_tree.links
    bsdf = nodes["Principled BSDF"]

    color = nodes.new("ShaderNodeAttribute")
    color.attribute_type = "GEOMETRY"
    color.attribute_name = "color"
    base = color.outputs["Color"]
    bsdf.inputs["Roughness"].default_value = preset["roughness"]

    # Per-point "focus" (1 = focused) dims the rest and lights the focus.
    dim = None
    glow = None
    if spotlight > 0:
        focus = nodes.new("ShaderNodeAttribute")
        focus.attribute_type = "GEOMETRY"
        focus.attribute_name = "focus"
        unfocused = math_node(nodes, "SUBTRACT", 1.0, focus.outputs["Fac"])
        dim = math_node(
            nodes, "SUBTRACT", 1.0, math_node(nodes, "MULTIPLY", unfocused, SPOT_DIM * spotlight)
        )
        glow = math_node(nodes, "MULTIPLY", focus.outputs["Fac"], SPOT_GLOW * spotlight)
        scaled = nodes.new("ShaderNodeVectorMath")
        scaled.operation = "SCALE"
        links.new(base, scaled.inputs[0])
        links.new(dim, scaled.inputs["Scale"])
        base = scaled.outputs["Vector"]

    links.new(base, bsdf.inputs["Base Color"])

    if preset.get("transmission", 0) > 0:
        bsdf.inputs["Transmission Weight"].default_value = preset["transmission"]

    if preset["emission"] > 0 or glow is not None:
        links.new(base, bsdf.inputs["Emission Color"])
        if glow is None:
            bsdf.inputs["Emission Strength"].default_value = preset["emission"]
        elif preset["emission"] > 0:
            own = math_node(nodes, "MULTIPLY", dim, preset["emission"])
            links.new(math_node(nodes, "ADD", own, glow), bsdf.inputs["Emission Strength"])
        else:
            links.new(glow, bsdf.inputs["Emission Strength"])
    if preset["bump"] > 0:
        noise = nodes.new("ShaderNodeTexNoise")
        noise.inputs["Scale"].default_value = 400.0
        bump = nodes.new("ShaderNodeBump")
        bump.inputs["Strength"].default_value = preset["bump"]
        links.new(noise.outputs["Fac"], bump.inputs["Height"])
        links.new(bump.outputs["Normal"], bsdf.inputs["Normal"])
    return material


def build_axis_material(theme: dict):
    material = new_material("GG_Axes")
    bsdf = material.node_tree.nodes["Principled BSDF"]
    dark = theme["preset"] not in ("neon_editorial", "documentary")
    bsdf.inputs["Base Color"].default_value = (
        (0.02, 0.02, 0.02, 1.0) if dark else (0.8, 0.8, 0.9, 1.0)
    )
    bsdf.inputs["Roughness"].default_value = 0.6
    return material
