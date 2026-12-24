"""Build plot geometry: one data-block per layer, driven by Geometry Nodes."""

import array
import math

import bpy

PLOT_WIDTH = 4.0
POINT_RADIUS = 0.03
AXIS_THICKNESS = 0.012
TICK_LENGTH = 0.06
TICK_LABEL_SIZE = 0.11
AXIS_TITLE_SIZE = 0.14
PLOT_TITLE_SIZE = 0.2
LABEL_GAP = 0.05
# Room reserved around the plot panel for labels: left, right, bottom, top.
LABEL_MARGIN = (0.6, 0.1, 0.65, 0.55)
LEGEND_GAP = 0.3
LEGEND_SWATCH = 0.1
LEGEND_ROW = 0.2
STRIDE_FLOATS = 10
# Depth span, in stage units, of the `z` aesthetic (towards the camera is -y).
PLOT_DEPTH = 1.0
CALLOUT_TEXT_SIZE = 0.13
CALLOUT_LEADER = 0.22
CALLOUT_GAP = 0.03


def get_collection(name: str, parent):
    collection = bpy.data.collections.get(name)
    if collection is None:
        collection = bpy.data.collections.new(name)
        parent.children.link(collection)
    return collection


def srgb_to_linear(value: float) -> float:
    if value <= 0.04045:
        return value / 12.92
    return ((value + 0.055) / 1.055) ** 2.4


def read_layer_arrays(data: dict, base_dir):
    """Return (x, y, z, r, g, b, a, element_id, focus, radius) float sequences."""
    if data["storage"] == "inline":
        return (
            data["x"], data["y"], data["z"], data["r"], data["g"],
            data["b"], data["a"], data["element_id"], data["focus"],
            data["radius"],
        )

    count = data["count"]
    buf = array.array("f")
    with open(base_dir / data["path"], "rb") as handle:
        buf.fromfile(handle, count * data["stride_bytes"] // 4)
    # Little-endian float32 buffers; Blender targets little-endian hosts.
    return tuple(buf[i::STRIDE_FLOATS] for i in (0, 1, 2, 3, 4, 5, 6, 7, 8, 9))


def point_instancer_tree(material, flat: bool = False):
    """Instance a unit sphere (or camera-facing disc) per point, sized by `radius`."""
    name = "GG_PointInstancer_Flat" if flat else "GG_PointInstancer"
    tree = bpy.data.node_groups.get(name)
    if tree is not None:
        return tree

    tree = bpy.data.node_groups.new(name, "GeometryNodeTree")
    tree.interface.new_socket("Geometry", in_out="INPUT", socket_type="NodeSocketGeometry")
    tree.interface.new_socket("Geometry", in_out="OUTPUT", socket_type="NodeSocketGeometry")

    nodes, links = tree.nodes, tree.links
    group_in = nodes.new("NodeGroupInput")
    group_out = nodes.new("NodeGroupOutput")
    instance = nodes.new("GeometryNodeInstanceOnPoints")
    if flat:
        shape = nodes.new("GeometryNodeMeshCylinder")
        shape.inputs["Vertices"].default_value = 24
        shape.inputs["Radius"].default_value = POINT_RADIUS
        shape.inputs["Depth"].default_value = POINT_RADIUS * 0.1
        # Cylinders stand along Z; the plot plane is XZ, seen along Y.
        instance.inputs["Rotation"].default_value = (math.pi / 2, 0.0, 0.0)
        shape_out = shape.outputs["Mesh"]
    else:
        shape = nodes.new("GeometryNodeMeshIcoSphere")
        shape.inputs["Radius"].default_value = POINT_RADIUS
        shape.inputs["Subdivisions"].default_value = 2
        shape_out = shape.outputs["Mesh"]

    radius = nodes.new("GeometryNodeInputNamedAttribute")
    radius.data_type = "FLOAT"
    radius.inputs["Name"].default_value = "radius"

    realize = nodes.new("GeometryNodeRealizeInstances")
    smooth = nodes.new("GeometryNodeSetShadeSmooth")
    set_material = nodes.new("GeometryNodeSetMaterial")
    set_material.inputs["Material"].default_value = material

    links.new(group_in.outputs["Geometry"], instance.inputs["Points"])
    links.new(shape_out, instance.inputs["Instance"])
    links.new(radius.outputs["Attribute"], instance.inputs["Scale"])
    links.new(instance.outputs["Instances"], realize.inputs["Geometry"])
    links.new(realize.outputs["Geometry"], smooth.inputs["Geometry"])
    links.new(smooth.outputs["Geometry"], set_material.inputs["Geometry"])
    links.new(set_material.outputs["Geometry"], group_out.inputs["Geometry"])
    return tree


def state_positions(x, y, z, plot: dict, size):
    width, height = size
    ox, oy, oz = plot["position"]
    n = len(x)
    co = array.array("f", [0.0]) * (3 * n)
    co[0::3] = array.array("f", (ox + (v - 0.5) * width for v in x))
    co[1::3] = array.array("f", (oy - v * PLOT_DEPTH for v in z))
    co[2::3] = array.array("f", (oz + (v - 0.5) * height for v in y))
    return co


def state_colors(r, g, b, a):
    n = len(r)
    rgba = array.array("f", [0.0]) * (4 * n)
    rgba[0::4] = array.array("f", (srgb_to_linear(v) for v in r))
    rgba[1::4] = array.array("f", (srgb_to_linear(v) for v in g))
    rgba[2::4] = array.array("f", (srgb_to_linear(v) for v in b))
    rgba[3::4] = array.array("f", a)
    return rgba


def socket_by_id(sockets, identifier: str):
    """Mix nodes reuse socket names per data type; identifiers are unique."""
    return next(s for s in sockets if s.identifier == identifier)


def morph_tree(state_count: int):
    """Piecewise-linear blend across state_1..state_K, driven by a State input.

    State 0 is the layer's own position/color (state_1); State K-1 is state_K.
    Later states are read from the pos_state_<k> and color_state_<k> attributes.
    """
    name = f"GG_Morph_{state_count}"
    tree = bpy.data.node_groups.get(name)
    if tree is not None:
        return tree

    tree = bpy.data.node_groups.new(name, "GeometryNodeTree")
    tree.interface.new_socket("Geometry", in_out="INPUT", socket_type="NodeSocketGeometry")
    state_socket = tree.interface.new_socket(
        "State", in_out="INPUT", socket_type="NodeSocketFloat"
    )
    state_socket.default_value = 0.0
    state_socket.min_value = 0.0
    state_socket.max_value = float(state_count - 1)
    tree.interface.new_socket("Geometry", in_out="OUTPUT", socket_type="NodeSocketGeometry")

    nodes, links = tree.nodes, tree.links
    group_in = nodes.new("NodeGroupInput")
    group_out = nodes.new("NodeGroupOutput")
    set_position = nodes.new("GeometryNodeSetPosition")
    store_color = nodes.new("GeometryNodeStoreNamedAttribute")
    store_color.data_type = "FLOAT_COLOR"
    store_color.domain = "POINT"
    store_color.inputs["Name"].default_value = "color"

    position = nodes.new("GeometryNodeInputPosition")
    color = nodes.new("GeometryNodeInputNamedAttribute")
    color.data_type = "FLOAT_COLOR"
    color.inputs["Name"].default_value = "color"

    pos_out = position.outputs["Position"]
    col_out = color.outputs["Attribute"]

    for k in range(2, state_count + 1):
        step = nodes.new("ShaderNodeMath")
        step.operation = "SUBTRACT"
        step.use_clamp = True
        step.inputs[1].default_value = float(k - 2)
        links.new(group_in.outputs["State"], step.inputs[0])

        next_pos = nodes.new("GeometryNodeInputNamedAttribute")
        next_pos.data_type = "FLOAT_VECTOR"
        next_pos.inputs["Name"].default_value = f"pos_state_{k}"
        mix_pos = nodes.new("ShaderNodeMix")
        mix_pos.data_type = "VECTOR"
        links.new(step.outputs["Value"], socket_by_id(mix_pos.inputs, "Factor_Float"))
        links.new(pos_out, socket_by_id(mix_pos.inputs, "A_Vector"))
        links.new(next_pos.outputs["Attribute"], socket_by_id(mix_pos.inputs, "B_Vector"))
        pos_out = socket_by_id(mix_pos.outputs, "Result_Vector")

        next_col = nodes.new("GeometryNodeInputNamedAttribute")
        next_col.data_type = "FLOAT_COLOR"
        next_col.inputs["Name"].default_value = f"color_state_{k}"
        mix_col = nodes.new("ShaderNodeMix")
        mix_col.data_type = "RGBA"
        links.new(step.outputs["Value"], socket_by_id(mix_col.inputs, "Factor_Float"))
        links.new(col_out, socket_by_id(mix_col.inputs, "A_Color"))
        links.new(next_col.outputs["Attribute"], socket_by_id(mix_col.inputs, "B_Color"))
        col_out = socket_by_id(mix_col.outputs, "Result_Color")

    links.new(group_in.outputs["Geometry"], set_position.inputs["Geometry"])
    links.new(pos_out, set_position.inputs["Position"])
    links.new(set_position.outputs["Geometry"], store_color.inputs["Geometry"])
    links.new(col_out, store_color.inputs["Value"])
    links.new(store_color.outputs["Geometry"], group_out.inputs["Geometry"])
    return tree


def add_morph_modifier(obj, state_count: int) -> dict:
    modifier = obj.modifiers.new("Morph", "NODES")
    tree = morph_tree(state_count)
    modifier.node_group = tree
    state_id = next(
        item.identifier
        for item in tree.interface.items_tree
        if item.item_type == "SOCKET" and item.name == "State"
    )
    modifier.properties.inputs[state_id]["value"] = 0.0
    return {
        "object": obj,
        "modifier": modifier.name,
        "socket_id": state_id,
        "data_path": (
            f'modifiers["{modifier.name}"].properties.inputs["{state_id}"]["value"]'
        ),
        "state_count": state_count,
    }


def focus_bounds(co, focus):
    """World (min_x, max_x, min_z, max_z) of focused points, or None.

    None when no point, or every point, is focused: spotlighting only
    matters when focus_subset() singles some rows out.
    """
    picked = [i for i, f in enumerate(focus) if f > 0.5]
    if not picked or len(picked) == len(focus):
        return None
    xs = [co[3 * i] for i in picked]
    zs = [co[3 * i + 2] for i in picked]
    return min(xs), max(xs), min(zs), max(zs)


def build_point_layer(
    layer: dict, plot: dict, base_dir, material, collection, size,
    morphs=None, focus_boxes=None,
):
    x, y, z, r, g, b, a, element_id, focus, rel_radius = read_layer_arrays(
        layer["data"], base_dir
    )
    n = layer["count"]
    co = state_positions(x, y, z, plot, size)
    rgba = state_colors(r, g, b, a)
    if focus_boxes is not None:
        box = focus_bounds(co, focus)
        if box is not None:
            focus_boxes.append((box, plot["position"][1]))

    name = f"{plot['id']}_points"
    native = layer["point_mode"] == "native_cloud"

    if native:
        data_block = bpy.data.pointclouds.new(name)
        data_block.resize(n)
        data_block.points.foreach_set("co", co)
        radius = data_block.attributes.get("radius") or data_block.attributes.new(
            "radius", "FLOAT", "POINT"
        )
        radius.data.foreach_set(
            "value", array.array("f", (v * POINT_RADIUS for v in rel_radius))
        )
        data_block.materials.append(material)
    else:
        data_block = bpy.data.meshes.new(name)
        data_block.vertices.add(n)
        data_block.vertices.foreach_set("co", co)
        # Relative radius; the instancer scales a POINT_RADIUS-sized shape by it.
        radius = data_block.attributes.new("radius", "FLOAT", "POINT")
        radius.data.foreach_set("value", array.array("f", rel_radius))

    color = data_block.attributes.new("color", "FLOAT_COLOR", "POINT")
    color.data.foreach_set("color", rgba)
    ids = data_block.attributes.new("element_id", "FLOAT", "POINT")
    ids.data.foreach_set("value", array.array("f", element_id))
    focus_attr = data_block.attributes.new("focus", "FLOAT", "POINT")
    focus_attr.data.foreach_set("value", array.array("f", focus))

    states = layer.get("states") or {}
    for k in range(2, len(states) + 1):
        sx, sy, sz, sr, sg, sb, sa, _, _, _ = read_layer_arrays(
            states[f"state_{k}"], base_dir
        )
        pos = data_block.attributes.new(f"pos_state_{k}", "FLOAT_VECTOR", "POINT")
        pos.data.foreach_set("vector", state_positions(sx, sy, sz, plot, size))
        col = data_block.attributes.new(f"color_state_{k}", "FLOAT_COLOR", "POINT")
        col.data.foreach_set("color", state_colors(sr, sg, sb, sa))

    if not native:
        data_block.update()

    obj = bpy.data.objects.new(name, data_block)
    collection.objects.link(obj)
    if len(states) > 1:
        morph = add_morph_modifier(obj, len(states))
        if morphs is not None:
            morphs.append(morph)
    if not native:
        modifier = obj.modifiers.new("Points", "NODES")
        modifier.node_group = point_instancer_tree(
            material, flat=layer["point_mode"] == "flat"
        )
    return obj


def box_mesh(boxes, y0, y1):
    """Vertices and quad faces for axis-aligned thin boxes in the XZ plane."""
    verts, faces = [], []
    faces_one = [
        (0, 1, 2, 3), (4, 7, 6, 5), (0, 4, 5, 1),
        (1, 5, 6, 2), (2, 6, 7, 3), (3, 7, 4, 0),
    ]
    for xa, xb, za, zb in boxes:
        base = len(verts)
        verts += [
            (xa, y0, za), (xb, y0, za), (xb, y0, zb), (xa, y0, zb),
            (xa, y1, za), (xb, y1, za), (xb, y1, zb), (xa, y1, zb),
        ]
        faces += [tuple(base + i for i in f) for f in faces_one]
    return verts, faces


def build_text(name, body, size, location, material, collection,
               align_x="CENTER", align_y="CENTER", vertical=False):
    """One font-curve object per label, standing in the XZ plane facing the camera."""
    curve = bpy.data.curves.new(name, "FONT")
    curve.body = body
    curve.size = size
    curve.align_x = align_x
    curve.align_y = align_y
    curve.materials.append(material)
    obj = bpy.data.objects.new(name, curve)
    obj.location = location
    obj.rotation_euler = (math.pi / 2, -math.pi / 2 if vertical else 0.0, 0.0)
    collection.objects.link(obj)
    return obj


def build_axes(plot: dict, material, collection, size, top_clearance=0.0):
    """Axis lines and tick marks (one mesh), plus tick labels and titles.

    `top_clearance` lifts the titles above anything (callouts) that rises past
    the top of the panel.
    """
    width, height = size
    ox, oy, oz = plot["position"]
    pad = 0.04
    t = AXIS_THICKNESS
    x0, x1 = ox - width / 2 - pad, ox + width / 2 + pad
    z0, z1 = oz - height / 2 - pad, oz + height / 2 + pad
    y0, y1 = oy - t / 2, oy + t / 2
    axes = plot.get("axes") or {}
    x_axis = axes.get("x") or {}
    y_axis = axes.get("y") or {}

    def px(v):
        return ox + (v - 0.5) * width

    def pz(v):
        return oz + (v - 0.5) * height

    boxes = [(x0, x1, z0, z0 + t), (x0, x0 + t, z0, z1)]
    for v in x_axis.get("breaks", []):
        boxes.append((px(v) - t / 2, px(v) + t / 2, z0 - TICK_LENGTH, z0))
    for v in y_axis.get("breaks", []):
        boxes.append((x0 - TICK_LENGTH, x0, pz(v) - t / 2, pz(v) + t / 2))
    verts, faces = box_mesh(boxes, y0, y1)

    mesh = bpy.data.meshes.new(f"{plot['id']}_axes")
    mesh.from_pydata(verts, [], faces)
    mesh.update()
    mesh.materials.append(material)
    obj = bpy.data.objects.new(f"{plot['id']}_axes", mesh)
    collection.objects.link(obj)

    pid = plot["id"]
    label_z = z0 - TICK_LENGTH - LABEL_GAP
    label_x = x0 - TICK_LENGTH - LABEL_GAP
    for i, (v, text) in enumerate(zip(x_axis.get("breaks", []), x_axis.get("labels", []))):
        build_text(f"{pid}_xlabel_{i}", text, TICK_LABEL_SIZE, (px(v), oy, label_z),
                   material, collection, "CENTER", "TOP")
    for i, (v, text) in enumerate(zip(y_axis.get("breaks", []), y_axis.get("labels", []))):
        build_text(f"{pid}_ylabel_{i}", text, TICK_LABEL_SIZE, (label_x, oy, pz(v)),
                   material, collection, "RIGHT", "CENTER")

    if x_axis.get("title"):
        build_text(f"{pid}_xtitle", x_axis["title"], AXIS_TITLE_SIZE,
                   (ox, oy, label_z - TICK_LABEL_SIZE - 2 * LABEL_GAP),
                   material, collection, "CENTER", "TOP")
    if y_axis.get("title"):
        longest = max((len(s) for s in y_axis.get("labels", [])), default=0)
        offset = TICK_LABEL_SIZE * 0.6 * longest + 2 * LABEL_GAP
        build_text(f"{pid}_ytitle", y_axis["title"], AXIS_TITLE_SIZE,
                   (label_x - offset, oy, oz), material, collection,
                   "CENTER", "BOTTOM", vertical=True)
    top = z1 + 2 * LABEL_GAP + top_clearance
    if axes.get("subtitle"):
        build_text(f"{pid}_subtitle", axes["subtitle"], AXIS_TITLE_SIZE,
                   (x0, oy, top), material, collection, "LEFT", "BOTTOM")
        top += AXIS_TITLE_SIZE * 1.4
    if axes.get("title"):
        build_text(f"{pid}_title", axes["title"], PLOT_TITLE_SIZE,
                   (x0, oy, top), material, collection, "LEFT", "BOTTOM")
    return obj


def legend_extent(legend) -> float:
    """Horizontal room a legend needs to the right of the panel."""
    if not legend or not legend.get("labels"):
        return 0.0
    chars = max(
        [len(t) for t in legend["labels"]] + [len(legend.get("title") or "")]
    )
    return LEGEND_GAP + LEGEND_SWATCH + LABEL_GAP + TICK_LABEL_SIZE * 0.6 * chars


def build_legend(plot: dict, point_material, text_material, collection, size):
    """Colour swatches (one mesh with a colour attribute) and their labels."""
    legend = plot.get("legend")
    if not legend or not legend.get("labels"):
        return None
    width, height = size
    ox, oy, oz = plot["position"]
    x0 = ox + width / 2 + LEGEND_GAP
    top = oz + height / 2
    pid = plot["id"]

    title_height = 0.0
    if legend.get("title"):
        build_text(f"{pid}_legend_title", legend["title"], AXIS_TITLE_SIZE,
                   (x0, oy, top), text_material, collection, "LEFT", "TOP")
        title_height = AXIS_TITLE_SIZE * 1.8

    verts, faces, colors = [], [], []
    rows = zip(legend["labels"], legend["r"], legend["g"], legend["b"])
    for i, (label, r, g, b) in enumerate(rows):
        zc = top - title_height - LEGEND_ROW * (i + 0.5)
        half = LEGEND_SWATCH / 2
        base = len(verts)
        verts += [
            (x0, oy, zc - half), (x0 + LEGEND_SWATCH, oy, zc - half),
            (x0 + LEGEND_SWATCH, oy, zc + half), (x0, oy, zc + half),
        ]
        faces.append((base, base + 1, base + 2, base + 3))
        colors += [srgb_to_linear(r), srgb_to_linear(g), srgb_to_linear(b), 1.0] * 4
        build_text(f"{pid}_legend_label_{i}", label, TICK_LABEL_SIZE,
                   (x0 + LEGEND_SWATCH + LABEL_GAP, oy, zc),
                   text_material, collection, "LEFT", "CENTER")

    mesh = bpy.data.meshes.new(f"{pid}_legend")
    mesh.from_pydata(verts, [], faces)
    mesh.update()
    color = mesh.attributes.new("color", "FLOAT_COLOR", "POINT")
    color.data.foreach_set("color", array.array("f", colors))
    mesh.materials.append(point_material)
    obj = bpy.data.objects.new(f"{pid}_legend", mesh)
    collection.objects.link(obj)
    return obj


def callout_geometry(plot: dict, size, scale: float):
    """World anchor, leader top, and text size for each callout of a plot."""
    width, height = size
    ox, oy, oz = plot["position"]
    text_size = CALLOUT_TEXT_SIZE * scale
    leader = CALLOUT_LEADER * scale
    out = []
    for callout in plot.get("callouts") or []:
        x = ox + (callout["x"] - 0.5) * width
        z = oz + (callout["y"] - 0.5) * height + POINT_RADIUS
        out.append((callout["label"], x, z, z + leader, text_size))
    return out


def build_callouts(plot: dict, material, collection, size, scale: float):
    """Leader lines (one mesh) and value labels floating above chosen points."""
    items = callout_geometry(plot, size, scale)
    if not items:
        return None
    oy = plot["position"][1]
    t = AXIS_THICKNESS
    boxes = [(x - t / 2, x + t / 2, z0, z1) for _, x, z0, z1, _ in items]
    verts, faces = box_mesh(boxes, oy - t / 2, oy + t / 2)

    pid = plot["id"]
    mesh = bpy.data.meshes.new(f"{pid}_callouts")
    mesh.from_pydata(verts, [], faces)
    mesh.update()
    mesh.materials.append(material)
    obj = bpy.data.objects.new(f"{pid}_callouts", mesh)
    collection.objects.link(obj)

    for i, (label, x, _, z1, text_size) in enumerate(items):
        build_text(f"{pid}_callout_{i}", label, text_size,
                   (x, oy, z1 + CALLOUT_GAP), material, collection,
                   "CENTER", "BOTTOM")
    return obj


def resolve_anchors(stage: dict, width: float, height: float) -> dict:
    """Give every plot a world position and size; place anchored popups.

    A popup is centred over its data point, its lower edge (axis labels
    included) `z_offset` above it, and floats `depth` in front of the plot.
    Returns {plot id: {"position", "size"}} for camera paths.
    """
    placed = {}
    for plot in stage["plots"]:
        scale = plot.get("scale", 1.0)
        size = (width * scale, height * scale)
        anchor = plot.get("anchor")
        if anchor:
            target = placed[anchor["plot"]]
            tw, th = target["size"]
            tx, ty, tz = target["position"]
            point_x = tx + (anchor["x"] - 0.5) * tw
            point_z = tz + (anchor["y"] - 0.5) * th
            popup_z = point_z + anchor["z_offset"] + LABEL_MARGIN[2] + size[1] / 2
            plot["position"] = [point_x, ty - anchor["depth"], popup_z]
            plot["anchor_point"] = (point_x, point_z)
        plot["size"] = size
        placed[plot["id"]] = {"position": plot["position"], "size": size}
    return placed


def build_leader(plot: dict, material, collection):
    """A thin vertical line from the anchored data point up to its popup."""
    anchor = plot.get("anchor")
    if not anchor or not anchor.get("leader"):
        return None
    point_x, point_z = plot["anchor_point"]
    oy = plot["position"][1]
    top = plot["position"][2] - plot["size"][1] / 2 - LABEL_MARGIN[2]
    t = AXIS_THICKNESS
    verts, faces = box_mesh(
        [(point_x - t / 2, point_x + t / 2, point_z + POINT_RADIUS, top)],
        oy - t / 2, oy + t / 2,
    )
    mesh = bpy.data.meshes.new(f"{plot['id']}_leader")
    mesh.from_pydata(verts, [], faces)
    mesh.update()
    mesh.materials.append(material)
    obj = bpy.data.objects.new(f"{plot['id']}_leader", mesh)
    collection.objects.link(obj)
    return obj


def build_stage(
    stage: dict, base_dir, point_material, axis_material, aspect: float,
    callout_scale: float = 1.0,
):
    """Build all plots and return the stage bounds used to frame the camera."""
    scene_collection = bpy.context.scene.collection
    data_root = get_collection("Data_Geometry", scene_collection)
    axes_root = get_collection("Axes_Typography", scene_collection)

    full_width = PLOT_WIDTH
    full_height = PLOT_WIDTH / aspect
    placed = resolve_anchors(stage, full_width, full_height)
    xs, zs = [], []
    morphs = []
    focus_boxes = []

    for plot in stage["plots"]:
        width, height = plot["size"]
        data_collection = get_collection(f"Data_Geometry/{plot['id']}", data_root)
        axes_collection = get_collection(f"Axes_Typography/{plot['id']}", axes_root)
        for layer in plot["layers"]:
            build_point_layer(
                layer, plot, base_dir, point_material, data_collection,
                (width, height), morphs, focus_boxes,
            )
        callouts = callout_geometry(plot, (width, height), callout_scale)
        panel_top = plot["position"][2] + height / 2
        reach = max(
            (z1 + CALLOUT_GAP + text_size * 1.2 for _, _, _, z1, text_size in callouts),
            default=panel_top,
        )
        clearance = max(0.0, reach - panel_top - 0.05)
        build_axes(
            plot, axis_material, axes_collection, (width, height), clearance
        )
        build_legend(
            plot, point_material, axis_material, axes_collection, (width, height)
        )
        build_callouts(
            plot, axis_material, axes_collection, (width, height), callout_scale
        )
        build_leader(plot, axis_material, axes_collection)
        px, _, pz = plot["position"]
        left, right, bottom, top = LABEL_MARGIN
        right += legend_extent(plot.get("legend"))
        xs += [px - width / 2 - left, px + width / 2 + right]
        zs += [pz - height / 2 - bottom, pz + height / 2 + top + clearance]
        # Keep callouts inside the frame.
        for label, x, _, z1, text_size in callouts:
            half = text_size * 0.3 * len(label)
            xs += [x - half, x + half]

    y = stage["plots"][0]["position"][1]
    focus = None
    if focus_boxes:
        boxes = [box for box, _ in focus_boxes]
        min_x = min(b[0] for b in boxes)
        max_x = max(b[1] for b in boxes)
        min_z = min(b[2] for b in boxes)
        max_z = max(b[3] for b in boxes)
        focus = {
            "center": ((min_x + max_x) / 2, focus_boxes[0][1], (min_z + max_z) / 2),
            "radius": math.hypot(max_x - min_x, max_z - min_z) / 2,
        }
    return {
        "center": ((min(xs) + max(xs)) / 2, y, (min(zs) + max(zs)) / 2),
        "width": max(xs) - min(xs),
        "height": max(zs) - min(zs),
        "morphs": morphs,
        "focus": focus,
        "plots": placed,
    }
