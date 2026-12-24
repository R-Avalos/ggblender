"""Studio rig: world, the theme's resolved lighting rig, and a pivoted camera."""

import math

import bpy
from mathutils import Vector

WORLDS = {
    "studio": ((0.85, 0.86, 0.9, 1.0), 1.0),
    "documentary": ((0.12, 0.1, 0.09, 1.0), 0.6),
    "watercolor": ((0.95, 0.93, 0.88, 1.0), 1.0),
    "neon_editorial": ((0.005, 0.005, 0.015, 1.0), 0.3),
    "glass": ((0.55, 0.62, 0.72, 1.0), 0.8),
}

# Beat-spotlight colour per mood; rig lights are tinted and balanced in R.
MOODS = {
    "neutral": ((1.0, 1.0, 1.0),),
    "warm": ((1.0, 0.85, 0.7),),
    "cool": ((0.75, 0.85, 1.0),),
    "dramatic": ((1.0, 0.95, 0.9),),
}

# Camera angle -> (elevation, yaw in degrees, extra framing margin).
ANGLES = {
    "front": (0.0, 0.0, 1.0),
    "isometric": (30.0, 20.0, 1.0),
    "high": (20.0, 0.0, 1.0),
}

SENSOR_WIDTH = 36.0
FRAMING_MARGIN = 1.2
SHAKE_LOCATION = 0.02
SHAKE_ROTATION = 0.004
# Share of key/fill light removed at full spotlight, and spot watts per unit
# of squared distance so brightness holds as the framing changes.
AMBIENT_DIM = 0.4
SPOT_WATTS = 40.0


def add_spotlight(collection, focus: dict, distance: float, strength: float, color):
    """A soft spot on the focused points, aimed from in front of the plot."""
    target = Vector(focus["center"])
    reach = distance * 0.9
    location = target + Vector((0.0, -reach, reach * 0.35))
    cone = 2 * math.atan(max(focus["radius"], 0.3) * 1.8 / reach)
    light = bpy.data.lights.new("Spotlight", "SPOT")
    light.color = color
    light.energy = SPOT_WATTS * reach**2 * strength
    light.spot_size = min(max(cone, math.radians(15)), math.radians(120))
    light.spot_blend = 0.9
    light.shadow_soft_size = 0.1
    obj = bpy.data.objects.new("Spotlight", light)
    obj.location = location
    obj.rotation_euler = (target - location).to_track_quat("-Z", "Y").to_euler()
    collection.objects.link(obj)
    return obj


def add_light(collection, name, kind, location, target, color, energy, size,
              cone=None, blend=None, softness=0.0):
    light = bpy.data.lights.new(name, kind)
    light.color = color
    light.energy = energy
    if kind == "AREA":
        light.size = size
    elif kind == "SPOT":
        light.spot_size = math.radians(min(max(cone or 45.0, 1.0), 175.0))
        light.spot_blend = blend if blend is not None else 0.5
        light.shadow_soft_size = size * softness
    obj = bpy.data.objects.new(name, light)
    obj.location = location
    direction = Vector(target) - Vector(location)
    obj.rotation_euler = direction.to_track_quat("-Z", "Y").to_euler()
    collection.objects.link(obj)
    return obj


def world_ambient(preset: str, lighting: dict):
    """The (colour, strength) of the world: the rig's ambient, else the preset's."""
    ambient = lighting.get("ambient")
    if ambient:
        return (*ambient["color"], 1.0), ambient["strength"]
    return WORLDS[preset]


def build_world(preset: str, lighting: dict):
    world = bpy.data.worlds.new("GG_World")
    if world.node_tree is None:
        world.use_nodes = True
    color, strength = world_ambient(preset, lighting)
    background = world.node_tree.nodes["Background"]
    background.inputs["Color"].default_value = color
    background.inputs["Strength"].default_value = strength
    bpy.context.scene.world = world


def apply_occlusion(scene, occlusion: dict, width: float) -> None:
    """Soft contact darkening: EEVEE's fast GI distance and Cycles' AO bounces."""
    if not occlusion["enabled"]:
        return
    distance = occlusion["distance"] * width
    if hasattr(scene.eevee, "fast_gi_distance"):
        scene.eevee.fast_gi_distance = distance
    if hasattr(scene.eevee, "gtao_distance"):
        scene.eevee.gtao_distance = distance
    scene.cycles.ao_bounces_render = 2
    scene.cycles.ao_bounces = 2


def add_rig_lights(collection, lighting: dict, center, width: float, ambient: float):
    """Place the resolved rig lights; offsets and sizes scale with plot width."""
    softness = lighting["shadow_softness"]
    for spec in lighting["lights"]:
        offset = Vector(spec["offset"]) * width
        size = spec["size"] * width
        add_light(
            collection, spec["name"], spec["kind"], center + offset, center,
            tuple(spec["color"]), spec["energy"] * width**2 * ambient, size,
            cone=spec.get("cone"), blend=spec.get("blend"),
            softness=softness,
        )


def add_shake(camera, amount: float, distance: float) -> None:
    """Handheld shake from summed sines, driven per frame (no keyframes)."""
    channels = (
        ("location", 0, SHAKE_LOCATION * distance, 0.37),
        ("location", 2, SHAKE_LOCATION * distance, 0.53),
        ("rotation_euler", 0, SHAKE_ROTATION, 0.61),
        ("rotation_euler", 2, SHAKE_ROTATION, 0.43),
    )
    for path, index, scale, speed in channels:
        # A driver replaces the channel value, so add the resting value back.
        base = getattr(camera, path)[index]
        driver = camera.driver_add(path, index).driver
        driver.type = "SCRIPTED"
        driver.expression = (
            f"{base} + {amount * scale} * (sin(frame * {speed}) "
            f"+ 0.5 * sin(frame * {speed * 2.3} + {index + 1}))"
        )


def build_rig(scene, theme: dict, direction: dict, layout: dict) -> dict:
    rig_collection = bpy.data.collections.new("Studio_Rig")
    scene.collection.children.link(rig_collection)
    build_world(theme["preset"], theme["lighting"])

    center = Vector(layout["center"])
    focal_length = direction["focal_length"]
    elevation, yaw, margin = ANGLES[direction["camera_angle"]]
    aspect = scene.render.resolution_x / scene.render.resolution_y
    need_w = layout["width"] * FRAMING_MARGIN * margin
    need_h = layout["height"] * FRAMING_MARGIN * margin
    # Blender fits the sensor to the longer image side.
    if aspect >= 1:
        fit = max(need_w, need_h * aspect)
    else:
        fit = max(need_h, need_w / aspect)
    distance = fit * focal_length / SENSOR_WIDTH
    pivot = bpy.data.objects.new("Camera_Pivot", None)
    pivot.location = center
    pivot.rotation_euler = (-math.radians(elevation), 0.0, math.radians(yaw))
    rig_collection.objects.link(pivot)

    camera_data = bpy.data.cameras.new("Camera")
    camera_data.lens = focal_length
    camera_data.sensor_width = SENSOR_WIDTH
    camera_data.dof.use_dof = bool(direction["depth_of_field"])
    camera_data.dof.focus_distance = distance
    camera_data.dof.aperture_fstop = direction["aperture"]
    camera = bpy.data.objects.new("Camera", camera_data)
    camera.parent = pivot
    camera.location = (0.0, -distance, 0.0)
    camera.rotation_euler = (math.pi / 2, 0.0, 0.0)
    rig_collection.objects.link(camera)
    scene.camera = camera
    if direction["camera_shake"] > 0:
        add_shake(camera, direction["camera_shake"], distance)

    lighting = theme["lighting"]
    focus = layout.get("focus")
    spotlight = direction["spotlight"] if focus else 0.0
    # Pull the general lighting back so the spotlight reads as contrast.
    ambient = 1.0 - AMBIENT_DIM * spotlight
    add_rig_lights(rig_collection, lighting, center, layout["width"], ambient)
    apply_occlusion(scene, lighting["ambient_occlusion"], layout["width"])
    if spotlight > 0:
        spot_color = MOODS[theme["lighting_mood"]][0]
        add_spotlight(rig_collection, focus, distance, spotlight, spot_color)

    return {
        "camera": camera,
        "pivot": pivot,
        "distance": distance,
        "yaw": math.radians(yaw),
        "center": tuple(center),
    }
