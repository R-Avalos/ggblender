"""Beat timeline: frame range, camera moves, note markers, and narration audio."""

import math

import bpy

PUSH_IN_AMOUNT = 0.2
ORBIT_SWEEP = 20.0  # degrees, total arc


def beat_frames(beat: dict, fps: float) -> int:
    return max(1, round(beat["duration"] * fps))


def keyframe_states(morphs, frame: int, state: int) -> None:
    """Key every morph layer's State input; layers with fewer states clamp.

    Blender's default Bezier easing gives each morph a soft start and finish.
    """
    for morph in morphs:
        obj = morph["object"]
        value = float(min(state, morph["state_count"]) - 1)
        obj.modifiers[morph["modifier"]].properties.inputs[morph["socket_id"]]["value"] = value
        obj.keyframe_insert(data_path=morph["data_path"], frame=frame)


def register_morph_refresh(morphs) -> None:
    """Re-evaluate morph geometry on every frame change.

    Animated Geometry Nodes inputs update the value but do not always tag the
    modifier for re-evaluation, which would freeze the morph at state 1.
    """
    objects = [morph["object"] for morph in morphs]

    def refresh(scene, depsgraph=None):
        for obj in objects:
            obj.update_tag()

    refresh.ggblender_morph = True
    handlers = bpy.app.handlers.frame_change_post
    handlers[:] = [h for h in handlers if not getattr(h, "ggblender_morph", False)]
    handlers.append(refresh)


def follow_waypoints(options: dict, plots: dict):
    """World (x, y, z) waypoints of a follow_path move over its plot."""
    plot = plots[options["plot"]]
    width, height = plot["size"]
    ox, oy, oz = plot["position"]
    return [
        (ox + (x - 0.5) * width, oy, oz + (y - 0.5) * height)
        for x, y in zip(options["x"], options["y"])
    ]


def path_fractions(points) -> list:
    """Each waypoint's share of the path length, so the camera moves evenly."""
    lengths = [math.dist(a, b) for a, b in zip(points, points[1:])]
    total = sum(lengths)
    if total <= 0:
        return [i / (len(points) - 1) for i in range(len(points))]
    fractions, run = [0.0], 0.0
    for length in lengths:
        run += length
        fractions.append(run / total)
    return fractions


def key_camera(rig: dict, frame: int, center, rotation: float, distance: float) -> None:
    """Key the pivot position/yaw and the camera distance (and its focus)."""
    camera, pivot = rig["camera"], rig["pivot"]
    pivot.location = center
    pivot.keyframe_insert("location", frame=frame)
    pivot.rotation_euler.z = rig["yaw"] + rotation
    pivot.keyframe_insert("rotation_euler", index=2, frame=frame)
    camera.location.y = -distance
    camera.keyframe_insert("location", index=1, frame=frame)
    camera.data.dof.focus_distance = distance
    camera.data.keyframe_insert("dof.focus_distance", frame=frame)


def apply_camera(rig: dict, beat: dict, start: int, end: int, plots: dict) -> None:
    """Key one beat's camera move. Every move is a gentle glide: orbits are
    capped in R, and a followed path never rotates the camera."""
    distance = rig["distance"]
    center = rig["center"]
    move = beat["camera"]
    options = beat.get("camera_options") or {}

    if move == "follow_path":
        points = follow_waypoints(options, plots)
        zoomed = distance / options["zoom"]
        span = end - start
        for point, fraction in zip(points, path_fractions(points)):
            key_camera(rig, start + round(fraction * span), point, 0.0, zoomed)
        return

    start_distance = end_distance = distance
    start_rot = end_rot = 0.0
    if move == "push_in":
        end_distance = distance * (1.0 - options.get("amount", PUSH_IN_AMOUNT))
    elif move == "orbit":
        sweep = math.radians(options.get("sweep", ORBIT_SWEEP))
        start_rot, end_rot = -sweep / 2, sweep / 2
    key_camera(rig, start, center, start_rot, start_distance)
    key_camera(rig, end, center, end_rot, end_distance)


def add_narration(scene, narration: dict, start: int, fps: float) -> None:
    """Place a beat's trimmed narration audio on the sequencer.

    The audio starts `offset` seconds into the beat. Trimming is non-destructive
    (strip offsets), so the source file is never touched.
    """
    if not narration.get("audio"):
        return
    editor = scene.sequence_editor or scene.sequence_editor_create()
    frame_start = start + round(narration["offset"] * fps)
    strip = editor.strips.new_sound(
        f"Narration_{start}", narration["audio"], channel=1, frame_start=frame_start
    )
    trim_start = round(narration["trim_start"] * fps)
    kept = max(1, round((narration["trim_end"] - narration["trim_start"]) * fps))
    strip.frame_offset_start = min(trim_start, strip.frame_duration - 1)
    strip.frame_offset_end = max(0, strip.frame_duration - strip.frame_offset_start - kept)
    # Moving the start offset shifts the strip; pin it back to the beat.
    strip.frame_start = frame_start - strip.frame_offset_start


def apply(scene, storyboard: dict, rig: dict, morphs=None, plots=None) -> None:
    morphs = morphs or []
    plots = plots or {}
    fps = storyboard["fps"]

    scene.render.fps = max(1, round(fps))
    scene.frame_start = 1

    frame = 1
    for beat in storyboard["beats"]:
        start = frame
        end = frame + beat_frames(beat, fps) - 1
        apply_camera(rig, beat, start, end, plots)

        # A morph ramps over the beat's last frames and lands on the next
        # beat's state at its first frame; a cut holds until the end.
        hold_end = end
        if beat["transition"] == "morph":
            hold_end = max(start, end - beat_frames(
                {"duration": beat["transition_duration"]}, fps
            ) + 1)
        keyframe_states(morphs, start, beat["state"])
        if hold_end > start:
            keyframe_states(morphs, hold_end, beat["state"])

        if beat["note"]:
            scene.timeline_markers.new(beat["note"], frame=start)
        if beat.get("narration"):
            add_narration(scene, beat["narration"], start, fps)
        frame = end + 1

    scene.frame_end = max(1, frame - 1)
    if morphs:
        register_morph_refresh(morphs)
    scene.frame_set(scene.frame_start)
