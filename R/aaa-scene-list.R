#' Serialize a scene object to a plain list
#'
#' Generic used by every ggblender scene class to produce a deterministic,
#' JSON-ready list for `scene.json`.
#'
#' @param x A ggblender scene object.
#' @param ... Additional arguments passed to methods.
#' @return A named list of plain R values.
#' @export
as_scene_list <- S7::new_generic("as_scene_list", "x")
