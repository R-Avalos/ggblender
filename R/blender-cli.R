min_blender_version <- "5.0.0"

#' Locate the Blender executable
#'
#' Looks, in order, at `options(ggblender.blender_path)`, the
#' `GGBLENDER_BLENDER_PATH` and `BLENDER_PATH` environment variables, `blender`
#' on the `PATH`, and standard install locations for the current OS, including
#' Steam libraries (read from Steam's `libraryfolders.vdf`).
#'
#' @return A path to the executable, or `NA_character_` if none is found.
#' @export
#' @examples
#' find_blender()
find_blender <- function() {
  candidates <- c(
    getOption("ggblender.blender_path"),
    Sys.getenv("GGBLENDER_BLENDER_PATH"),
    Sys.getenv("BLENDER_PATH"),
    unname(Sys.which("blender")),
    standard_blender_paths()
  )
  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  found <- candidates[file.exists(candidates) & !dir.exists(candidates)]
  if (length(found) == 0L) NA_character_ else normalizePath(found[1], mustWork = FALSE)
}

standard_blender_paths <- function() {
  sysname <- Sys.info()[["sysname"]]
  if (sysname == "Windows") {
    roots <- c(Sys.getenv("ProgramFiles"), Sys.getenv("ProgramFiles(x86)"))
    roots <- roots[nzchar(roots)]
    paths <- Sys.glob(file.path(roots, "Blender Foundation", "Blender *", "blender.exe"))
    c(rev(sort(paths)), steam_blender_paths())
  } else if (sysname == "Darwin") {
    c("/Applications/Blender.app/Contents/MacOS/Blender", steam_blender_paths())
  } else {
    c("/usr/bin/blender", "/usr/local/bin/blender", "/snap/bin/blender", steam_blender_paths())
  }
}

steam_roots <- function() {
  sysname <- Sys.info()[["sysname"]]
  home <- path.expand("~")
  default <- switch(
    sysname,
    Windows = c(
      file.path(Sys.getenv("ProgramFiles(x86)"), "Steam"),
      file.path(Sys.getenv("ProgramFiles"), "Steam")
    ),
    Darwin = file.path(home, "Library", "Application Support", "Steam"),
    c(file.path(home, ".local", "share", "Steam"), file.path(home, ".steam", "steam"))
  )
  default <- default[dir.exists(default)]

  # Additional library folders (e.g. other drives) are listed in a VDF file.
  libraries <- unlist(lapply(default, function(root) {
    vdf <- file.path(root, "steamapps", "libraryfolders.vdf")
    if (!file.exists(vdf)) {
      return(character())
    }
    lines <- readLines(vdf, warn = FALSE)
    paths <- regmatches(lines, regexec('^\\s*"path"\\s+"(.*)"\\s*$', lines))
    paths <- vapply(paths, function(m) if (length(m) == 2L) m[2] else NA_character_, character(1))
    gsub("\\\\\\\\", "/", paths[!is.na(paths)])
  }))
  unique(c(default, libraries))
}

steam_blender_paths <- function() {
  exe <- switch(
    Sys.info()[["sysname"]],
    Windows = "blender.exe",
    Darwin = file.path("Blender.app", "Contents", "MacOS", "Blender"),
    "blender"
  )
  file.path(steam_roots(), "steamapps", "common", "Blender", exe)
}

#' Is Blender available?
#'
#' @return `TRUE` if [find_blender()] locates an executable, otherwise `FALSE`.
#' @export
#' @examples
#' has_blender()
has_blender <- function() {
  !is.na(find_blender())
}

parse_blender_version <- function(text) {
  match <- regmatches(text, regexpr("Blender [0-9]+\\.[0-9]+(\\.[0-9]+)?", text))
  if (length(match) == 0L) {
    return(NULL)
  }
  parts <- sub("^Blender ", "", match)
  numeric_version(parts)
}

#' Get the installed Blender version
#'
#' @param blender_path Path to the Blender executable; found automatically by
#'   default.
#' @return A [numeric_version()].
#' @export
#' @examplesIf has_blender()
#' blender_version()
blender_version <- function(blender_path = find_blender()) {
  check_blender_path(blender_path)
  res <- processx::run(blender_path, "--version", error_on_status = FALSE, timeout = 60)
  version <- parse_blender_version(res$stdout)
  if (is.null(version)) {
    cli::cli_abort("Could not determine the Blender version from {.path {blender_path}}.")
  }
  version
}

check_blender_path <- function(blender_path) {
  if (is.null(blender_path) || is.na(blender_path)) {
    cli::cli_abort(c(
      "Blender was not found.",
      "i" = "Install Blender {min_blender_version}+ and set {.code options(ggblender.blender_path = \"<path>\")} or the {.envvar GGBLENDER_BLENDER_PATH} environment variable."
    ))
  }
  if (!file.exists(blender_path)) {
    cli::cli_abort("Blender executable not found at {.path {blender_path}}.")
  }
  invisible(blender_path)
}

check_blender_version <- function(version) {
  if (version < numeric_version(min_blender_version)) {
    cli::cli_warn(c(
      "Blender {version} is older than the supported minimum {min_blender_version}.",
      "i" = "Rendering may fail; please upgrade Blender."
    ))
  }
  invisible(version)
}

blender_script <- function() {
  path <- system.file("blender", "main.py", package = "ggblender")
  if (!nzchar(path)) {
    cli::cli_abort("The bundled Blender script {.file inst/blender/main.py} was not found.")
  }
  path
}

blender_args <- function(script, scene_path) {
  c("--background", "--factory-startup", "--python", script, "--", scene_path)
}

#' Render a ggplot or story with Blender
#'
#' Compiles the input to `scene.json` and runs Blender headlessly. A bare
#' ggplot is wrapped in a default stage, story board, direction, and theme.
#' Build richer stories with [gg_story()].
#'
#' @inheritParams compile_scene
#' @param output Output file path. The extension is set from `format`.
#' @param format `"png"` for a still, or `"mp4"` for an animation.
#' @param preview If `TRUE`, use a fast low-sample EEVEE render instead of
#'   Cycles.
#' @param save_blend If `TRUE`, also save a `.blend` file next to the output.
#' @param blender_path Path to the Blender executable; found automatically by
#'   default.
#' @param timeout Maximum seconds to wait for Blender.
#' @return The output path, invisibly.
#' @export
#' @examplesIf has_blender()
#' p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
#' render_blender(p, preview = TRUE)
render_blender <- function(
  x,
  storyboard = NULL,
  theme = NULL,
  direction = NULL,
  output = "ggblender.png",
  format = c("png", "mp4"),
  preview = FALSE,
  save_blend = FALSE,
  blender_path = find_blender(),
  timeout = 3600
) {
  format <- rlang::arg_match(format)
  check_blender_path(blender_path)
  check_blender_version(blender_version(blender_path))

  output <- normalizePath(
    paste0(tools::file_path_sans_ext(output), ".", format),
    winslash = "/",
    mustWork = FALSE
  )
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)

  work_dir <- tempfile("ggblender")
  dir.create(work_dir, recursive = TRUE)
  on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

  scene <- compile_scene(
    x,
    storyboard = storyboard,
    theme = theme,
    direction = direction,
    dir = work_dir
  )
  scene$render <- list(
    output = output,
    format = format,
    preview = isTRUE(preview),
    save_blend = isTRUE(save_blend)
  )
  scene_path <- write_scene_json(scene, work_dir)

  res <- processx::run(
    blender_path,
    blender_args(blender_script(), scene_path),
    error_on_status = FALSE,
    timeout = timeout
  )
  if (res$status != 0L || !file.exists(output)) {
    cli::cli_abort(c(
      "Blender failed to render the scene (exit status {res$status}).",
      "x" = "{utils::tail(strsplit(trimws(res$stderr), '\n')[[1]], 5)}"
    ))
  }

  cli::cli_inform(c("v" = "Rendered {.file {output}}"))
  invisible(output)
}
