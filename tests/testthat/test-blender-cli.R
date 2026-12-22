test_that("parse_blender_version() reads the --version banner", {
  expect_equal(
    parse_blender_version("Blender 5.2.1\n\tbuild date: 2026"),
    numeric_version("5.2.1")
  )
  expect_equal(parse_blender_version("Blender 5.0"), numeric_version("5.0"))
  expect_null(parse_blender_version("not blender"))
})

test_that("check_blender_version() warns for old versions only", {
  expect_warning(check_blender_version(numeric_version("4.2.0")), "older")
  expect_no_warning(check_blender_version(numeric_version("5.0.0")))
})

test_that("find_blender() honours the ggblender.blender_path option", {
  exe <- withr::local_tempfile(fileext = ".exe")
  file.create(exe)
  withr::local_options(ggblender.blender_path = exe)
  expect_equal(find_blender(), normalizePath(exe))
  expect_true(has_blender())
})

test_that("find_blender() returns NA when nothing is configured", {
  withr::local_options(ggblender.blender_path = NULL)
  withr::local_envvar(GGBLENDER_BLENDER_PATH = "", BLENDER_PATH = "", PATH = "")
  local_mocked_bindings(standard_blender_paths = function() character())
  expect_true(is.na(find_blender()))
  expect_false(has_blender())
})

test_that("missing Blender gives an actionable error", {
  expect_error(check_blender_path(NA_character_), "not found")
  expect_error(check_blender_path("nope/blender"), "not found")
})

test_that("steam_blender_paths() reads extra libraries from libraryfolders.vdf", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "steamapps"))
  writeLines(
    c('"libraryfolders"', "{", '"0"', "{", '\t"path"\t\t"D:\\\\SteamLibrary"', "}", "}"),
    file.path(root, "steamapps", "libraryfolders.vdf")
  )
  local_mocked_bindings(steam_roots = function() c(root, "D:/SteamLibrary"))
  paths <- steam_blender_paths()
  expect_true(all(grepl("steamapps/common/Blender/", paths, fixed = TRUE)))
  expect_length(paths, 2)

  vdf_paths <- unlist(regmatches(
    readLines(file.path(root, "steamapps", "libraryfolders.vdf")),
    regexec('^\\s*"path"\\s+"(.*)"\\s*$', readLines(file.path(root, "steamapps", "libraryfolders.vdf")))
  ))
  expect_equal(gsub("\\\\\\\\", "/", vdf_paths[2]), "D:/SteamLibrary")
})

test_that("find_blender() falls back to Steam locations", {
  exe <- withr::local_tempfile(fileext = ".exe")
  file.create(exe)
  withr::local_options(ggblender.blender_path = NULL)
  withr::local_envvar(GGBLENDER_BLENDER_PATH = "", BLENDER_PATH = "", PATH = "")
  local_mocked_bindings(standard_blender_paths = function() exe)
  expect_equal(find_blender(), normalizePath(exe))
})

test_that("blender_args() builds the headless command", {
  expect_equal(
    blender_args("main.py", "scene.json"),
    c("--background", "--factory-startup", "--python", "main.py", "--", "scene.json")
  )
})

test_that("render_blender() fails clearly without Blender", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  expect_error(render_blender(p, blender_path = NA_character_), "not found")
})

test_that("render_blender() renders a still", {
  skip_if_not(has_blender())
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- withr::local_tempfile(fileext = ".png")
  render_blender(p, output = out, preview = TRUE)
  expect_true(file.exists(out))
})

test_that("render_blender() renders spotlight and callouts", {
  skip_if_not(has_blender())
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    focus_subset(cyl == 8) +
    callout_point(mpg == max(mpg))
  out <- withr::local_tempfile(fileext = ".png")
  render_blender(gg_story(p) + direct_forensic(), output = out, preview = TRUE)
  expect_true(file.exists(out))
})

test_that("render_blender() renders a popup chart and a followed path", {
  skip_if_not(has_blender())
  map <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  popup <- ggplot2::ggplot(mtcars, ggplot2::aes(hp, qsec)) + ggplot2::geom_point()
  stage <- blender_stage(plot_entity(map, id = "map")) |>
    add_plot(plot_entity(popup, id = "popup"), anchor = anchor_data("map", 3, 20))
  story <- gg_story(stage) +
    beat_show(duration = 0.5, camera = camera_follow_path("map", c(2, 4), c(30, 15))) +
    beat_show(duration = 0.5, camera = camera_orbit(30))
  out <- withr::local_tempfile(fileext = ".mp4")
  render_blender(story, output = out, format = "mp4", preview = TRUE)
  expect_true(file.exists(out))
})
