test_that("animation export preserves faceted frames and playback", {
  skip_if_not(capabilities("cairo"))
  skip_if_not_installed("gifski")

  provinces <- NLD_prov[1:6, ]
  provinces$frame_id <- rep(1:3, each = 2)
  provinces$panel_id <- rep(c("A", "B"), 3)
  map <- tm_shape(provinces) +
    tm_polygons(fill = "name", fill.legend = tm_legend_hide()) +
    tm_title("Provinces") +
    tm_animate_fast("frame_id", by = "panel_id", fps = 10, play = "pingpong")

  d <- tempfile()
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))

  grDevices::png(
    file.path(d, "plot%03d.png"),
    width = 480,
    height = 320,
    res = 96,
    type = "cairo-png"
  )
  tryCatch(
    print(map + tm_options(animate_disable = TRUE)),
    finally = grDevices::dev.off()
  )
  reference <- unname(tools::md5sum(list.files(d, full.names = TRUE)))
  expect_length(reference, 3)
  expect_length(unique(reference), 3)

  actual <- NULL
  local_mocked_bindings(create_animation = function(files, fps, loop, ...) {
    actual <<- list(
      files = files,
      hashes = unname(tools::md5sum(files)),
      fps = fps,
      loop = loop
    )
  })
  tmap_animation(
    map,
    file.path(d, "output.gif"),
    width = 480,
    height = 320,
    dpi = 96
  )

  expect_identical(actual$hashes, c(reference, rev(reference)))
  expect_equal(actual$fps, 10)
  expect_true(actual$loop)
  expect_false(dir.exists(dirname(actual$files[1])))
})

test_that("animation export cleans up after a frame drawing error", {
  skip_if_not(capabilities("cairo"))
  skip_if_not_installed("gifski")

  map <- tm_shape(NLD_prov[1:3, ]) + tm_polygons() + tm_animate("name")
  frame_dirs <- function() {
    list.files(tempdir(), "^tmap_plots", full.names = TRUE)
  }
  before <- frame_dirs()
  device <- grDevices::dev.cur()
  draw <- tmapGridDraw
  written <- NULL
  local_mocked_bindings(tmapGridDraw = function(gt) {
    written <<- list.files(setdiff(frame_dirs(), before))
    if (length(written)) {
      stop("Frame drawing failed")
    }
    draw(gt)
  })

  expect_error(
    tmap_animation(map, tempfile(fileext = ".gif"), width = 480, height = 320),
    "Frame drawing failed"
  )
  expect_identical(written, "plot001.png")
  expect_identical(frame_dirs(), before)
  expect_identical(grDevices::dev.cur(), device)
})

test_that("animation frames stay in numeric order past 999", {
  d <- tempfile()
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  files <- c("plot002.png", "plot999.png", "plot1000.png", "plot1001.png")
  file.create(file.path(d, c(rev(files), "other.png")))
  expect_identical(basename(animation_frame_files(d)), files)
})
