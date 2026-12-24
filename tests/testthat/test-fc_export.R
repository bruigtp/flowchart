
test_that("errors without draw parameters", {
  fc <- as_fc(N = 10)
  expect_snapshot(fc_export(fc, "test.png"), error = TRUE)
})

test_that("errors with invalid format", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test.invalid"), error = TRUE)
})

test_that("errors when format doesn't match extension", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test.png", format = "pdf"), error = TRUE)
})

test_that("errors with no extension and no format", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test"), error = TRUE)
})

test_that("errors with invalid vector format units", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test.pdf", units = "px"), error = TRUE)
})

test_that("errors with invalid bitmap format units", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test.png", units = "invalid"), error = TRUE)
})

test_that("warns about default dimensions for vector formats", {
  fc <- as_fc(N = 10) |> fc_draw()
  expect_snapshot(fc_export(fc, "test.pdf", units = "cm"))
})

test_that("warns about default dimensions for bitmap formats", {
  fc <- as_fc(N = 10) |> fc_draw()
  withr::local_dir(withr::local_tempdir())
  expect_snapshot(fc_export(fc, "test.png", units = "in"))
})

test_that("default dimensions do not depend on units", {
  fc <- as_fc(N = 10) |> fc_draw()
  png <- withr::local_tempfile(fileext = ".png")
  svg <- withr::local_tempfile(fileext = ".svg")

  for (units in c("cm", "mm", "in")) {
    suppressWarnings(suppressMessages(fc_export(fc, png, units = units)))
    # The fifth and sixth integer of a PNG file are its width and height
    size <- readBin(png, "integer", n = 6, endian = "big")[5:6]
    expect_equal(size, c(600, 600), info = units)

    suppressWarnings(suppressMessages(fc_export(fc, svg, units = units)))
    # 6 inches are 432 points
    expect_match(readLines(svg, 2)[2], "viewBox=\"0 0 432 432\"", info = units)
  }
})

test_that("adds extension when format specified without one", {
  fc <- as_fc(N = 10) |> fc_draw()
  tempdir <- tempdir()
  filename <- file.path(tempdir, "test")
  expect_no_error(fc_export(fc, filename, format = "png"))
  expect_true(file.exists(file.path(tempdir, "test.png")))
})

test_that("uses path when specified", {
  fc <- as_fc(N = 10) |> fc_draw()
  tempdir <- tempdir()
  expect_no_error(fc_export(fc, "test.png", path = tempdir))
  expect_true(file.exists(file.path(tempdir, "test.png")))
})
