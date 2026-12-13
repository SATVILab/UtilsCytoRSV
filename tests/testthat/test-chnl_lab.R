test_that("chnl_lab works", {
  skip_if_not_installed("flowCore")
  suppressWarnings(data("GvHD", package = "flowCore"))
  skip_if_not_installed("flowWorkspace")
  cs <- flowWorkspace::flowSet_to_cytoset(GvHD)
  lab_vec <- chnl_lab(GvHD)

  expect_identical(
    lab_vec[[1]],
    c("FSC-Height")
  )
  expect_identical(
    names(lab_vec)[3],
    c("FL1-H")
  )
  lab_vec <- chnl_lab(GvHD[[1]])
  expect_identical(
    lab_vec[[1]],
    c("FSC-Height")
  )
  expect_identical(
    names(lab_vec)[3],
    c("FL1-H")
  )
})
test_that("get_chnl works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  chnl_vec <- get_chnl(GvHD)
  expect_identical(
    chnl_vec[[1]],
    "FSC-H"
  )
  testthat::expect_null(names(chnl_vec))
})


test_that("marker_lab works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  lab_vec <- marker_lab(GvHD)
  expect_identical(
    lab_vec[[1]],
    "FSC-H"
  )
  expect_identical(
    names(lab_vec)[3],
    "CD15 FITC"
  )
})

test_that("get_marker works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  marker_vec <- get_marker(GvHD)
  expect_identical(
    marker_vec[[1]],
    "FSC-Height"
  )
  testthat::expect_null(names(marker_vec))
})

test_that("chnl_lab works for cytoSets", {
  skip_if_not_installed("flowCore")
  suppressWarnings(data("GvHD", package = "flowCore"))
  skip_if_not_installed("flowWorkspace")
  GvHD <- flowWorkspace::flowSet_to_cytoset(GvHD)
  lab_vec <- chnl_lab(GvHD)

  expect_identical(
    lab_vec[[1]],
    c("FSC-Height")
  )
  expect_identical(
    names(lab_vec)[3],
    c("FL1-H")
  )
  lab_vec <- chnl_lab(GvHD[[1]])
  expect_identical(
    lab_vec[[1]],
    c("FSC-Height")
  )
  expect_identical(
    names(lab_vec)[3],
    c("FL1-H")
  )
})
test_that("get_chnl works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  chnl_vec <- get_chnl(GvHD)
  expect_identical(
    chnl_vec[[1]],
    "FSC-H"
  )
  testthat::expect_null(names(chnl_vec))
})


test_that("marker_lab works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  lab_vec <- marker_lab(GvHD)
  expect_identical(
    lab_vec[[1]],
    "FSC-H"
  )
  expect_identical(
    names(lab_vec)[3],
    "CD15 FITC"
  )
})

test_that("get_marker works", {
  skip_if_not_installed("flowCore")
  data("GvHD", package = "flowCore")
  marker_vec <- get_marker(GvHD)
  expect_identical(
    marker_vec[[1]],
    "FSC-Height"
  )
  testthat::expect_null(names(marker_vec))
})
