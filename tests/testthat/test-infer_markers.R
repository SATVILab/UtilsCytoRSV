test_that("inferred markers are a plain, editable vector in first-seen order", {
  x <- factor(c("HLA-DR+CD3-", "CD3+HLA-DR-"))
  expect_identical(infer_markers(x), c("HLA", "DR", "CD3"))
  expect_identical(infer_markers(c("IL-2~1~CD3~2~", "CD3~1~IL-2~2~"),
                                c("~1~", "~2~")), c("IL-2", "CD3"))
  expect_error(infer_markers("CD3+CD4"), "level")
  expect_error(infer_markers(NA_character_), "missing")
})

test_that("the corrected panel controls both retention and removal", {
  x <- data.frame(combo = c("HLA-DR+DR-CD3+", "DR-CD3-HLA-DR+", "HLA-DR-DR+CD3-"),
                  count = c(1, 2, 4))
  panel <- c("HLA-DR", "DR", "CD3")
  total <- function(...) sum_over_markers(x, cmbn = "combo", resp = "count",
                                           markers = panel, ...)
  y <- total(markers_to_keep = "DR")
  expect_identical(y, total(markers_to_sum = c("HLA-DR", "CD3")))
  expect_equal(y$count[match(c("DR-", "DR+"), y$combo)], c(3, 4))
  expect_equal(total()$count, 7)
  expect_error(total(markers_to_keep = "HLA"), "HLA")
  expect_error(total(markers_to_sum = "HLA"), "HLA")
  x$combo[1] <- "HLA-DR+DR-DR+"
  expect_error(total(markers_to_keep = "DR"), "DR")
})

test_that("a supplied panel must explain the complete label", {
  x <- data.frame(combo = "CD38+IL-2-", count = 1)
  keep <- function(panel) sum_over_markers(x, cmbn = "combo", resp = "count",
                                           markers_to_keep = "CD38", markers = panel)
  expect_error(keep("CD38"), "panel")
  expect_error(keep(c("CD38", "IL-2", "CD3")), "panel")
  expect_error(keep(c("CD38", "CD38")), "distinct")
  expect_identical(keep(c("CD38", "IL-2"))$combo, "CD38+")
})

test_that("inference checks every row before any markers are summed out", {
  x <- data.frame(combo = c("CD3+CD38-", "CD38-CD3+"), count = c(1, 2))
  expect_identical(infer_markers(x$combo), c("CD3", "CD38"))
  expect_equal(sum_over_markers(x, cmbn = "combo", resp = "count",
                                markers_to_sum = "CD38")$count, 3)
  for (bad in c("CD3+", "CD3+CD38-CD4+", "CD3+CD38-CD38-", "CD3+CD4-")) {
    x$combo[2] <- bad
    expect_error(infer_markers(x$combo), "panel")
    expect_error(sum_over_markers(x, cmbn = "combo", resp = "count",
                                  markers_to_keep = "CD3"), "panel")
    expect_error(sum_over_markers(x, cmbn = "combo", resp = "count"), "panel")
  }
})
