test_that("one control is required and source columns survive", {
  x <- data.frame(pid = 1, stim = c("U","U"), val = 1:2, resp_uns = 100)
  subtract <- function(x) subtract_background(x, "pid", "stim", "val", "U")
  expect_error(subtract(x), "exactly")
  x$stim[2] <- "S"
  expect_equal(subtract(x)$resp_uns, 100)
  expect_equal(subtract(x)$val, 1)
  expect_error(subtract(x[2, ]), "exactly")
  expect_error(sum_over_markers(x, cmbn = "stim", markers_to_keep = "U", resp = "val"), "unsupported")
})

test_that("proportions preserve plain data frames and warning preferences", {
  x <- data.frame(n = 2, d = 1)
  expect_silent(p <- calc_prop(x, "d", "n", remove_counts = TRUE, warn = FALSE))
  expect_identical(p, data.frame(prop = 2))
  expect_equal(.plot_cyto_prep_plot_tbl_exc_min(TRUE, data.frame(V1=0:2,V2=0:2), 2)$V1, 1:2)
})

test_that("combination counts partition each stimulation", {
  x <- data_count
  expect_equal(nrow(x), 64)
  expect_false(anyNA(x))
  expect_false(anyDuplicated(x[c("SubjectID","VisitType","stim","cyt_combn")]) > 0)
  expect_true(with(x, all(ave(count_pop_num, SubjectID, VisitType, stim, FUN=sum) == count_pop_den)))
})
