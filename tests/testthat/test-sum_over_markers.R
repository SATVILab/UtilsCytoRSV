test_that("sum_over_markers works", {
  data("data_count")
  data_test <- data_count[c(1:5, 60:64), ] |>
    calc_prop(
      den = "count_pop_den",
      num = "count_pop_num"
    ) |>
    dplyr::select(-c(count_pop_den, count_pop_num)) |>
    dplyr::arrange(SubjectID, VisitType, stim, cyt_combn)

  data_out <- sum_over_markers(
    .data = data_test,
    grp = c("SubjectID", "VisitType", "stim"),
    cmbn = "cyt_combn",
    markers_to_sum = c("IFNg", "IL2", "IL17"),
    levels = c("-", "+"),
    resp = "prop"
  )

  data_out <- sum_over_markers(
    .data = data_test,
    grp = c("SubjectID", "VisitType", "stim"),
    cmbn = "cyt_combn",
    markers_to_sum = NULL,
    levels = c("-", "+"),
    resp = "prop"
  )

  expect_identical(
    setNames(data_out$cyt_combn, NULL),
    rep("", 4)
  )
  expect_equal(
    signif(setNames(data_out$prop, NULL), 6),
    c(0.999889, 0.998894, 0.999691, 0.999273)
  )

  data_out <- sum_over_markers(
    .data = data_test |> dplyr::mutate(prop2 = 1:10 / 1e3),
    grp = c("SubjectID", "VisitType", "stim"),
    cmbn = "cyt_combn",
    markers_to_sum = NULL,
    levels = c("-", "+"),
    resp = c("prop", "prop2")
  )

  expect_identical(
    setNames(data_out$cyt_combn, NULL),
    rep("", 4)
  )
  expect_equal(
    signif(setNames(data_out$prop, NULL), 6),
    c(0.999889, 0.998894, 0.999691, 0.999273)
  )
  expect_equal(
    signif(setNames(data_out$prop2, NULL), 6),
    c(0.021, 0.007, 0.008, 0.019)
  )
})

test_that("keeping a subset agrees with summing out the other cytokines", {
  total <- function(...) sum_over_markers(
    data_count, grp = c("SubjectID", "VisitType", "stim"),
    cmbn = "cyt_combn", resp = "count_pop_num", ...
  )
  markers <- c("IFNg", "IL2", "TNF", "IL17")
  for (size in 1:3) {
    for (keep in combn(markers, size, simplify = FALSE)) {
      expect_identical(total(markers_to_keep = keep),
                       total(markers_to_sum = setdiff(markers, keep)))
    }
  }
  expected <- total(markers_to_keep = "TNF")
  expect_equal(total(markers_to_sum = c("IFNg", "IL2", "IL17"),
                     markers_to_keep = "IL2"), expected)
})

test_that("keeping markers groups exact names in the requested order", {
  x <- data.frame(id = c(1, 1, 1, 2), n = 1:4, other = c(1, 3, NA, 5),
                  combo = factor(c("CD38+CD3-A+", "A-CD3-CD38+",
                                   "CD38+CD3+A+", "CD38-CD3-A+")))
  out <- sum_over_markers(x, "id", "combo", markers_to_keep = c("CD3", "CD38"),
                          resp = c("n", "other"))
  expect_equal(nrow(out), 3L)
  expect_equal(out$n[out$combo == "CD3-CD38+"], 3)
  expect_equal(out$other[out$combo == "CD3-CD38+"], 4)
  expect_true(is.na(out$other[out$combo == "CD3+CD38+"]))
  expect_equal(out$n[out$id == 2], 4L)
})

test_that("marker names and custom expression levels are literal", {
  x <- data.frame(combo = c("A.1~1~B~2~", "B~1~A.1~1~"), n = 1:2)
  out <- sum_over_markers(x, cmbn = "combo", levels = c("~1~", "~2~"),
                          markers_to_keep = "A.1", resp = "n")
  expect_equal(out$combo, "A.1~1~")
  expect_equal(out$n, 3)
})

test_that("missing and repeated markers cannot silently pool responses", {
  keep <- function(label) sum_over_markers(data.frame(combo = label, n = 1),
    cmbn = "combo", markers_to_keep = "CD3", resp = "n")
  expect_error(keep(c("CD3+", "CD38+")), "CD3")
  expect_error(keep("XCD3+"), "CD3")
  expect_error(keep("CD3+CD3-"), "CD3")
  expect_error(keep(NA_character_), "missing")
})

test_that("punctuation in requested marker names is matched literally", {
  markers <- c("HLA-DR", "IL-2", "CD3(PE)", "A+B", "CD3.1", "A[1]", "A/B", "A*B", "A|B")
  for (m in markers) {
    x <- data.frame(combo = paste0("CD38", c("+", "-", "+"), m, c("+", "+", "-")),
                    n = c(1, 2, 4))
    result <- sum_over_markers(x, cmbn = "combo", markers_to_keep = m, resp = "n")
    expect_equal(result$n[match(paste0(m, c("+", "-")), result$combo)], c(3, 4))
  }
  expect_error(select_markers("CD3X1+", c("+", "-"), keep = "CD3.1"), "exactly once")
})

test_that("distinct level indicators separate HLA-DR from DR", {
  x <- data.frame(combo = c("HLA-DR~1~DR~2~", "DR~2~HLA-DR~2~"), n = 1:2)
  out <- sum_over_markers(x, cmbn = "combo", levels = c("~1~", "~2~"),
                          markers_to_keep = "DR", resp = "n")
  expect_equal(out$combo, "DR~2~")
  expect_equal(out$n, 3)
  expect_error(select_markers("HLA-DR~1~", c("~1~", "~2~"), keep = "DR"), "exactly once")
})
