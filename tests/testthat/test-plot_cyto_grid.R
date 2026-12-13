test_that("marker panels keep cells in the correct facet", {
  x <- data.frame(a = 1:8, b = 8:1, id = rep(c("A", "B"), each = 4))
  out <- plot_cyto_grid(x, list("a", "b"), facet = c(x = "id", y = "marker"),
                        return_plots = TRUE, limits_equal_across = c(x = "all", y = "neither"))
  expect_named(out, c("p_list", "p_grid"))
  expect_length(out$p_list, 4)
  expect_true(inherits(out$p_grid, "ggplot"))
  expect_identical(out$p_list[[2]]$data$V1, 8:5)
  expect_identical(out$p_list[[3]]$data$V1, 5:8)
  expect_error(plot_cyto_grid(x, "bad"), "markers")
})

test_that("bivariate panels can be returned without assembling a grid", {
  skip_if_not_installed("hexbin")
  x <- data.frame(a = 1:10, b = 10:1, c = 101:110)
  out <- plot_cyto_grid(x, list(c("a", "b"), c("c", "b")),
                        return_plots = TRUE, return_grid = FALSE)
  expect_named(out, "p_list")
  limits <- lapply(out$p_list, function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x.range)
  expect_equal(limits[[1]], limits[[2]])
})

test_that("a missing facet combination leaves its panel empty", {
  x <- data.frame(a = 1:3, site = c("A","A","B"), visit = c(1,2,1))
  plots <- plot_cyto_grid(x, "a", facet = c(x = "site", y = "visit"),
                          limits_equal_across = c(x = "neither", y = "neither"),
                          return_plots = TRUE, return_grid = FALSE)
  expect_null(plots$p_list[[4]])
  expect_equal(sum(vapply(plots$p_list[1:3], function(p) nrow(p$data), integer(1))), 3)
})
