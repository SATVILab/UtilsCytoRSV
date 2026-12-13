#' @title Plot cytometry data ggplot2::facet_grid-style
#'
#' @inheritParams plot_cyto
#' @param facet named character vector. If not provided, then will facet column-wise
#' across each element of \code{marker}. If provided, then may have names \code{'x'} and
#' \code{'y'}, which means that the corresponding element specifies the
#' variable that is held constant along the x- and y-axes respectively.
#' For example, if \code{facet = c('x' = 'subjectid', y = 'visittype')},
#' then each row will correspond to one subject and each column will
#' correspond to one visittype.
#' A special option is to set an element of \code{facet} to \code{'marker'}. This
#' means, in a sense, the opposite to before: now all elements in \code{marker} (which
#' must now be a list) are the values that are plotted along a given axis. For example,
#' if \code{facet = c('x' = 'sampleid', y = 'marker')}, then each row will
#' correspond to a particular value of 'sampleid' and each column will
#' correspond to a particular element of \code{marker}. In that case, if
#' \code{marker = list(c('v1', 'v2'), c('v3', 'v4')}, then the first
#' column will be plots of the variable \code{'V2'} against the variable \code{'V1'}. The second
#' column will be plots of the variable \code{'V4'} against the variable \code{'V3'}.
#' @param facet_subset Unsupported. Subset the input first.
#' @param facet_plot Unsupported. Subset the input first.
#' @param n_col Number of grid columns.
#' @param limits_equal_within_plot logical. If \code{TRUE}, then each individual plot
#' will make the ranges of the x- and y-axes equal
#' @param limits_equal_across 'all','row', 'column' or 'neither'. Specifies whether
#' limits for the x- and y-axes should be made equal across rows and columns,
#' across rows only, across columns only or across neither rows nor columns. . If \code{'all'}, then
#' every x-axis will have the same range and every y-axis will have the same range.
#' If \code{'row'}, then every x- and y-axis will have the same range within a
#' given column (because it's ACROSS rows, not within). If \code{'col'},
#' then every x- and y-axis will have the same range within a given row. Default is \code{'all'}.
#' @param return_grid,return_plots logical. If \code{TRUE}, then
#' the grid of plots is returned or the plots themselves are returned as a list.
#' Default is \code{return_grid = TRUE} and \code{return_plots = FALSE}.
#'
#'
#' @return list with named elements 'p_list' and/or 'p_grid', depending on
#' values of \code{return_grid} and \code{return_plots}.
#'
#' @export
plot_cyto_grid <- function(data,
                           marker,
                           lab = NULL,
                           facet = NULL,
                           facet_subset = NULL,
                           facet_plot = NULL,
                           n_col = NULL,
                           limits_expand = NULL,
                           limits_equal_within_plot = FALSE,
                           limits_equal_across = c(
                             "x" = "all",
                             "y" = "all"
                           ),
                           font_size = 14,
                           return_plots = FALSE,
                           return_grid = TRUE) {
  # checks
  # --------------------
  if (!return_grid && !return_plots) {
    stop("At least one of return_grid or return_plots must be TRUE")
  }

  if (!is.null(facet_subset) || !is.null(facet_plot)) {
    stop("Subset the data before calling plot_cyto_grid().")
  }
  if (!is.list(marker)) marker <- list(marker)
  if (!length(marker) || any(!lengths(marker) %in% 1:2) ||
      !all(unlist(marker) %in% names(data))) {
    stop("Supply one or two existing markers per panel.")
  }
  if (is.null(facet)) facet <- c(y = "marker")
  if (is.null(names(facet)) || anyDuplicated(names(facet)) || anyDuplicated(facet) ||
      !all(names(facet) %in% c("x", "y")) ||
      !all(facet %in% c("marker", names(data))) ||
      (length(marker) > 1 && !"marker" %in% facet)) {
    stop("Use named x and y facets and include 'marker' for multiple panels.")
  }
  levels_for <- function(axis) {
    key <- facet[axis]
    if (is.na(key)) return(1L)
    if (key == "marker") return(seq_along(marker))
    unique(data[[key]])
  }
  rows <- levels_for("x")
  cols <- levels_for("y")
  cells <- expand.grid(y = seq_along(cols), x = seq_along(rows))
  if (!nrow(cells)) stop("No panels to plot.")
  plots <- lapply(seq_len(nrow(cells)), function(i) {
    selected <- rep(TRUE, nrow(data))
    panel <- 1L
    labels <- character()
    for (axis in names(facet)) {
      field <- facet[[axis]]
      level <- if (axis == "x") rows[cells$x[i]] else cols[cells$y[i]]
      if (field == "marker") {
        panel <- level
      } else {
        selected <- selected & data[[field]] %in% level
        labels <- c(labels, paste(field, level))
      }
    }
    if (!any(selected)) return(NULL)
    p <- plot_cyto(data[selected, , drop = FALSE], marker[[panel]], lab = lab,
                   limits_expand = limits_expand, limits_equal = limits_equal_within_plot,
                   font_size = font_size)
    if (length(labels)) p <- p + ggplot2::ggtitle(paste(labels, collapse = ", "))
    p
  })
  for (axis in c("x", "y")) {
    mode <- limits_equal_across[[axis]]
    if (mode == "neither") next
    groups <- switch(mode, all = rep(1, nrow(cells)), row = cells$y,
                     column = cells$x, col = cells$x, stop("Unknown limit grouping."))
    for (ids in split(seq_along(plots), groups)) {
      ids <- ids[!vapply(plots[ids], is.null, logical(1))]
      if (!length(ids)) next
      limits <- range(unlist(lapply(plots[ids], function(p) {
        ggplot2::ggplot_build(p)$layout$panel_params[[1]][[axis]]$limits
      })), finite = TRUE)
      layer <- do.call(ggplot2::expand_limits, stats::setNames(list(limits), axis))
      for (i in ids) plots[[i]] <- plots[[i]] + layer
    }
  }
  out <- list()
  if (return_plots) out$p_list <- plots
  if (return_grid) {
    if (is.null(n_col)) n_col <- length(cols)
    out$p_grid <- cowplot::plot_grid(plotlist = plots, ncol = n_col)
  }
  out
}
