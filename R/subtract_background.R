#' @title Subtract background
#'
#' @description Subtract the unstim measurement from one or more columns.
#'
#' @param .data dataframe. Contains columns for subtraction.
#' @param grp character vector. Columns in \code{.data} to group by.
#' @param stim character. Column in \code{.data} specifying stimulation.
#' @param resp character vector. Column(s) in \code{data} to subtract background from.
#' @param uns character. String in \code{stim} that indicates the unstim condition.
#' @param remove_uns logical. If \code{TRUE}, then the unstim rows are removed.
#'
#' @return A dataframe.
#'
#' @examples
#' .data_test <- data.frame(
#'   pid = rep(c("a", "b"), each = 3),
#'   stim = c("mtb", "ebv", "uns") |>
#'     c("uns", "ebv", "mtb"),
#'   resp1 = 1:6,
#'   resp2 = 17:12 * 2
#' )
#' data_out <- subtract_background(
#'   .data = .data_test,
#'   grp = "pid",
#'   stim = "stim",
#'   uns = "uns",
#'   resp = c("resp1", "resp2"),
#'   remove_uns = FALSE
#' )
#' @export
subtract_background <- function(.data, grp = NULL, stim, resp, uns,
                                remove_uns = TRUE) {
  if (anyNA(.data[[stim]]) || length(uns) != 1L || is.na(uns)) {
    stop("Stimulation and control labels must be present.")
  }
  .data <- dplyr::group_by(.data, dplyr::across(dplyr::all_of(grp)))
  controls <- dplyr::summarise(.data, n = sum(.data[[stim]] == uns), .groups = "drop")
  if (any(controls$n != 1L)) {
    stop("not every group has one unstim measurement exactly")
  }
  .data <- dplyr::mutate(.data, dplyr::across(
    dplyr::all_of(resp), ~ .x - .x[.data[[stim]] == uns]
  ))

  if (remove_uns) .data <- .data[!.data[[stim]] == uns, ]

  .data |>
    dplyr::ungroup()
}
