#' @title Calculate summed proportion/frequencies
#'
#' @param .data dataframe. Each row pertains to one.
#' @param grp character vector.
#' Names of columns in \code{.data} that together
#' define individual groups within which responses must be summed
#' (for example, participant ID and stim).
#' If \code{NULL}, then no grouping is done.
#' Default is \code{NULL}.
#' @param cmbn character.
#' Column specifying marker/channel combination.
#' @param levels character vector of length 2.
#' Indicators for the expression
#' and non-expression.
#' Default is \code{c("+", "-")}.
#' @param markers_to_sum Names of markers to sum over. Takes precedence
#'   when both marker arguments are supplied.
#' @param markers_to_keep Names of markers to retain, in output order.
#'   Each must occur exactly once in every combination. Other markers are
#'   summed over. Omit both marker arguments to sum over all markers.
#' @param resp character vector.
#' Names of columns to sum over
#' (may specify more than one, e.g. unstim and stim columns).
#' @param out_of_range numeric vector of length 2.
#' specifies values that are considered out of range.
#' Nothing happens as yet if values are out of range - still
#' needs to be implemented.
#'
#' @details
#' Marker names are literal. If a level sign also occurs in a marker name,
#' \code{HLA-DR+} could mean either one positive HLA-DR marker or two markers
#' (HLA negative and DR positive). To distinguish these, encode combinations
#' with separate indicators, e.g. \code{HLA-DR~2~DR~1~}, and supply
#' \code{levels = c("~1~", "~2~")}.
#'
#' If cytokine combinations are expressed in COMPASS format
#' (in other words separate cytokines by & and specify
#' non-expression by !),
#' then use `UtilsCompassSV::convert_cyt_combn_format` to
#' convert to "standard format", e.g. "IFNg+IL2+".
#'
#' @examples
#' data("data_count")
#' data_test <- data_count |>
#'   calc_prop(
#'     den = "count_pop_den",
#'     num = "count_pop_num"
#'   ) |>
#'   dplyr::select(-c(count_pop_den, count_pop_num)) |>
#'   dplyr::arrange(SubjectID, VisitType, stim, cyt_combn)
#'
#' data_out <- sum_over_markers(
#'   .data = data_test,
#'   grp = c("SubjectID", "VisitType", "stim"),
#'   cmbn = "cyt_combn",
#'   markers_to_sum = c("IFNg", "IL2", "IL17"),
#'   levels = c("-", "+"),
#'   resp = "prop"
#' )
#'
#' # The same totals, keeping only TNF expression.
#' sum_over_markers(data_test, grp = c("SubjectID", "VisitType", "stim"),
#'                  cmbn = "cyt_combn", markers_to_keep = "TNF", resp = "prop")
#' @export
sum_over_markers <- function(.data,
                             grp = NULL,
                             cmbn,
                             levels = c("+", "-"),
                             markers_to_sum = NULL,
                             markers_to_keep = NULL,
                             resp,
                             out_of_range = c(0, 1)) {
  if (is.null(markers_to_sum) && !is.null(markers_to_keep)) {
    .data[[cmbn]] <- keep_markers(.data[[cmbn]], markers_to_keep, levels)
  } else {
    .data[[cmbn]] <- remove_markers(.data[[cmbn]], markers_to_sum, levels)
  }

  cn_vec_final <- intersect(names(.data), c(resp, cmbn, grp))
  .data <- .data |>
    dplyr::group_by_at(c(grp, cmbn))

  .data <- .data |>
    dplyr::summarise_at(resp, sum)

  .data <- .data |>
    dplyr::ungroup()

  .data[, cn_vec_final]
}
