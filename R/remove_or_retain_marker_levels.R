#' @title Sum over markers
#' @param cmbn character vector. Each element is a string containing
#' levels of a given marker.
#' @param markers character vector. Names of markers to remove.
#' @param levels character vector. Levels of the marker, e.g. c("+", "-").
#'
#' @return Character vector with specified markers (and corresponding
#' level indicators) removed.
remove_markers <- function(cmbn, markers, levels) {
  if (is.null(markers)) {
    return(rep("", length(cmbn)))
  }
  levels <- unique(levels)
  levels_orig <- levels
  levels <- vapply(levels_orig, add_double_backslash, "")
  # map between orig and transformed
  # so that it can be correctly displayed
  # in output after matching
  levels_to_orig <- setNames(levels_orig, levels)
  n_lvl <- length(levels)


  markers <- unique(markers)
  markers_orig <- markers
  markers <- vapply(markers, add_double_backslash, "")
  markers_to_orig <- setNames(markers_orig, markers)
  for (mk in markers) {
    match_string_end <- paste0(mk, levels)
    match_string_at_start <- paste0("^", match_string_end, collapse = "|")
    cmbn <- gsub(match_string_at_start, "", cmbn)
    for (lvl in levels) {
      match_string_in_mid <- paste0(lvl, match_string_end, collapse = "|")
      cmbn <- gsub(match_string_in_mid, levels_to_orig[lvl], cmbn)
    }
  }
  cmbn
}

keep_markers <- function(cmbn, markers, levels) {
  if (!is.character(markers) || !length(markers) || anyNA(markers) ||
      any(!nzchar(markers)) || anyDuplicated(markers)) {
    stop("markers_to_keep must contain distinct, nonempty marker names.")
  }
  if (!is.character(levels) || length(levels) != 2L || anyNA(levels) ||
      any(!nzchar(levels)) || anyDuplicated(levels)) {
    stop("Supply two distinct, nonempty expression levels.")
  }
  if (anyNA(cmbn)) stop("Cannot keep markers in missing combinations.")

  # Match a marker only at the start or directly after a level indicator.
  signs <- vapply(levels, add_double_backslash, "")
  boundary <- paste0("(?:^|", paste0("(?<=", signs, ")", collapse = "|"), ")")
  level <- paste0("(?:", paste(signs, collapse = "|"), ")")
  labels <- unique(as.character(cmbn))
  kept <- character(length(labels))
  for (marker in markers) {
    pattern <- paste0(boundary, add_double_backslash(marker), level)
    hits <- regmatches(labels, gregexpr(pattern, labels, perl = TRUE))
    if (any(lengths(hits) != 1L)) {
      stop("Expected marker ", marker, " exactly once in every combination.")
    }
    kept <- paste0(kept, unlist(hits, use.names = FALSE))
  }
  setNames(kept[match(cmbn, labels)], names(cmbn))
}
