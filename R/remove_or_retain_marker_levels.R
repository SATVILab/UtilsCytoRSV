#' Inspect marker names in expression combinations
#'
#' @param cmbn A vector of marker combinations.
#' @param levels Two distinct expression indicators.
#' @param markers Optional complete marker panel. Supply this to check a
#'   corrected panel against the data instead of inferring it.
#' @return A character vector in first combination order, or the supplied order.
#' @details Use each marker exactly once in every combination. Order may vary.
#'   If an indicator occurs inside a name, inspect the inferred names with
#'   \code{dput()} and pass the corrected vector to \code{\link{sum_over_markers}}.
#' @examples
#' x <- c("HLA-DR+CD3-", "CD3+HLA-DR-")
#' dput(infer_markers(x))
#' infer_markers(x, markers = c("HLA-DR", "CD3"))
#' @export
infer_markers <- function(cmbn, levels = c("+", "-"), markers = NULL) {
  parse_combinations(cmbn, levels, markers)$markers
}

parse_combinations <- function(cmbn, levels, markers, known = NULL) {
  if (!is.character(levels) || length(levels) != 2L || anyNA(levels) ||
      any(!nzchar(levels)) || anyDuplicated(levels)) {
    stop("Supply two distinct, nonempty expression levels.")
  }
  labels <- unique(as.character(cmbn))
  if (!length(labels) || anyNA(labels) || any(!nzchar(labels))) {
    stop("Cannot identify markers in empty or missing combinations.")
  }
  if (is.null(markers)) {
    markers <- infer_first_panel(labels[1], levels, known)
  }
  if (!is.character(markers) || !length(markers) || anyNA(markers) ||
      any(!nzchar(markers)) || anyDuplicated(markers)) {
    stop("The panel must contain distinct marker names exactly once: ",
         paste(markers, collapse = ", "))
  }

  # Match whole marker-level pairs literally, including punctuation.
  fields <- rep(markers, each = 2L)
  tokens <- paste0(fields, levels)
  parse_one <- function(label) {
    result <- setNames(character(length(markers)), markers)
    rest <- label
    while (nzchar(rest)) {
      hit <- which(startsWith(rest, tokens))
      if (length(hit) != 1L || nzchar(result[fields[hit]])) {
        stop("Expected each panel marker exactly once (", paste(markers, collapse = ", "),
             "). Check combination ", label, ".")
      }
      result[fields[hit]] <- tokens[hit]
      rest <- substring(rest, nchar(tokens[hit]) + 1L)
    }
    if (any(!nzchar(result))) {
      stop("Missing panel marker(s) in ", label, ": ",
           paste(markers[!nzchar(result)], collapse = ", "))
    }
    result
  }
  list(markers = markers, parsed = lapply(labels, parse_one), index = match(cmbn, labels))
}

infer_first_panel <- function(label, levels, known) {
  # A requested name such as IL-2 can itself contain a level indicator.
  escaped <- function(x) paste(vapply(x, add_double_backslash, ""), collapse = "|")
  name <- ".+?"
  if (length(known)) name <- paste0("(?:", escaped(known), "|.+?)")
  pattern <- paste0("(", name, ")(", escaped(levels), ")")
  parts <- regmatches(label, gregexec(pattern, label, perl = TRUE))[[1]]
  if (!length(parts) || paste0(parts[1, ], collapse = "") != label) {
    stop("Each marker must end in a level indicator. Check ", label, ".")
  }
  unname(parts[2, ])
}

select_markers <- function(cmbn, levels, markers = NULL, sum = NULL, keep = NULL) {
  requested <- if (is.null(sum)) keep else sum
  if (!is.null(requested) && (!is.character(requested) || !length(requested) ||
      anyNA(requested) || any(!nzchar(requested)) || anyDuplicated(requested))) {
    stop("Supply distinct, nonempty marker names.")
  }
  panel <- parse_combinations(cmbn, levels, markers, requested)
  absent <- setdiff(requested, panel$markers)
  if (length(absent)) {
    stop("Expected each requested marker exactly once. Missing: ", paste(absent, collapse = ", "))
  }
  if (!is.null(sum)) keep <- setdiff(panel$markers, sum)
  labels <- vapply(panel$parsed, function(x) paste0(x[keep], collapse = ""), "")
  setNames(labels[panel$index], names(cmbn))
}
