.require_pkg <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install ", pkg, " before using this feature.")
  }
}
