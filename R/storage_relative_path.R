#' Construct relative paths within an observation root
#'
#' Removes a validated root prefix without imposing the path-length
#' restriction of fs::path_rel().
#'
#' @param paths Character vector of absolute paths.
#' @param root Character scalar identifying their common root.
#' @return A character vector of relative paths.
#' @noRd
#' @keywords internal
storage_relative_path <- function(paths, root) {
  paths <- as.character(paths)
  prefix <- paste0(sub("/+$", "", as.character(root)), "/")

  if (!all(startsWith(paths, prefix))) {
    stop("Observed paths must be within the root.", call. = FALSE)
  }

  substring(paths, nchar(prefix) + 1L)
}
