#' Link directories to stable paths
#'
#' Creates symbolic links in a stable directory so that
#' [targets](https://docs.ropensci.org/targets/) pipeline inputs and outputs
#' have consistent absolute paths across compute nodes. Existing links or files
#' with the same name in `link_dir` are replaced; existing directories cause an
#' error.
#'
#' @param paths A named list or named character vector of directory paths.
#'   Names are used as the link names in `link_dir`.
#' @param link_dir Directory in which to create the links.
#'
#' @return A named list of paths, where existing directories have been replaced
#'   by their link paths. Entries that are not existing directories are
#'   returned unchanged with a warning.
#'
#' @export
link_stable_paths <- function(paths, link_dir = "/tmp/static_mount") {
  if (!is.list(paths) && !is.character(paths)) {
    cli::cli_abort("{.arg paths} must be a named list or character vector.")
  }
  if (is.null(names(paths)) || any(!nzchar(names(paths)))) {
    cli::cli_abort("{.arg paths} must be fully named.")
  }

  fs::dir_create(link_dir)

  purrr::imap(as.list(paths), \(x, name) {
    if (!is.character(x) || length(x) != 1L || is.na(x) || !fs::dir_exists(x)) {
      cli::cli_warn("Skipping {.val {name}}: not an existing directory.")
      return(x)
    }
    link <- fs::path(link_dir, name)
    if (fs::link_exists(link)) {
      fs::link_delete(link)
    } else if (fs::dir_exists(link)) {
      cli::cli_abort("{.path {link}} is an existing directory, not a link.")
    } else if (fs::file_exists(link)) {
      fs::file_delete(link)
    }
    fs::link_create(x, link)
    link
  })
}
