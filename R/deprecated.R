#' Deprecated functions
#'
#' These functions were renamed in amltools 0.4.0 and will be removed in a
#' future release.
#'
#' * `get_azure_key()` -> [get_storage_key()]
#' * `mount_blob_storage()` -> [blob_mount()]
#' * `unmount_blob_storage()` -> [blob_unmount()]
#' * `set_symlink()` -> [link_stable_paths()]
#'
#' @param ... Arguments passed to the replacement function.
#' @param source_paths Passed to `paths` in [link_stable_paths()].
#' @param link_dir Passed to [link_stable_paths()].
#'
#' @name amltools-deprecated
#' @keywords internal
NULL

#' @rdname amltools-deprecated
#' @export
get_azure_key <- function(...) {
  .Deprecated("get_storage_key", package = "amltools")
  get_storage_key(...)
}

#' @rdname amltools-deprecated
#' @export
mount_blob_storage <- function(...) {
  .Deprecated("blob_mount", package = "amltools")
  blob_mount(...)
}

#' @rdname amltools-deprecated
#' @export
unmount_blob_storage <- function(...) {
  .Deprecated("blob_unmount", package = "amltools")
  blob_unmount(...)
}

#' @rdname amltools-deprecated
#' @export
set_symlink <- function(source_paths, link_dir = "/tmp/static_mount") {
  .Deprecated("link_stable_paths", package = "amltools")
  link_stable_paths(source_paths, link_dir = link_dir)
}
