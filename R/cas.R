#' Azure Blob Storage repository for targets
#'
#' Creates a content-addressable storage (CAS) repository backed by Azure Blob
#' Storage for use as the `repository` argument of [targets::tar_target()] or
#' [targets::tar_option_set()]. Storage configuration is read at run time from
#' the environment variables `TARGETS_ENDPOINT`, `TARGETS_CONTAINER`, and
#' `TARGETS_AUTH_TOKEN`. Directory outputs are not supported.
#'
#' @param ... Additional arguments passed to [targets::tar_repository_cas()].
#'
#' @return A character string defining the repository, as returned by
#'   [targets::tar_repository_cas()].
#'
#' @examples
#' \dontrun{
#' targets::tar_option_set(repository = amltools::tar_repository_azure())
#' }
#'
#' @export
tar_repository_azure <- function(...) {
  targets::tar_repository_cas(
    upload = function(key, path) amltools::cas_upload(key, path),
    download = function(key, path) amltools::cas_download(key, path),
    exists = function(key) amltools::cas_exists(key),
    ...
  )
}

#' Read the targets CAS configuration from environment variables
#' @noRd
cas_config <- function() {
  vars <- c("TARGETS_ENDPOINT", "TARGETS_CONTAINER", "TARGETS_AUTH_TOKEN")
  values <- Sys.getenv(vars)
  missing <- vars[!nzchar(values)]
  if (length(missing) > 0L) {
    cli::cli_abort("Environment variable{?s} {.envvar {missing}} must be set.")
  }
  list(
    endpoint = sub("/+$", "", values[[1L]]),
    container = values[[2L]],
    token = values[[3L]]
  )
}

#' Build the blob URL for a targets CAS key
#' @noRd
cas_url <- function(key, config = cas_config()) {
  stringr::str_c(
    config$endpoint,
    config$container,
    targets::tar_path_store(),
    key,
    sep = "/"
  )
}

#' Azure CAS backend methods for targets
#'
#' Low-level upload, download, and existence methods used by
#' [tar_repository_azure()]. Not intended to be called directly.
#'
#' @param key Content hash key of the object.
#' @param path Local file path.
#'
#' @keywords internal
#' @name cas-methods
NULL

#' @rdname cas-methods
#' @export
cas_upload <- function(key, path) {
  if (fs::is_dir(path)) {
    cli::cli_abort("This CAS repository does not support directory outputs.")
  }
  config <- cas_config()
  AzureStor::upload_to_url(
    path,
    dest = cas_url(key, config),
    token = config$token
  )
}

#' @rdname cas-methods
#' @export
cas_download <- function(key, path) {
  config <- cas_config()
  AzureStor::download_from_url(
    cas_url(key, config),
    dest = path,
    token = config$token,
    overwrite = TRUE
  )
}

#' @rdname cas-methods
#' @export
cas_exists <- function(key) {
  config <- cas_config()
  AzureStor::storage_endpoint(config$endpoint, token = config$token) |>
    AzureStor::storage_container(name = config$container) |>
    AzureStor::storage_file_exists(
      stringr::str_c(targets::tar_path_store(), key, sep = "/")
    )
}
