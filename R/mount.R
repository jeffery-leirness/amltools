#' Mount Azure Blob Storage using blobfuse2
#'
#' Mounts an Azure Blob Storage container to a local directory using
#' [blobfuse2](https://github.com/Azure/azure-storage-fuse) in streaming mode.
#' Cache timeouts default to zero so blobfuse2 queries Azure Storage directly,
#' giving real-time target status parity across compute nodes. Requires
#' `blobfuse2`, `mountpoint`, `sudo`, and an authenticated Azure CLI.
#'
#' @param account_name Azure Storage account name.
#' @param container_name Azure Storage container name.
#' @param mount_point Local directory to mount the container to. Defaults to
#'   `~/azureml-blobstore/<container_name>`.
#' @param attr_timeout Cache timeout in seconds for file attributes and
#'   directory entries.
#' @param file_cache_timeout Cache timeout in seconds for file contents.
#' @param disable_kernel_cache Whether to disable Linux kernel page caching.
#'
#' @return Invisibly, `TRUE` if the container is mounted (including when it was
#'   already mounted), otherwise `FALSE`.
#'
#' @export
blob_mount <- function(
  account_name,
  container_name,
  mount_point = fs::path("~/azureml-blobstore", container_name),
  attr_timeout = 0L,
  file_cache_timeout = 0L,
  disable_kernel_cache = TRUE
) {
  mount_path <- fs::path_expand(mount_point)

  if (is_blob_mounted(mount_path)) {
    cli::cli_inform("{.path {mount_path}} is already mounted.")
    return(invisible(TRUE))
  }

  if (fs::dir_exists(mount_path) && length(fs::dir_ls(mount_path)) > 0L) {
    cli::cli_abort(c(
      "Mount point {.path {mount_path}} exists but is not empty.",
      "i" = "Specify a different {.arg mount_point}."
    ))
  }

  fs::dir_create(mount_path)

  fuse_args <- c(
    "-E",
    "blobfuse2",
    "mount",
    mount_path,
    "--streaming",
    "--allow-other",
    stringr::str_c("--attr-cache-timeout=", attr_timeout),
    stringr::str_c("--attr-timeout=", attr_timeout),
    stringr::str_c("--entry-timeout=", attr_timeout),
    stringr::str_c("--file-cache-timeout=", file_cache_timeout),
    if (isTRUE(disable_kernel_cache)) "--disable-kernel-cache"
  )

  result <- processx::run(
    "sudo",
    args = fuse_args,
    env = c(
      "current",
      AZURE_STORAGE_AUTH_TYPE = "azcli",
      AZURE_STORAGE_ACCOUNT = account_name,
      AZURE_STORAGE_ACCOUNT_CONTAINER = container_name,
      AZURE_CONFIG_DIR = fs::path_expand("~/.azure")
    ),
    error_on_status = FALSE
  )

  if (result$status != 0L) {
    cli::cli_warn(c(
      "Mount failed with exit code {result$status}.",
      "x" = "{result$stderr}"
    ))
    return(invisible(FALSE))
  }

  cli::cli_inform(
    "Mounted container {.val {container_name}} to {.path {mount_path}}."
  )
  invisible(TRUE)
}

#' Unmount Azure Blob Storage
#'
#' Unmounts a previously mounted Azure Blob Storage container.
#'
#' @param mount_point Local directory where the container is mounted.
#'
#' @return Invisibly, `TRUE` if the directory is not mounted afterwards,
#'   otherwise `FALSE`.
#'
#' @export
blob_unmount <- function(mount_point) {
  mount_path <- fs::path_expand(mount_point)

  if (!is_blob_mounted(mount_path)) {
    cli::cli_inform("{.path {mount_path}} is not currently mounted.")
    return(invisible(TRUE))
  }

  result <- processx::run(
    "sudo",
    args = c("umount", mount_path),
    error_on_status = FALSE
  )

  if (result$status != 0L) {
    cli::cli_warn(c(
      "Unmount failed with exit code {result$status}.",
      "x" = "{result$stderr}"
    ))
    return(invisible(FALSE))
  }

  cli::cli_inform("Unmounted {.path {mount_path}}.")
  invisible(TRUE)
}

#' Check whether a directory is a mount point
#'
#' @param mount_point Local directory to check.
#'
#' @return `TRUE` if `mount_point` is a mount point, otherwise `FALSE`.
#'
#' @export
is_blob_mounted <- function(mount_point) {
  result <- processx::run(
    "mountpoint",
    args = c("-q", fs::path_expand(mount_point)),
    error_on_status = FALSE
  )
  result$status == 0L
}
