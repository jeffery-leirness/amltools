#' Get an Azure authentication token
#'
#' Attempts to obtain an Azure authentication token using managed identity
#' first, then falls back to a cached or interactive token via AzureRMR.
#'
#' @param resource Azure resource URL to authenticate against.
#' @param tenant Azure Active Directory tenant ID. Defaults to `"common"`.
#' @param app Azure application (client) ID. If `NULL`, retrieved from an
#'   existing (or newly created) Azure login.
#' @param auth_type Authentication type used for the fallback. Passed to
#'   [AzureRMR::get_azure_token()].
#'
#' @return An Azure token object.
#'
#' @export
get_azure_token <- function(
  resource = "https://storage.azure.com",
  tenant = "common",
  app = NULL,
  auth_type = "device_code"
) {
  tryCatch(
    AzureAuth::get_managed_token(resource),
    error = function(err) {
      cached <- AzureRMR::list_azure_tokens() |>
        purrr::keep(\(x) identical(x$resource, resource))
      if (length(cached) > 0L) {
        return(cached[[1L]])
      }
      if (is.null(app)) {
        login <- tryCatch(
          AzureRMR::get_azure_login(),
          error = function(e) AzureRMR::create_azure_login()
        )
        app <- login$token$client$client_id
      }
      AzureRMR::get_azure_token(
        resource,
        tenant = tenant,
        app = app,
        auth_type = auth_type
      )
    }
  )
}
