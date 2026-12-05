#' Get an Azure Storage account key
#'
#' Retrieves the primary access key (`key1`) for an Azure Storage account using
#' the Azure CLI. Requires that the Azure CLI is installed and authenticated.
#'
#' @param resource_group Azure resource group containing the storage account.
#' @param account_name Azure Storage account name.
#'
#' @return A character string containing the primary storage account key.
#'
#' @export
get_storage_key <- function(resource_group, account_name) {
  processx::run(
    "az",
    args = c(
      "storage",
      "account",
      "keys",
      "list",
      "--resource-group",
      resource_group,
      "--account-name",
      account_name,
      "--query",
      "[?keyName=='key1'].value | [0]",
      "--output",
      "tsv"
    )
  )$stdout |>
    stringr::str_trim()
}
