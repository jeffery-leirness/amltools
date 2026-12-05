
# amltools

<!-- badges: start -->
<!-- badges: end -->

The goal of amltools is to automate project setup tasks for the Azure Machine Learning Studio platform that are otherwise performed manually.

## Installation

You can install the development version of amltools from [GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pkg_install("jeffery-leirness/amltools")
```

## Usage

``` r
# Mount a blob container (returns TRUE/FALSE invisibly)
amltools::blob_mount("mystorageacct", "mycontainer")

# Give mounted directories stable absolute paths for {targets}
paths <- amltools::link_stable_paths(
  list(data = "~/azureml-blobstore/mycontainer/data")
)

# In _targets.R: store target objects in Azure Blob Storage
# (requires TARGETS_ENDPOINT, TARGETS_CONTAINER, TARGETS_AUTH_TOKEN)
targets::tar_option_set(repository = amltools::tar_repository_azure())
```

Functions renamed in 0.4.0 (`get_azure_key()`, `mount_blob_storage()`,
`unmount_blob_storage()`, `set_symlink()`) still work but are deprecated.

## Disclaimer

This repository is a scientific product and is not official communication of the National Oceanic and Atmospheric Administration, or the United States Department of Commerce. All NOAA GitHub project code is provided on an 'as is' basis and the user assumes responsibility for its use. Any claims against the Department of Commerce or Department of Commerce bureaus stemming from the use of this GitHub project will be governed by all applicable Federal law. Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by the Department of Commerce. The Department of Commerce seal and logo, or the seal and logo of a DOC bureau, shall not be used in any manner to imply endorsement of any commercial product or activity by DOC or the United States Government.

## License

This software is in the public domain in the United States and is released internationally under a royalty-free, nonexclusive license. See the [LICENSE](LICENSE) file for full details.
