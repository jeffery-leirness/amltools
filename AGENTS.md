# Repository guidance

- This is a single R package (`DESCRIPTION`), not a multi-package workspace. Package code lives in `R/`; the exported API is listed in `NAMESPACE`.
- Use explicit `package::function()` calls and the native `|>` pipe. These are the applicable code conventions from `.github/copilot-instructions.md`.
- `NAMESPACE` and `man/*.Rd` are roxygen2-generated. Update roxygen comments in `R/` and regenerate with `roxygen2::roxygenise()`; do not hand-edit generated files.
- Verify package changes with `R CMD check --no-manual .`. There is currently no test directory or CI workflow in the repository.
- Azure/storage helpers may call external tools: `get_azure_key()` requires an authenticated Azure CLI; `mount_blob_storage()` requires `blobfuse2`, `mountpoint`, and `sudo`. Avoid invoking these as routine local checks because they access cloud resources or alter mounts.
- The internal targets CAS helpers in `R/azure-utils.R` read `TARGETS_ENDPOINT`, `TARGETS_CONTAINER`, and `TARGETS_AUTH_TOKEN`; uploads support files only, not directories.
