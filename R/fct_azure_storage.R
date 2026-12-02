#' Download Provider Data
#'
#' Download a selected type of provider data from ADLS and save it as a parquet
#' file in the app's data directory.
#'
#' @param file The name of the file to download.
#' @param data_path The path to the app's data directory.
#' @param inputs_data_version The version of the inputs data to use.
#' @param ... Additional arguments to pass to `AzureStor::download_adls_file()`.
#'
#' @return The path to the downloaded file.
download_provider_data <- function(
  file,
  data_path = file.path("app_data"),
  inputs_data_version = envvars$NHP_INPUTS_DATA_VERSION,
  ...
) {
  cont <- azkit::get_container(
    envvars$AZ_STORAGE_CONTAINER,
    envvars$AZ_STORAGE_EP
  )
  src <- glue::glue("{inputs_data_version}/provider/{file}.parquet")
  dest <- file.path(data_path, glue::glue("{file}.parquet"))
  dest_etag <- paste0(dest, ".etag")

  cat("getting ", src, "\n")
  etag <- AzureStor::get_storage_properties(cont, blob = src)[["etag"]]

  if (file.exists(dest) && file.exists(dest_etag)) {
    local_etag <- readLines(dest_etag)
    if (local_etag == etag) {
      message("File is up to date: ", dest)
      return(invisible(dest))
    }
  }

  message("Downloading file: ", dest)
  AzureStor::download_blob(cont, src = src, dest = dest, ...)
  writeLines(etag, dest_etag)

  invisible(dest)
}

#' Get All Data Files
#'
#' Download all provider data files from ADLS and save them as parquet files in
#' the app's data directory.
#'
#' @param inputs_data_version The version of the inputs data to use.
#' @return NULL
get_all_data_files <- function(
  inputs_data_version = envvars$NHP_INPUTS_DATA_VERSION
) {
  data_path <- file.path("app_data")
  if (!dir.exists(data_path)) {
    dir.create(data_path, recursive = TRUE)
  }

  files <- c(
    "age_sex",
    "baseline",
    "birth_factors",
    "demographic_factors",
    "diagnoses",
    "expat",
    "inequalities",
    "procedures",
    "rates",
    "repat_local",
    "repat_nonlocal"
  )

  purrr::walk(
    purrr::set_names(files),
    download_provider_data,
    inputs_data_version = inputs_data_version,
    data_path = data_path,
    overwrite = TRUE
  )

  download_params_schema(
    data_path = data_path,
    app_version = inputs_data_version
  )

  invisible(NULL)
}
