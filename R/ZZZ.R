#' @importFrom zeallot %<-%
#' @importFrom rlang .data .env
#' @importFrom promises %...>% %...!%
NULL

utils::globalVariables(c(
  "where", # source: https://github.com/r-lib/tidyselect/issues/201#issuecomment-650547846
  ".data",
  ".env"
))

sanitize_input_name <- function(.x) {
  .x |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("(\\s|\\_|-)+", "-") |>
    stringr::str_remove_all("[^a-z0-9-]+")
}

md_file_to_html <- function(...) {
  file <- app_sys(...)

  if (!file.exists(file)) {
    return(NULL)
  }

  shiny::HTML(markdown::mark_html(file, output = FALSE, template = FALSE))
}

load_params <- function(file) {
  p <- jsonlite::read_json(file, simplifyVector = TRUE)

  # handle old non-demographic adjusment
  if (!is.null(p[["non-demographic"]][["elective"]])) {
    p[["non-demographic_adjustment"]] <- list(
      ip = list(),
      op = list(),
      aae = list()
    )
  }

  p
}

params_path <- function(user, dataset) {
  path <- file.path(
    get_golem_config("params_data_path"),
    "params",
    user %||% ".",
    dataset
  )

  dir.create(path, FALSE, TRUE)

  path
}

params_filename <- function(user, dataset, scenario) {
  file.path(
    params_path(user, dataset),
    paste0(scenario, ".json")
  )
}

# check to see whether the app is running locally or in production
is_local <- function() {
  Sys.getenv("SHINY_PORT") == "" || !getOption("golem.app.prod", TRUE)
}

download_params_schema <- function(
  data_path = "app_data",
  app_version = envvars$NHP_INPUTS_DATA_VERSION
) {
  dest <- file.path(data_path, "params-schema.json")
  dest_etag <- paste0(dest, ".etag")

  req <- httr2::request(
    "https://the-strategy-unit.github.io"
  ) |>
    httr2::req_url_path("nhp_model", app_version, "params-schema.json")

  if (file.exists(dest) && file.exists(dest_etag)) {
    etag <- readLines(dest_etag)
    req <- httr2::req_headers(req, `If-None-Match` = etag)
  }

  resp <- httr2::req_perform(req)

  if (httr2::resp_status(resp) == 304) {
    message("Using cached params schema")
    return(invisible(dest))
  }

  message("Writing params schema")
  # save the file
  resp |>
    httr2::resp_body_string() |>
    readr::write_lines(dest)

  # save the etag
  resp |>
    httr2::resp_header("etag") |>
    writeLines(dest_etag)

  invisible(dest)
}

.schema_cache <- new.env()
get_params_schema <- function() {
  if (!exists("schema", envir = .schema_cache)) {
    .schema_cache[["schema"]] <- file.path("app_data", "params-schema.json") |>
      readr::read_file() |>
      jsonvalidate::json_schema$new()
  }
  .schema_cache[["schema"]]
}

use_leafletjs <- function() {
  htmltools::htmlDependency(
    name = "leaflet",
    version = "1.9.4",
    src = c(href = "https://unpkg.com/leaflet@1.9.4/dist"),
    script = "leaflet.js",
    stylesheet = "leaflet.css"
  )
}

parse_url_query_filename <- function(query_string) {
  f <- utils::URLdecode(stringr::str_sub(query_string, 2L))

  if (stringr::str_detect(f, "[^a-zA-Z0-9]")) {
    return(NULL)
  }

  if (f == "") {
    return(NULL)
  }

  file <- file.path(get_golem_config("params_data_path"), "tmp", f)

  if (!file.exists(file)) {
    return(NULL)
  }

  file
}

# handle loading of envvars centrally, makes it easier to detect issues
envvars <- c(
  "AZ_STORAGE_CONTAINER",
  "AZ_STORAGE_EP",
  "AZ_TENANT_ID",
  "CARTO_API_KEY",
  "NHP_API_URI",
  "NHP_API_APP_ID",
  "NHP_INPUTS_DATA_VERSION",
  "NHP_OUTPUTS_URI",
  "NHP_MODEL_RUN_PROGRESS_URI",
  "NHP_FEEDBACK_FORM_URL",
  "OPENPLAN_API_URI",
  "OPENPLAN_API_APP_ID",
  "CACHE_VERSION"
) |>
  rlang::set_names() |>
  purrr::map(Sys.getenv)

if (envvars$NHP_INPUTS_DATA_VERSION == "") {
  envvars$NHP_INPUTS_DATA_VERSION <- "dev"
}
