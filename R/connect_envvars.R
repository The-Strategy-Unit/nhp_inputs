set_connect_envvar <- function(name, value) {
  guid <- Sys.getenv("CONNECT_CONTENT_GUID")
  connect_server <- Sys.getenv("CONNECT_SERVER")
  token <- Sys.getenv("CONNECT_API_KEY")

  httr2::request(connect_server) |>
    httr2::req_url_path(
      "__api__",
      "v1",
      "content",
      guid,
      "environment"
    ) |>
    httr2::req_auth_bearer_token(token) |>
    httr2::req_method("PATCH") |>
    httr2::req_body_json(list(
      list(name = name, value = value)
    )) |>
    httr2::req_perform()
}

unset_connect_envvar <- function(name) {
  set_connect_envvar(name, NULL)
}

update_renviron <- function(name, value, file = ".Renviron") {
  lines <- if (file.exists(file)) readLines(file) else character()

  # Remove any existing definition
  lines <- lines[!grepl(paste0("^", name, "="), lines)]

  # Add the new definition
  lines <- c(lines, paste0(name, "=", value))

  writeLines(lines, file)
}
