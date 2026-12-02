#' Run the Shiny Application
#'
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(
  onStart = NULL, # nolint
  options = list(
    port = as.numeric(Sys.getenv("GOLEM_PORT", 8080)),
    host = Sys.getenv("GOLEM_HOST", "127.0.0.1")
  ),
  enableBookmarking = NULL, # nolint
  uiPattern = "/", # nolint
  ...
) {
  # required for async promise calls
  if (!is_local()) {
    future::plan(future::multicore, workers = 2)
  }

  if (!"APP_DATA_DOWNLOADED" %in% names(Sys.getenv())) {
    cat("Initialising data directory...\n")
    get_all_data_files()
    if (is_local()) {
      cat("Setting APP_DATA_DOWNLOADED environment variable in .Renviron\n")
      update_renviron("APP_DATA_DOWNLOADED", "TRUE")
    } else {
      cat("Setting APP_DATA_DOWNLOADED environment variable in connect\n")
      set_connect_envvar("APP_DATA_DOWNLOADED", "TRUE")
    }
  }

  golem::with_golem_options(
    app = shiny::shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}
