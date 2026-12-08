#' popg Server Functions
#'
#' @noRd
mod_population_growth_server <- function(id, params) {
  mod_reasons_server(shiny::NS(id, "reasons"), params, "demographic_factors")

  shiny::moduleServer(id, function(input, output, session) {
    factors <- shiny::reactive({
      start_year <- shiny::req(params$start_year)
      end_year <- shiny::req(params$end_year)
      dataset <- shiny::req(params$dataset)
      variant <- shiny::req(input$variant)

      c(
        list(
          "variant" = input$variant
        ),
        get_demographic_factors(
          stringr::str_sub(start_year, 1, 4),
          end_year,
          dataset,
          variant
        )
      )
    }) |>
      shiny::bindEvent(input$variant)

    # the initial state might not have values for the population/births section of
    # the demographic_adjustment params entry.
    # but, because the default variant might not change the selection in the ui, the observer
    # to update the params will not fire.
    # we use this reactiveVal to always trigger inserting the initial values into the params.
    init <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::updateSelectInput(
        session,
        "variant",
        selected = params$demographic_adjustment$variant
      )
      init(TRUE)
    }) |>
      shiny::bindEvent(params, once = TRUE)

    shiny::observe({
      print(factors())
      params$demographic_adjustment <- factors()
    }) |>
      shiny::bindEvent(input$variant, init())
  })
}
