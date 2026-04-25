#' Run the retractor App
#'
#' Launches a Shiny application to visualize and retract studies from a forest plot.
#'
#' @param data A dataframe containing columns `study_id`, `yi`, `vi`, and optionally `doi`.
#'
#' @details
#' When `data` is supplied, it is normalized before being passed into the Shiny
#' server. Invalid initial data is ignored with a warning so the app can still
#' launch in an empty editable state.
#'
#' @return A `shiny.appobj` created by [shiny::shinyApp()].
#' @import shiny
#' @export
run_retractor_app <- function(data = NULL) {
    library(shiny)

    initial_data <- NULL
    if (!is.null(data)) {
        initial_data <- tryCatch(
            normalize_study_data(data)[, required_study_columns(), drop = FALSE],
            error = function(e) {
                warning(sprintf("Ignoring initial data: %s", e$message))
                NULL
            }
        )
    }

    shinyApp(ui = app_ui(), server = app_server(initial_data))
}
