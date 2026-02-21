app_ui <- function(min_date, max_date) {
    fluidPage(
        titlePanel("Forest Plot Retractor & EoC"),
        sidebarLayout(
            sidebarPanel(
                h4("Manage Studies"),
                helpText("Filter studies based on their status."),
                uiOutput("study_selector"),
                hr(),
                h4("Highlighting"),
                checkboxInput("highlight_retract", "Highlight Retracted (Red)", value = TRUE),
                checkboxInput("highlight_eoc", "Highlight EoC (Orange)", value = TRUE),
                hr(),
                h4("Filtering"),
                checkboxInput("remove_retract", "Remove Retracted", value = FALSE),
                checkboxInput("remove_eoc", "Remove EoC", value = FALSE),
                sliderInput(
                    "timeline",
                    "Timeline (Current Date):",
                    min = min_date,
                    max = max_date,
                    value = max_date, # Default to showing latest status
                    timeFormat = "%Y-%m-%d"
                ),
                hr(),
                tableOutput("stats_summary")
            ),
            mainPanel(
                plotOutput("forest_plot", height = "600px")
            )
        )
    )
}
