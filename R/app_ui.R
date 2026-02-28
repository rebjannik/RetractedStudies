app_ui <- function() {
    fluidPage(
        titlePanel("Forest Plot Retractor & EoC"),
        wellPanel(
            h4("Import Study Data"),
            helpText("Required CSV columns: study_id, yi, vi, doi"),
            fluidRow(
                column(8, fileInput("csv_file", NULL, accept = c(".csv"))),
                column(4, br(), actionButton("import_csv", "Import from CSV", class = "btn-primary"))
            ),
            DT::DTOutput("import_table"),
            br(),
            actionButton("add_row", "Add Row"),
            actionButton("remove_row", "Remove Last Row"),
            actionButton("enter_analysis", "Enter Analysis", class = "btn-success")
        ),
        conditionalPanel(
            condition = "output.analysis_ready",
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
                    uiOutput("timeline_ui"),
                    hr(),
                    tableOutput("stats_summary")
                ),
                mainPanel(
                    plotOutput("forest_plot", height = "600px")
                )
            )
        )
    )
}
