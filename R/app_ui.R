app_ui <- function(min_date, max_date) {
    fluidPage(
        tags$head(
            tags$style(HTML("\n                body {
                    background: #f2f2f0;
                    color: #1e2428;
                    font-family: 'Palatino Linotype', Palatino, serif;
                }

                .page-wrap {
                    max-width: 1400px;
                    margin: 12px auto 22px;
                    padding: 0 10px;
                }

                .topbar {
                    background: #182433;
                    border-radius: 14px;
                    color: #f5f7fb;
                    padding: 14px 18px;
                    margin-bottom: 12px;
                    display: flex;
                    align-items: center;
                    justify-content: space-between;
                    gap: 10px;
                    box-shadow: 0 12px 18px rgba(24, 36, 51, 0.2);
                }

                .topbar h1 {
                    margin: 0;
                    font-size: 28px;
                    letter-spacing: 0.2px;
                }

                .topbar .tagline {
                    font-size: 14px;
                    color: #c9d5e3;
                }

                .rail {
                    background: #fff;
                    border: 1px solid #d9dfde;
                    border-radius: 14px;
                    padding: 14px;
                    margin-bottom: 12px;
                }

                .tile {
                    background: #ffffff;
                    border: 1px solid #d9dfde;
                    border-left: 5px solid #3c6e71;
                    border-radius: 12px;
                    padding: 10px 12px;
                    min-height: 240px;
                    margin-bottom: 10px;
                }

                .tile h4 {
                    margin-top: 0;
                    margin-bottom: 6px;
                    font-size: 14px;
                    text-transform: uppercase;
                    letter-spacing: 0.06em;
                    color: #2c4a52;
                    font-weight: 700;
                }

                .plot-stage {
                    background: #fff;
                    border-radius: 14px;
                    border: 1px solid #d9dfde;
                    padding: 16px;
                    box-shadow: 0 8px 16px rgba(30, 36, 40, 0.08);
                }

                .plot-stage h3 {
                    margin-top: 0;
                    margin-bottom: 10px;
                    color: #253746;
                    font-size: 20px;
                }

                .stats-box {
                    background: #fff;
                    border-radius: 12px;
                    border: 1px solid #d9dfde;
                    padding: 10px 14px;
                    margin-top: 10px;
                }

                .stats-box h4 {
                    margin: 0 0 8px 0;
                    color: #2c4a52;
                }

                .checkbox {
                    margin-top: 6px;
                    margin-bottom: 6px;
                }

                @media (max-width: 990px) {
                    .topbar {
                        flex-direction: column;
                        align-items: flex-start;
                    }

                    .tile {
                        min-height: 0;
                    }
                }
            "))
        ),
        div(
            class = "page-wrap",
            div(
                class = "topbar",
                h1("Forest Plot Retractor & EoC"),
                div(class = "tagline", "Workbench mode: tune filters first, then inspect model impact.")
            ),
            div(
                class = "rail",
                fluidRow(
                    column(
                        width = 4,
                        div(
                            class = "tile",
                            h4("Study Selection"),
                            helpText("Select studies included in the current analysis."),
                            uiOutput("study_selector")
                        )
                    ),
                    column(
                        width = 4,
                        div(
                            class = "tile",
                            h4("Highlight Rules"),
                            checkboxInput("highlight_retract", "Highlight Retracted (Red)", value = TRUE),
                            checkboxInput("highlight_eoc", "Highlight EoC (Orange)", value = TRUE),
                            tags$hr(),
                            checkboxInput("remove_retract", "Remove Retracted", value = FALSE),
                            checkboxInput("remove_eoc", "Remove EoC", value = FALSE)
                        )
                    ),
                    column(
                        width = 4,
                        div(
                            class = "tile",
                            h4("Timeline Control"),
                            sliderInput(
                                "timeline",
                                "Current Date:",
                                min = min_date,
                                max = max_date,
                                value = max_date,
                                timeFormat = "%Y-%m-%d"
                            ),
                            div(
                                class = "stats-box",
                                h4("Summary"),
                                tableOutput("stats_summary")
                            )
                        )
                    )
                )
            ),
            div(
                class = "plot-stage",
                h3("Meta-Analysis Plot"),
                plotOutput("forest_plot", height = "660px")
            )
        )
    )
}
