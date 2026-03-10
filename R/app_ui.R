app_ui <- function(min_date, max_date) {
    fluidPage(
        tags$head(
            tags$style(HTML("\n                body {
                    background: linear-gradient(150deg, #f6f4ee 0%, #e9f0ef 45%, #d8e4eb 100%);
                    color: #1f2933;
                    font-family: 'Trebuchet MS', 'Gill Sans', sans-serif;
                }

                .app-shell {
                    max-width: 1380px;
                    margin: 20px auto;
                    padding: 0 14px 22px;
                }

                .hero {
                    background: linear-gradient(125deg, #1d3557 0%, #2a9d8f 70%, #8ecae6 100%);
                    border-radius: 20px;
                    color: #f8fafc;
                    padding: 22px 28px;
                    box-shadow: 0 18px 30px rgba(29, 53, 87, 0.2);
                    margin-bottom: 16px;
                }

                .hero h1 {
                    margin: 0;
                    font-size: 30px;
                    font-weight: 700;
                    letter-spacing: 0.3px;
                }

                .hero p {
                    margin: 6px 0 0;
                    font-size: 15px;
                    opacity: 0.92;
                }

                .layout-grid {
                    display: grid;
                    grid-template-columns: minmax(290px, 360px) 1fr;
                    gap: 16px;
                    align-items: start;
                }

                .card {
                    background: rgba(255, 255, 255, 0.92);
                    border: 1px solid rgba(255, 255, 255, 0.6);
                    border-radius: 16px;
                    box-shadow: 0 12px 22px rgba(31, 41, 51, 0.1);
                    padding: 16px;
                    margin-bottom: 14px;
                    backdrop-filter: blur(3px);
                }

                .card h4 {
                    margin-top: 0;
                    margin-bottom: 8px;
                    color: #0f2942;
                    font-size: 16px;
                    text-transform: uppercase;
                    letter-spacing: 0.05em;
                }

                .plot-card {
                    min-height: 720px;
                    padding: 20px 18px 10px;
                }

                .control-col .form-group,
                .control-col .checkbox,
                .control-col .help-block {
                    margin-bottom: 8px;
                }

                .control-col .well {
                    background: transparent;
                    border: 0;
                    box-shadow: none;
                    padding: 0;
                    margin: 0;
                }

                #forest_plot {
                    width: 100% !important;
                }

                @media (max-width: 980px) {
                    .layout-grid {
                        grid-template-columns: 1fr;
                    }

                    .plot-card {
                        min-height: 560px;
                    }

                    .hero h1 {
                        font-size: 24px;
                    }
                }
            "))
        ),
        div(
            class = "app-shell",
            div(
                class = "hero",
                h1("Forest Plot Retractor & EoC"),
                p("A monitoring dashboard for retraction and expression-of-concern impact over time.")
            ),
            div(
                class = "layout-grid",
                div(
                    class = "control-col",
                    div(
                        class = "card",
                        h4("Manage Studies"),
                        helpText("Filter and include studies using the controls below."),
                        uiOutput("study_selector")
                    ),
                    div(
                        class = "card",
                        h4("Highlighting"),
                        checkboxInput("highlight_retract", "Highlight Retracted (Red)", value = TRUE),
                        checkboxInput("highlight_eoc", "Highlight EoC (Orange)", value = TRUE)
                    ),
                    div(
                        class = "card",
                        h4("Filtering"),
                        checkboxInput("remove_retract", "Remove Retracted", value = FALSE),
                        checkboxInput("remove_eoc", "Remove EoC", value = FALSE),
                        sliderInput(
                            "timeline",
                            "Timeline (Current Date):",
                            min = min_date,
                            max = max_date,
                            value = max_date,
                            timeFormat = "%Y-%m-%d"
                        )
                    ),
                    div(
                        class = "card",
                        h4("Current Summary"),
                        tableOutput("stats_summary")
                    )
                ),
                div(
                    class = "card plot-card",
                    plotOutput("forest_plot", height = "670px")
                )
            )
        )
    )
}
