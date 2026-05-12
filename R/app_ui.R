app_ui <- function() {
    fluidPage(
        tags$head(
            tags$style(HTML("\n                :root {
                    --bg: #f3f6f8;
                    --panel: #ffffff;
                    --ink: #1f2a33;
                    --muted: #5b6b76;
                    --accent: #0e7490;
                    --accent-2: #f59e0b;
                    --danger: #dc2626;
                    --ring: #d7e3ea;
                }

                body {
                    background: radial-gradient(circle at 8% 10%, #e7eef3 0%, #f3f6f8 45%),
                        linear-gradient(180deg, #f7fafb 0%, #edf3f6 100%);
                    color: var(--ink);
                    font-family: 'Lucida Sans', 'Segoe UI', sans-serif;
                }

                .focus-shell {
                    max-width: 1440px;
                    margin: 14px auto;
                    padding: 0 12px 18px;
                }

                .focus-header {
                    display: flex;
                    justify-content: space-between;
                    align-items: center;
                    gap: 14px;
                    margin-bottom: 12px;
                    padding: 14px 16px;
                    border-radius: 14px;
                    background: linear-gradient(110deg, #0b4f6c 0%, #0e7490 55%, #22a8b8 100%);
                    color: #f8fdff;
                    box-shadow: 0 10px 20px rgba(11, 79, 108, 0.22);
                }

                .focus-header h1 {
                    margin: 0;
                    font-size: 27px;
                    font-weight: 700;
                    letter-spacing: 0.2px;
                }

                .focus-header p {
                    margin: 5px 0 0;
                    font-size: 14px;
                    opacity: 0.95;
                }

                .status-chip {
                    display: inline-flex;
                    gap: 8px;
                    align-items: center;
                    padding: 7px 11px;
                    border-radius: 999px;
                    background: rgba(255, 255, 255, 0.2);
                    font-size: 12px;
                    text-transform: uppercase;
                    letter-spacing: 0.06em;
                }

                .import-stage {
                    background: var(--panel);
                    border: 1px solid var(--ring);
                    border-radius: 14px;
                    box-shadow: 0 10px 20px rgba(31, 42, 51, 0.08);
                    padding: 14px;
                    margin-bottom: 12px;
                }

                .import-stage h3 {
                    margin-top: 0;
                    margin-bottom: 6px;
                    color: #13445a;
                }

                .import-stage .help-block {
                    color: var(--muted);
                }

                .import-actions {
                    display: flex;
                    gap: 10px;
                    flex-wrap: wrap;
                    margin-top: 10px;
                }

                .split-layout {
                    display: grid;
                    grid-template-columns: 330px 1fr;
                    gap: 12px;
                    align-items: start;
                }

                .control-rail {
                    position: sticky;
                    top: 12px;
                    background: var(--panel);
                    border: 1px solid var(--ring);
                    border-radius: 14px;
                    box-shadow: 0 8px 16px rgba(31, 42, 51, 0.08);
                    padding: 12px;
                    max-height: calc(100vh - 52px);
                    overflow: auto;
                }

                .rail-section {
                    border: 1px solid var(--ring);
                    border-radius: 12px;
                    padding: 10px;
                    margin-bottom: 10px;
                    background: #fbfdfe;
                }

                .rail-section h4 {
                    margin-top: 0;
                    margin-bottom: 6px;
                    color: #13445a;
                    font-size: 13px;
                    text-transform: uppercase;
                    letter-spacing: 0.07em;
                }

                .rail-section .help-block {
                    color: var(--muted);
                    font-size: 12px;
                    margin-bottom: 8px;
                }

                .analysis-stage {
                    background: var(--panel);
                    border: 1px solid var(--ring);
                    border-radius: 14px;
                    box-shadow: 0 10px 20px rgba(31, 42, 51, 0.08);
                    padding: 12px;
                }

                .summary-strip {
                    display: grid;
                    grid-template-columns: 1fr 1fr;
                    gap: 10px;
                    margin-bottom: 10px;
                }

                .strip-card {
                    border-radius: 12px;
                    padding: 10px 12px;
                    border: 1px solid var(--ring);
                    background: linear-gradient(180deg, #ffffff 0%, #f8fcff 100%);
                }

                .strip-card h4 {
                    margin: 0 0 6px 0;
                    font-size: 13px;
                    text-transform: uppercase;
                    letter-spacing: 0.06em;
                    color: #31566a;
                }

                .legend-inline {
                    display: flex;
                    gap: 10px;
                    flex-wrap: wrap;
                    margin-top: 5px;
                }

                .legend-item {
                    display: inline-flex;
                    align-items: center;
                    gap: 6px;
                    font-size: 12px;
                    color: #3a4b56;
                }

                .dot {
                    width: 10px;
                    height: 10px;
                    border-radius: 999px;
                    display: inline-block;
                }

                .dot.active { background: #111827; }
                .dot.eoc { background: var(--accent-2); }
                .dot.retracted { background: var(--danger); }
                .dot.pubpeer { background: #446058; }
                .dot.lookup-failed {
                    background: #f59e0b;
                    border: 2px solid #92400e;
                }

                .doi-warning {
                    border: 1px solid #f7c766;
                    border-radius: 12px;
                    background: #fffbeb;
                    color: #573a06;
                    padding: 10px 12px;
                    margin-bottom: 10px;
                }

                .doi-warning-heading {
                    display: flex;
                    align-items: center;
                    gap: 8px;
                    font-weight: 700;
                    color: #7c4a03;
                    margin-bottom: 4px;
                }

                .doi-warning p {
                    margin: 0 0 8px;
                    color: #6b4b12;
                }

                .doi-warning-table {
                    width: 100%;
                    border-collapse: collapse;
                    font-size: 12px;
                    background: #ffffff;
                    border: 1px solid #f2d58a;
                }

                .doi-warning-table th,
                .doi-warning-table td {
                    padding: 6px 8px;
                    border-bottom: 1px solid #f2d58a;
                    text-align: left;
                }

                .doi-warning-table th {
                    color: #74420a;
                    background: #fff4cf;
                    text-transform: uppercase;
                    letter-spacing: 0.04em;
                    font-size: 11px;
                }

                .plot-wrap {
                    border: 1px dashed #c9dce6;
                    border-radius: 12px;
                    background: #ffffff;
                    padding: 8px;
                }

                #forest_plot {
                    width: 100% !important;
                }

                @media (max-width: 1060px) {
                    .split-layout {
                        grid-template-columns: 1fr;
                    }

                    .control-rail {
                        position: static;
                        max-height: none;
                    }

                    .summary-strip {
                        grid-template-columns: 1fr;
                    }
                }
            ")),
            tags$script(HTML("
                Shiny.addCustomMessageHandler('copy-to-clipboard', function(text){
                    if (navigator.clipboard && navigator.clipboard.writeText) {
                        navigator.clipboard.writeText(text);
                    } else {
                        var ta = document.createElement('textarea');
                        ta.value = text;
                        document.body.appendChild(ta);
                        ta.select();
                        document.execCommand('copy');
                        document.body.removeChild(ta);
                    }
                });
            "))
        ),
        div(
            class = "focus-shell",
            div(
                class = "focus-header",
                div(
                    h1("Forest Plot Retractor & EoC"),
                    p("Import studies first, then review the live analysis in a split-view workspace.")
                ),
                div(class = "status-chip", "Analysis Workspace")
            ),
            div(
                class = "import-stage",
                h3("Import Study Data"),
                helpText(
                    "Required CSV columns: study_id, yi, doi, and either vi or both ci_lower and ci_upper. ",
                    "All rows in a CSV must use the same format."
                ),
                fluidRow(
                    column(
                        6,
                        radioButtons(
                            "input_format",
                            "Variance input:",
                            choices = c("Variance (vi)" = "vi", "95% CI (ci_lower, ci_upper)" = "ci"),
                            selected = "vi",
                            inline = TRUE
                        )
                    ),
                    column(
                        6,
                        conditionalPanel(
                            condition = "input.input_format == 'ci'",
                            checkboxInput(
                                "ratio_scale",
                                "Effects are on ratio scale (OR/RR/HR) - log-transform before computing vi",
                                value = FALSE
                            )
                        )
                    )
                ),
                fluidRow(
                    column(8, fileInput("csv_file", NULL, accept = c(".csv"))),
                    column(4, br(), actionButton("import_csv", "Import from CSV", class = "btn-primary"))
                ),
                DT::DTOutput("import_table"),
                div(
                    class = "import-actions",
                    actionButton("add_row", "Add Row"),
                    actionButton("remove_row", "Remove Last Row"),
                    actionButton("enter_analysis", "Enter Analysis", class = "btn-success")
                )
            ),
            div(
                class = "import-stage",
                h3("Check Cited References (optional)"),
                helpText(
                    "Enter the DOI of a review or meta-analysis. We'll pull its reference list ",
                    "from Crossref and flag any cited studies that have been retracted or had ",
                    "an expression of concern. This does not affect the forest plot."
                ),
                fluidRow(
                    column(8, textInput("parent_doi", NULL, placeholder = "10.xxxx/...")),
                    column(4, br(), actionButton("check_references", "Check References", class = "btn-primary"))
                ),
                uiOutput("references_warning"),
                uiOutput("references_results")
            ),
            conditionalPanel(
                condition = "output.analysis_ready",
                div(
                    class = "split-layout",
                    div(
                        class = "control-rail",
                        div(
                            class = "rail-section",
                            h4("Studies"),
                            helpText("Choose which studies are included in the active model."),
                            uiOutput("study_selector")
                        ),
                        div(
                            class = "rail-section",
                            h4("Highlight"),
                            div(
                                actionLink("highlight_all", "All"),
                                " / ",
                                actionLink("highlight_none", "None")
                            ),
                            checkboxInput("highlight_retract", "Highlight Retracted", value = TRUE),
                            checkboxInput("highlight_eoc", "Highlight EoC", value = TRUE),
                            checkboxInput("highlight_pubpeer", "Highlight PubPeer Flagged", value = TRUE)
                        ),
                        div(
                            class = "rail-section",
                            h4("Exclude Rules"),
                            div(
                                actionLink("exclude_all", "All"),
                                " / ",
                                actionLink("exclude_none", "None")
                            ),
                            checkboxInput("remove_retract", "Remove Retracted", value = FALSE),
                            checkboxInput("remove_eoc", "Remove EoC", value = FALSE),
                            checkboxInput("remove_pubpeer", "Remove PubPeer Flagged", value = FALSE),
                            checkboxInput("remove_lookup_failed", "Remove DOI Lookup Failed", value = FALSE)
                        ),
                        div(
                            class = "rail-section",
                            h4("Model"),
                            helpText("Common-effect: weights by 1/vi. Random-effects: shrinks weights using between-study variance (REML)."),
                            radioButtons(
                                "model_type",
                                NULL,
                                choices = c("Random-effects (REML)" = "random", "Common-effect" = "common"),
                                selected = "random"
                            )
                        ),
                        div(
                            class = "rail-section",
                            h4("PubPeer"),
                            helpText("Flag studies with at least N comments on PubPeer."),
                            numericInput("pubpeer_threshold", "Comment threshold (N):", value = 1, min = 1, step = 1)
                        ),
                        div(
                            class = "rail-section",
                            h4("Timeline"),
                            uiOutput("timeline_ui")
                        )
                    ),
                    div(
                        class = "analysis-stage",
                        uiOutput("crossref_warning"),
                        div(
                            class = "summary-strip",
                            div(
                                class = "strip-card",
                                h4("Model Snapshot"),
                                tableOutput("stats_summary")
                            ),
                            div(
                                class = "strip-card",
                                h4("Color Guide"),
                                div(
                                    class = "legend-inline",
                                    div(class = "legend-item", span(class = "dot active"), "Active"),
                                    div(class = "legend-item", span(class = "dot eoc"), "Expression of Concern"),
                                    div(class = "legend-item", span(class = "dot retracted"), "Retracted"),
                                    div(class = "legend-item", span(class = "dot pubpeer"), "PubPeer Flagged"),
                                    uiOutput("crossref_lookup_legend", inline = TRUE)
                                )
                            )
                        ),
                        div(
                            class = "plot-wrap",
                            div(
                                class = "import-actions",
                                downloadButton("download_plot", "Download Plot"),
                                downloadButton("download_data", "Download Data (CSV)"),
                                actionButton("copy_flagged_dois", "Copy Flagged DOIs"),
                                actionButton("refresh_status", "Refresh Status")
                            ),
                            plotOutput("forest_plot", height = "690px")
                        )
                    )
                )
            )
        )
    )
}
