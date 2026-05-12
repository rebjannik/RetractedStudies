crossref_failed_rows <- function(dat) {
    if (is.null(dat) || !"crossref_lookup_status" %in% names(dat)) {
        return(NULL)
    }

    is_failed <- !is.na(dat$crossref_lookup_status) & dat$crossref_lookup_status == "failed"
    failed <- dat[is_failed, , drop = FALSE]
    if (nrow(failed) < 1) {
        return(NULL)
    }

    failed
}

render_crossref_warning <- function(dat) {
    failed <- crossref_failed_rows(dat)
    if (is.null(failed)) {
        return(NULL)
    }

    count <- nrow(failed)
    doi_word <- if (count == 1) "DOI lookup" else "DOI lookups"

    div(
        class = "doi-warning",
        div(
            class = "doi-warning-heading",
            icon("exclamation-triangle"),
            span(sprintf("%d Crossref %s failed", count, doi_word))
        ),
        p("Retraction and expression-of-concern status is unknown for these studies. They remain included in the analysis."),
        tags$table(
            class = "doi-warning-table",
            tags$thead(
                tags$tr(
                    tags$th("Study"),
                    tags$th("DOI")
                )
            ),
            tags$tbody(
                lapply(seq_len(nrow(failed)), function(i) {
                    tags$tr(
                        tags$td(failed$study_id[[i]]),
                        tags$td(failed$doi[[i]])
                    )
                })
            )
        )
    )
}

render_references_warning <- function(result) {
    if (!is.na(result$error)) {
        return(div(
            class = "doi-warning",
            div(
                class = "doi-warning-heading",
                icon("exclamation-triangle"),
                span("Reference lookup problem")
            ),
            p(result$error)
        ))
    }

    if (result$without_doi > 0) {
        return(div(
            class = "doi-warning",
            div(
                class = "doi-warning-heading",
                icon("exclamation-triangle"),
                span(sprintf(
                    "%d of %d cited references have no DOI in Crossref",
                    result$without_doi, result$total
                ))
            ),
            p(paste(
                "Crossref only knows about DOIs that the publisher deposited.",
                "Those references could not be checked for retraction status,",
                "so the results below may understate the true count."
            ))
        ))
    }

    NULL
}

render_references_results <- function(result) {
    if (!is.na(result$error)) {
        return(NULL)
    }

    flagged <- result$flagged
    summary_line <- p(sprintf(
        "Checked %d of %d cited references. %d flagged as retracted or expression of concern.",
        result$checked, result$total, nrow(flagged)
    ))

    if (nrow(flagged) == 0) {
        return(div(class = "rail-section", summary_line))
    }

    table <- tags$table(
        class = "doi-warning-table",
        tags$thead(
            tags$tr(
                tags$th("DOI"),
                tags$th("Retracted"),
                tags$th("Expression of Concern"),
                tags$th("Citation")
            )
        ),
        tags$tbody(
            lapply(seq_len(nrow(flagged)), function(i) {
                tags$tr(
                    tags$td(flagged$doi[[i]]),
                    tags$td(if (is.na(flagged$retract_date[[i]])) "" else format(flagged$retract_date[[i]])),
                    tags$td(if (is.na(flagged$eoc_date[[i]])) "" else format(flagged$eoc_date[[i]])),
                    tags$td(if (is.na(flagged$unstructured[[i]])) "" else flagged$unstructured[[i]])
                )
            })
        )
    )

    div(class = "rail-section", summary_line, table)
}

app_server <- function(initial_data = NULL) {
    server <- function(input, output, session) {
        editable_data <- reactiveVal(empty_study_template())
        analysis_data <- reactiveVal(NULL)
        analysis_ready <- reactiveVal(FALSE)
        analysis_ratio_scale <- reactiveVal(FALSE)
        status_cache <- reactiveVal(list())
        references_result <- reactiveVal(NULL)

        active_columns <- function(format) {
            if (identical(format, "ci")) ci_input_columns() else required_study_columns()
        }

        empty_template_for <- function(format) {
            if (identical(format, "ci")) empty_ci_template() else empty_study_template()
        }

        if (!is.null(initial_data)) {
            seeded <- tryCatch(
                normalize_study_data(initial_data),
                error = function(e) empty_study_template()
            )
            editable_data(seeded[, required_study_columns(), drop = FALSE])
        }

        observeEvent(input$input_format, {
            cols <- active_columns(input$input_format)
            dat <- editable_data()
            if (!all(cols %in% names(dat))) {
                editable_data(empty_template_for(input$input_format))
                analysis_ready(FALSE)
            }
        }, ignoreInit = TRUE)

        output$import_table <- DT::renderDT({
            cols <- active_columns(input$input_format)
            dat <- editable_data()
            if (!all(cols %in% names(dat))) {
                dat <- empty_template_for(input$input_format)
            }
            DT::datatable(
                dat[, cols, drop = FALSE],
                rownames = FALSE,
                editable = TRUE,
                options = list(pageLength = 10, lengthChange = FALSE)
            )
        })

        observeEvent(input$import_csv, {
            req(input$csv_file)

            imported <- tryCatch(
                import_study_csv(input$csv_file$datapath, ratio_scale = isTRUE(input$ratio_scale)),
                error = function(e) e
            )

            if (inherits(imported, "error")) {
                showNotification(imported$message, type = "error")
                return()
            }

            detected <- attr(imported, "input_format")
            if (is.null(detected)) detected <- "vi"

            if (detected == "ci") {
                updateRadioButtons(session, "input_format", selected = "ci")
                ci_dat <- attr(imported, "ci_data")
                if (is.null(ci_dat)) {
                    ci_dat <- empty_ci_template()
                }
                editable_data(ci_dat[, ci_input_columns(), drop = FALSE])
            } else {
                updateRadioButtons(session, "input_format", selected = "vi")
                editable_data(imported[, required_study_columns(), drop = FALSE])
            }
            analysis_ready(FALSE)
            showNotification(
                sprintf("CSV imported (%s format). You can edit values before analysis.",
                        if (detected == "ci") "95% CI" else "variance"),
                type = "message"
            )
        })

        observeEvent(input$import_table_cell_edit, {
            info <- input$import_table_cell_edit
            dat <- editable_data()

            row <- info$row
            col <- info$col + 1
            value <- info$value
            col_name <- names(dat)[col]

            if (col_name %in% c("yi", "vi", "ci_lower", "ci_upper")) {
                dat[row, col] <- suppressWarnings(as.numeric(value))
            } else {
                dat[row, col] <- as.character(value)
            }

            editable_data(dat)
            analysis_ready(FALSE)
        })

        observeEvent(input$add_row, {
            dat <- editable_data()
            if (identical(input$input_format, "ci")) {
                dat[nrow(dat) + 1, ] <- list("", NA_real_, NA_real_, NA_real_, "")
            } else {
                dat[nrow(dat) + 1, ] <- list("", NA_real_, NA_real_, "")
            }
            editable_data(dat)
            analysis_ready(FALSE)
        })

        observeEvent(input$remove_row, {
            dat <- editable_data()
            if (nrow(dat) < 1) {
                return()
            }

            dat <- dat[-nrow(dat), , drop = FALSE]
            if (nrow(dat) < 1) {
                dat <- empty_template_for(input$input_format)
            }

            editable_data(dat)
            analysis_ready(FALSE)
        })

        prepared_input <- function() {
            dat <- editable_data()
            if (identical(input$input_format, "ci")) {
                convert_ci_input_to_canonical(dat, ratio_scale = isTRUE(input$ratio_scale))
            } else {
                dat
            }
        }

        observeEvent(input$enter_analysis, {
            result <- tryCatch(
                prepare_analysis_dataset(
                    prepared_input(),
                    session = session,
                    cache = status_cache()
                ),
                error = function(e) e
            )
            if (inherits(result, "error")) {
                showNotification(result$message, type = "error")
                return()
            }

            analysis_data(result$data)
            status_cache(result$cache)
            analysis_ratio_scale(identical(input$input_format, "ci") && isTRUE(input$ratio_scale))
            analysis_ready(TRUE)

            updateCheckboxGroupInput(
                session,
                "selected_studies",
                choices = result$data$study_id,
                selected = result$data$study_id
            )
        })

        observeEvent(input$refresh_status, {
            req(analysis_ready())
            result <- tryCatch(
                prepare_analysis_dataset(
                    prepared_input(),
                    session = session,
                    cache = list(),
                    force_refresh = TRUE
                ),
                error = function(e) e
            )
            if (inherits(result, "error")) {
                showNotification(result$message, type = "error")
                return()
            }

            analysis_data(result$data)
            status_cache(result$cache)
            analysis_ratio_scale(identical(input$input_format, "ci") && isTRUE(input$ratio_scale))
            showNotification("Status refreshed.", type = "message")
        })

        output$analysis_ready <- reactive({
            analysis_ready()
        })
        outputOptions(output, "analysis_ready", suspendWhenHidden = FALSE)

        output$study_selector <- renderUI({
            req(analysis_ready())
            dat <- analysis_data()
            tagList(
                actionLink("select_all_studies", "Select All"),
                checkboxGroupInput(
                    "selected_studies",
                    "Include Studies manually:",
                    choices = dat$study_id,
                    selected = dat$study_id
                )
            )
        })

        observeEvent(input$select_all_studies, {
            req(analysis_ready())
            updateCheckboxGroupInput(
                session,
                "selected_studies",
                selected = analysis_data()$study_id
            )
        })

        observeEvent(input$highlight_all, {
            updateCheckboxInput(session, "highlight_retract", value = TRUE)
            updateCheckboxInput(session, "highlight_eoc", value = TRUE)
            updateCheckboxInput(session, "highlight_pubpeer", value = TRUE)
        })

        observeEvent(input$highlight_none, {
            updateCheckboxInput(session, "highlight_retract", value = FALSE)
            updateCheckboxInput(session, "highlight_eoc", value = FALSE)
            updateCheckboxInput(session, "highlight_pubpeer", value = FALSE)
        })

        observeEvent(input$exclude_all, {
            updateCheckboxInput(session, "remove_retract", value = TRUE)
            updateCheckboxInput(session, "remove_eoc", value = TRUE)
            updateCheckboxInput(session, "remove_pubpeer", value = TRUE)
            updateCheckboxInput(session, "remove_lookup_failed", value = TRUE)
        })

        observeEvent(input$exclude_none, {
            updateCheckboxInput(session, "remove_retract", value = FALSE)
            updateCheckboxInput(session, "remove_eoc", value = FALSE)
            updateCheckboxInput(session, "remove_pubpeer", value = FALSE)
            updateCheckboxInput(session, "remove_lookup_failed", value = FALSE)
        })

        output$timeline_ui <- renderUI({
            req(analysis_ready())
            dates <- timeline_range(analysis_data())
            sliderInput(
                "timeline",
                "Timeline (Current Date):",
                min = dates$min,
                max = dates$max,
                value = dates$max,
                timeFormat = "%Y-%m-%d"
            )
        })

        output$crossref_warning <- renderUI({
            req(analysis_ready())
            render_crossref_warning(analysis_data())
        })

        output$crossref_lookup_legend <- renderUI({
            req(analysis_ready())
            if (is.null(crossref_failed_rows(analysis_data()))) {
                return(NULL)
            }

            div(class = "legend-item", span(class = "dot lookup-failed"), "DOI Lookup Failed")
        })

        filtered_data <- reactive({
            req(analysis_ready(), input$timeline)
            filter_studies(
                dat = analysis_data(),
                selected_studies = input$selected_studies,
                timeline = input$timeline,
                remove_retract = isTRUE(input$remove_retract),
                remove_eoc = isTRUE(input$remove_eoc),
                remove_pubpeer = isTRUE(input$remove_pubpeer),
                remove_lookup_failed = isTRUE(input$remove_lookup_failed),
                pubpeer_threshold = input$pubpeer_threshold
            )
        })

        meta_model <- reactive({
            fit_meta_model(filtered_data(), model = if (is.null(input$model_type)) "random" else input$model_type)
        })

        meta_model_full <- reactive({
            req(analysis_ready())
            fit_meta_model(analysis_data(), model = if (is.null(input$model_type)) "random" else input$model_type)
        })

        output$forest_plot <- renderPlot({
            req(analysis_ready(), input$timeline)
            plot_forest_status(
                dat = filtered_data(),
                res_filtered = meta_model(),
                res_full = meta_model_full(),
                timeline = input$timeline,
                highlight_retract = isTRUE(input$highlight_retract),
                highlight_eoc = isTRUE(input$highlight_eoc),
                highlight_pubpeer = isTRUE(input$highlight_pubpeer),
                pubpeer_threshold = input$pubpeer_threshold,
                show_original_model = isTRUE(input$remove_retract) ||
                    isTRUE(input$remove_eoc) ||
                    isTRUE(input$remove_pubpeer),
                ratio_scale = isTRUE(analysis_ratio_scale())
            )
        })

        output$download_plot <- downloadHandler(
            filename = function() {
                paste0("forest_plot_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png")
            },
            content = function(file) {
                dat <- filtered_data()
                png(file, width = 1200, height = forest_plot_height(nrow(dat)), res = 96)
                on.exit(dev.off(), add = TRUE)

                plot_forest_status(
                    dat = dat,
                    res_filtered = meta_model(),
                    res_full = meta_model_full(),
                    timeline = input$timeline,
                    highlight_retract = isTRUE(input$highlight_retract),
                    highlight_eoc = isTRUE(input$highlight_eoc),
                    highlight_pubpeer = isTRUE(input$highlight_pubpeer),
                    pubpeer_threshold = input$pubpeer_threshold,
                    show_original_model = isTRUE(input$remove_retract) ||
                        isTRUE(input$remove_eoc) ||
                        isTRUE(input$remove_pubpeer),
                    ratio_scale = isTRUE(analysis_ratio_scale())
                )
            }
        )

        output$download_data <- downloadHandler(
            filename = function() {
                paste0("retracted_studies_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
            },
            content = function(file) {
                write.csv(filtered_data(), file, row.names = FALSE)
            }
        )

        observeEvent(input$copy_flagged_dois, {
            req(analysis_ready(), input$timeline)
            dat <- filtered_data()
            threshold <- if (is.null(input$pubpeer_threshold)) 1L else as.integer(input$pubpeer_threshold)

            is_flagged <- (!is.na(dat$retract_date) & dat$retract_date <= input$timeline) |
                (!is.na(dat$eoc_date) & dat$eoc_date <= input$timeline) |
                (!is.na(dat$pubpeer_comments) & dat$pubpeer_comments >= threshold)

            flagged <- dat$doi[is_flagged]
            flagged <- flagged[!is.na(flagged) & nzchar(flagged)]

            if (length(flagged) == 0) {
                showNotification("No flagged DOIs in current view.", type = "message")
                return()
            }

            session$sendCustomMessage("copy-to-clipboard", paste(flagged, collapse = "\n"))
            showNotification(
                sprintf("Copied %d DOI(s) to clipboard.", length(flagged)),
                type = "message"
            )
        })

        observeEvent(input$check_references, {
            doi <- input$parent_doi
            if (is.null(doi) || trimws(doi) == "") {
                showNotification("Enter a DOI to check its references.", type = "warning")
                return()
            }

            result <- tryCatch(
                check_references_retraction_status(doi, session = session),
                error = function(e) {
                    list(
                        flagged = data.frame(
                            doi = character(),
                            retract_date = as.Date(character()),
                            eoc_date = as.Date(character()),
                            unstructured = character(),
                            stringsAsFactors = FALSE
                        ),
                        checked = 0L,
                        total = 0L,
                        without_doi = 0L,
                        error = conditionMessage(e)
                    )
                }
            )
            references_result(result)

            if (is.na(result$error)) {
                showNotification(
                    sprintf("Checked %d references; %d flagged.", result$checked, nrow(result$flagged)),
                    type = "message"
                )
            }
        })

        output$references_warning <- renderUI({
            req(references_result())
            render_references_warning(references_result())
        })

        output$references_results <- renderUI({
            req(references_result())
            render_references_results(references_result())
        })

        output$stats_summary <- renderTable({
            req(analysis_ready())
            summarize_meta_model(meta_model(), ratio_scale = isTRUE(analysis_ratio_scale()))
        })
    }
}
