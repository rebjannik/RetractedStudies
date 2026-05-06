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

app_server <- function(initial_data = NULL) {
    server <- function(input, output, session) {
        editable_data <- reactiveVal(empty_study_template())
        analysis_data <- reactiveVal(NULL)
        analysis_ready <- reactiveVal(FALSE)
        status_cache <- reactiveVal(list())

        if (!is.null(initial_data)) {
            seeded <- tryCatch(
                normalize_study_data(initial_data),
                error = function(e) empty_study_template()
            )
            editable_data(seeded[, required_study_columns(), drop = FALSE])
        }

        output$import_table <- DT::renderDT({
            DT::datatable(
                editable_data()[, required_study_columns(), drop = FALSE],
                rownames = FALSE,
                editable = TRUE,
                options = list(pageLength = 10, lengthChange = FALSE)
            )
        })

        observeEvent(input$import_csv, {
            req(input$csv_file)

            imported <- tryCatch(
                import_study_csv(input$csv_file$datapath),
                error = function(e) e
            )

            if (inherits(imported, "error")) {
                showNotification(imported$message, type = "error")
                return()
            }

            editable_data(imported[, required_study_columns(), drop = FALSE])
            analysis_ready(FALSE)
            showNotification("CSV imported. You can edit values in the table before analysis.", type = "message")
        })

        observeEvent(input$import_table_cell_edit, {
            info <- input$import_table_cell_edit
            dat <- editable_data()

            row <- info$row
            col <- info$col + 1
            value <- info$value
            col_name <- names(dat)[col]

            if (col_name %in% c("yi", "vi")) {
                dat[row, col] <- suppressWarnings(as.numeric(value))
            } else {
                dat[row, col] <- as.character(value)
            }

            editable_data(dat)
            analysis_ready(FALSE)
        })

        observeEvent(input$add_row, {
            dat <- editable_data()
            dat[nrow(dat) + 1, ] <- list("", NA_real_, NA_real_, "")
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
                dat <- empty_study_template()
            }

            editable_data(dat)
            analysis_ready(FALSE)
        })

        observeEvent(input$enter_analysis, {
            result <- tryCatch(
                prepare_analysis_dataset(
                    editable_data(),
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
                    editable_data(),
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
            fit_meta_model(filtered_data())
        })

        meta_model_full <- reactive({
            req(analysis_ready())
            fit_meta_model(analysis_data())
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
                    isTRUE(input$remove_pubpeer)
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
                        isTRUE(input$remove_pubpeer)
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

        output$stats_summary <- renderTable({
            req(analysis_ready())
            summarize_meta_model(meta_model())
        })
    }
}
