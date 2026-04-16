app_server <- function(initial_data = NULL) {
    server <- function(input, output, session) {
        `%||%` <- function(x, y) if (!is.null(x)) x else y
        editable_data <- reactiveVal(empty_study_template())
        analysis_data <- reactiveVal(NULL)
        analysis_ready <- reactiveVal(FALSE)

        if (!is.null(initial_data)) {
            seeded <- tryCatch(
                normalize_study_data(initial_data),
                error = function(e) empty_study_template()
            )
            editable_data(seeded)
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
            normalized <- tryCatch(
                normalize_study_data(editable_data()),
                error = function(e) e
            )
            if (inherits(normalized, "error")) {
                showNotification(normalized$message, type = "error")
                return()
            }

            check <- validate_study_data(normalized)
            if (!isTRUE(check$valid)) {
                showNotification(check$message, type = "error")
                return()
            }

            normalized$study_id <- make.unique(normalized$study_id, sep = "_")
            enriched <- fetch_status_dates_for_dataset(normalized, session = session)
            enriched <- fetch_pubpeer_comments(enriched, session = session)
            analysis_data(enriched)
            analysis_ready(TRUE)

            updateCheckboxGroupInput(
                session,
                "selected_studies",
                choices = enriched$study_id,
                selected = enriched$study_id
            )
        })

        output$analysis_ready <- reactive({
            analysis_ready()
        })
        outputOptions(output, "analysis_ready", suspendWhenHidden = FALSE)

        output$study_selector <- renderUI({
            req(analysis_ready())
            dat <- analysis_data()
            checkboxGroupInput(
                "selected_studies",
                "Include Studies manually:",
                choices = dat$study_id,
                selected = dat$study_id
            )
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

        filtered_data <- reactive({
            req(analysis_ready(), input$timeline)

            dat <- analysis_data()

            selected <- input$selected_studies
            if (is.null(selected) || length(selected) == 0) {
                return(dat[0, , drop = FALSE])
            }

            dat <- dat %>% dplyr::filter(study_id %in% selected)

            if (isTRUE(input$remove_retract)) {
                dat <- dplyr::filter(dat, is.na(retract_date) | retract_date > input$timeline)
            }

            if (isTRUE(input$remove_eoc)) {
                dat <- dplyr::filter(dat, is.na(eoc_date) | eoc_date > input$timeline)
            }

            if (isTRUE(input$remove_pubpeer)) {
                threshold <- input$pubpeer_threshold %||% 1
                dat <- dplyr::filter(dat, pubpeer_comments < threshold)
            }

            dat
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

            dat <- filtered_data()
            if (nrow(dat) < 1) {
                plot.new()
                text(0.5, 0.5, "No studies selected")
                return()
            }

            res_filtered <- meta_model()
            res_full <- meta_model_full()
            if (is.null(res_filtered)) {
                return()
            }

            row_count <- nrow(dat)
            row_cols <- rep("black", row_count)

            if (isTRUE(input$highlight_eoc)) {
                is_eoc <- !is.na(dat$eoc_date) & dat$eoc_date <= input$timeline
                row_cols[is_eoc] <- "#FFA500"
            }

            if (isTRUE(input$highlight_retract)) {
                is_retracted <- !is.na(dat$retract_date) & dat$retract_date <= input$timeline
                row_cols[is_retracted] <- "#FF0000"
            }

            # Build per-row label colors
            label_cols <- rep("black", row_count)
            if (isTRUE(input$highlight_pubpeer)) {
                threshold <- input$pubpeer_threshold %||% 1
                is_pubpeer <- dat$pubpeer_comments >= threshold
                label_cols[is_pubpeer] <- "#3CB371"
            }

            # Pad slab with spaces so forest() calculates correct margins,
            # but the visible text is blank — we draw labels ourselves
            slab_widths <- nchar(dat$study_id)
            blank_slab <- sapply(slab_widths, function(n) paste(rep(" ", n), collapse = ""))

            forest(
                res_filtered,
                header = TRUE,
                xlab = "Effect Size",
                main = "Meta-Analysis Status Monitor",
                colout = row_cols,
                ylim = c(-3, row_count + 3),
                addfit = FALSE,
                slab = blank_slab
            )

            par(xpd = NA)

            # Draw all study labels with per-row colors
            usr <- par("usr")
            for (r in seq_len(row_count)) {
                y_pos <- row_count + 1 - r
                text(usr[1], y_pos, dat$study_id[r],
                     pos = 4, col = label_cols[r])
            }

            addpoly(
                res_filtered,
                row = 0,
                mlab = "Current Model (Filtered)",
                col = "black",
                border = "black"
            )

            if (isTRUE(input$remove_retract) || isTRUE(input$remove_eoc) || isTRUE(input$remove_pubpeer)) {
                addpoly(
                    res_full,
                    row = -1,
                    mlab = "Original Model (All Studies)",
                    col = "gray",
                    border = "gray",
                    lty = "dotted"
                )
            }
        })

        output$download_plot <- downloadHandler(
            filename = function() {
                paste0("forest_plot_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png")
            },
            content = function(file) {
                dat <- filtered_data()
                res_filtered <- meta_model()
                res_full <- meta_model_full()

                row_count <- nrow(dat)
                plot_height <- max(600, row_count * 40 + 200)
                png(file, width = 1200, height = plot_height, res = 96)

                row_cols <- rep("black", row_count)

                if (isTRUE(input$highlight_eoc)) {
                    is_eoc <- !is.na(dat$eoc_date) & dat$eoc_date <= input$timeline
                    row_cols[is_eoc] <- "#FFA500"
                }

                if (isTRUE(input$highlight_retract)) {
                    is_retracted <- !is.na(dat$retract_date) & dat$retract_date <= input$timeline
                    row_cols[is_retracted] <- "#FF0000"
                }

                label_cols <- rep("black", row_count)
                if (isTRUE(input$highlight_pubpeer)) {
                    threshold <- input$pubpeer_threshold %||% 1
                    is_pubpeer <- dat$pubpeer_comments >= threshold
                    label_cols[is_pubpeer] <- "#3CB371"
                }

                slab_widths <- nchar(dat$study_id)
                blank_slab <- sapply(slab_widths, function(n) paste(rep(" ", n), collapse = ""))

                forest(
                    res_filtered,
                    header = TRUE,
                    xlab = "Effect Size",
                    main = "Meta-Analysis Status Monitor",
                    colout = row_cols,
                    ylim = c(-3, row_count + 3),
                    addfit = FALSE,
                    slab = blank_slab
                )

                par(xpd = NA)

                usr <- par("usr")
                for (r in seq_len(row_count)) {
                    y_pos <- row_count + 1 - r
                    text(usr[1], y_pos, dat$study_id[r],
                         pos = 4, col = label_cols[r])
                }

                addpoly(
                    res_filtered,
                    row = 0,
                    mlab = "Current Model (Filtered)",
                    col = "black",
                    border = "black"
                )

                if (isTRUE(input$remove_retract) || isTRUE(input$remove_eoc) || isTRUE(input$remove_pubpeer)) {
                    addpoly(
                        res_full,
                        row = -1,
                        mlab = "Original Model (All Studies)",
                        col = "gray",
                        border = "gray",
                        lty = "dotted"
                    )
                }

                dev.off()
            }
        )

        output$stats_summary <- renderTable({
            req(analysis_ready())
            res <- meta_model()
            if (is.null(res)) {
                return(data.frame(Message = "No studies selected"))
            }

            data.frame(
                Metric = c("Pooled Estimate", "I^2 (Heterogeneity)", "P-value"),
                Value = c(
                    sprintf("%.3f", res$b),
                    sprintf("%.1f%%", res$I2),
                    sprintf("%.3f", res$pval)
                )
            )
        })
    }
}
