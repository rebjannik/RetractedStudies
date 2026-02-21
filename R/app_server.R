app_server <- function(data) {
    server <- function(input, output, session) {
        # A. Render the Checkboxes dynamically based on input data
        output$study_selector <- renderUI({
            checkboxGroupInput("selected_studies",
                "Include Studies manually:",
                choices = data$study_id,
                selected = data$study_id
            ) # Select all by default
        })

        # B. Reactive: Filter the data based on checkboxes
        filtered_data <- reactive({
            req(input$selected_studies) # Ensure at least one is selected
            dat <- data %>% filter(study_id %in% input$selected_studies)

            # Remove Retracted based on timeline
            if (isTRUE(input$remove_retract)) {
                # Keep if NO retraction date OR retraction date is in the future relative to timeline
                dat <- filter(dat, is.na(retract_date) | retract_date > input$timeline)
            }

            # Remove EoC based on timeline
            if (isTRUE(input$remove_eoc)) {
                # Keep if NO EoC date OR EoC date is in the future relative to timeline
                dat <- filter(dat, is.na(eoc_date) | eoc_date > input$timeline)
            }

            dat
        })

        # C. Reactive: Calculate the Meta-Analysis
        meta_model <- reactive({
            fit_meta_model(filtered_data())
        })

        meta_model_full <- reactive({
            fit_meta_model(data)
        })

        # D. Render the Forest Plot
        output$forest_plot <- renderPlot({
            # Get the model
            dat <- filtered_data()
            res_filtered <- meta_model()
            res_full <- meta_model_full()

            if (is.null(res_filtered)) {
                return(NULL)
            }

            row_count <- nrow(dat)

            # Color logic
            # Default color
            row_cols <- rep("black", row_count)

            # 1. Apply Orange for Expression of Concern (EoC)
            # Logic: If Highlight is ON AND EoC date exists AND EoC date is before timeline
            if (isTRUE(input$highlight_eoc)) {
                is_eoc <- !is.na(dat$eoc_date) & dat$eoc_date <= input$timeline
                row_cols[is_eoc] <- "#FFA500" # Orange
            }

            # 2. Apply Red for Retraction (Overwrites EoC if both are present)
            # Logic: If Highlight is ON AND Retract date exists AND Retract date is before timeline
            if (isTRUE(input$highlight_retract)) {
                is_retracted <- !is.na(dat$retract_date) & dat$retract_date <= input$timeline
                row_cols[is_retracted] <- "#FF0000" # Red
            }

            # Draw forest plot
            forest(res_filtered,
                header = TRUE,
                # rows = study_rows,
                xlab = "Effect Size",
                main = "Meta-Analysis Status Monitor",
                # mlab = "Updated model (retracted removed)",
                colout = row_cols,
                ylim = c(-3, row_count + 3), # Added space for legend
                addfit = FALSE
                # fg = row_cols
            )

            addpoly(res_filtered,
                row = 0,
                mlab = "Current Model (Filtered)",
                col = "black",
                border = "black"
            )

            if (isTRUE(input$remove_retract) || isTRUE(input$remove_eoc)) {
                addpoly(res_full,
                    row = -1,
                    mlab = "Original Model (All Studies)",
                    col = "gray",
                    border = "gray",
                    lty = "dotted"
                )
            }

            # Add Legend
            legend("topleft",
                legend = c("Retracted", "Expression of Concern", "Active"),
                fill = c("red", "orange", "black"),
                bty = "n", cex = 0.8
            )
        })

        # E. Render Summary Stats
        output$stats_summary <- renderTable({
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
