#' Run the Redactor App
#'
#' Launches a Shiny application to visualize and redact studies from a forest plot.
#'
#' @param data A dataframe containing columns 'study_id', 'yi', and 'vi'.
#' @import shiny
#' @import metafor
#' @import dplyr
#' @export
run_redactor_app <- function(data = NULL) {

  # Load required libraries
    library(shiny)
    library(metafor)
    library(dplyr)
    library(httr2)

    # TODO: 
    # [x] hitta http get requester i R
    # [] take in (study_id, yi, and vi, doi)
    # [] check if data formatted properly
    # [] if retraction occurred, find date, and if no date found set date to beginning of time
    # []

    # 1. Handle data input (use dummy data if none provided)
    if (is.null(data)) {
        message("No data provided. Using dummy data.")
        data <- data.frame(
            study_id = paste("Study", 1:10),
            yi = c(0.2, 0.5, -0.1, 0.3, 0.8, 0.1, -0.2, 0.4, 0.6, 0.05), # effect size from study i - mitten grejen
            vi = c(0.01, 0.02, 0.015, 0.01, 0.03, 0.01, 0.02, 0.01, 0.025, 0.01), # sampling variance (confidence interval) - whiskers
			redact_date = as.Date(c(
				NA,
				"2021-09-01",
				NA,
				NA,
				"2023-06-11",
				"2025-03-02",
				"2021-01-31",
				NA,
				"2019-03-01",
				NA
			))
        )
    }
    else {
        doi <- "10.1155/2022/3619308"

        get_retraction_info <- function(doi) {
            resp <- req_perform(request(paste0("https://api.crossref.org/works/", doi)))

            metadata <- resp_body_json(resp) # nu borde jsonen vara formatterad för att man ska kunna jobba med den.

            updated_by <- metadata$message$`updated-by` # tar fram updated by sektionen
        }
    }

    min_redact <- min(data$redact_date, na.rm = TRUE)
    max_redact <- max(data$redact_date, na.rm = TRUE)

    min_redact <- seq.Date(min_redact, by = "-1 month", length.out = 2)[2]

    # 2. Define UI
    ui <- fluidPage(
        titlePanel("Forest Plot Redactor"),

        sidebarLayout(
            sidebarPanel(
                h4("Manage Studies"),
                helpText("Uncheck a study to redact it from the meta-analysis."),
                
                # This checkbox group is dynamic based on the data
                uiOutput("study_selector"),
		
				checkboxInput(
					"highlight_redact",
					"Highlight Redacted Studies",
					value = FALSE
				),

				checkboxInput(
					"remove_redact",
					"Remove Redacted Studies",
					value = FALSE
				),

				sliderInput(
					"timeline",
					"Timeline (Current Date):",
					min_redact, # min value
					max_redact, # max value
					min_redact, # start value
					timeFormat = "%Y-%m-%d"
				),

				hr(),
				tableOutput("stats_summary")
            ),

            mainPanel(
                # The Plot
                plotOutput("forest_plot", height = "600px")
            )
        )
    )

    # 3. Define Server
    server <- function(input, output, session) {

        # A. Render the Checkboxes dynamically based on input data
        output$study_selector <- renderUI({
            checkboxGroupInput("selected_studies", 
				"Include Studies:", 
				choices = data$study_id, 
				selected = data$study_id
			) # Select all by default
        })

        # B. Reactive: Filter the data based on checkboxes
        filtered_data <- reactive({
            req(input$selected_studies) # Ensure at least one is selected

            dat <- data %>% filter(study_id %in% input$selected_studies)

			if (isTRUE(input$remove_redact)) {
					dat <- filter(dat, is.na(redact_date) | redact_date > input$timeline)
			}

			dat
        })

        # C. Reactive: Calculate the Meta-Analysis
        meta_model <- reactive({
            dat <- filtered_data()
            # Using metafor's rma (Random-Effects Model)
            rma(yi = yi, vi = vi, data = dat, slab = study_id)
        })

        # D. Render the Forest Plot
        output$forest_plot <- renderPlot({
            # Get the model
			dat <- filtered_data()
            res <- meta_model()
            
			row_cols <- rep("black", nrow(dat))

			if (isTRUE(input$highlight_redact) && !isTRUE(input$remove_redact)) {
				row_cols[!is.na(dat$redact_date) & dat$redact_date <= input$timeline] = "#FF0000"
			}

            # Draw forest plot
            forest(res, 
				header = TRUE, 
				xlab = "Effect Size",
				main = "Meta-Analysis (Redacted)",
				colout = row_cols
				#fg = row_cols

			)

        })
        
        # E. Render Summary Stats
        output$stats_summary <- renderTable({
            res <- meta_model()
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

    # 4. Launch the App
    shinyApp(ui, server)
}


# Run the app when this script is executed
if (!interactive()) {
    run_redactor_app()
}
