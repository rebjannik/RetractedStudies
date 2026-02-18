#' Run the retractor App
#'
#' Launches a Shiny application to visualize and retract studies from a forest plot.
#'
#' @param data A dataframe containing columns 'study_id', 'yi', and 'vi'.
#' @import shiny
#' @import metafor
#' @import dplyr
#' @export
run_retractor_app <- function(data) {
    # Load required libraries
    library(shiny)
    library(metafor)
    library(dplyr)
    library(httr2)

    # TODO:
    # [x] hitta http get requester i R
    # [x] take in (study_id, yi, vi, doi)
    # [] check if data formatted properly
    # [x] if retraction occurred, find date, and if no date found set date to NA

    # Get retraction date from DOI
    get_retraction_info <- function(doi) {
        resp <- req_perform(request(paste0("https://api.crossref.org/works/", doi)))

        metadata <- resp_body_json(resp) # nu borde jsonen vara formatterad för att man ska kunna jobba med den.

        update_to <- metadata$message$`update-to` # tar fram update-to sektionen
        updated_by <- metadata$message$`updated-by` # tar fram updated-by sektionen

        # implement more keywords: removal, removed, cancelled, withdrawn, 
        if (!is.null(update_to) && isTRUE(grepl("retract", update_to[[1]]$type, ignore.case = TRUE))) {
            date_from_json <- update_to[[1]]$updated$`date-parts`[[1]]
            retract_date[i] <- sprintf("%04d-%02d-%02d", date_from_json[[1]], date_from_json[[2]], date_from_json[[3]])
        } else if (!is.null(updated_by) && isTRUE(grepl("retract", updated_by[[1]]$type, ignore.case = TRUE))) {
            date_from_json <- updated_by[[1]]$updated$`date-parts`[[1]]
            retract_date[i] <- sprintf("%04d-%02d-%02d", date_from_json[[1]], date_from_json[[2]], date_from_json[[3]])
        }
    }

    # 1. Handle data input (use dummy data if none provided)
    if (is.null(data)) {
        message("No data provided. Using dummy data.")
        data <- data.frame(
            study_id = paste("Study", 1:10),
            yi = c(0.2, 0.5, -0.1, 0.3, 0.8, 0.1, -0.2, 0.4, 0.6, 0.05), # effect size from study i - mitten grejen
            vi = c(0.01, 0.02, 0.015, 0.01, 0.03, 0.01, 0.02, 0.01, 0.025, 0.01), # sampling variance (confidence interval) - whiskers
            retract_date = as.Date(c(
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
    } else {
        # Validate input data structure and lengths
        required_cols <- c("study_id", "yi", "vi", "doi")
        if (!all(required_cols %in% colnames(data))) {
            # stop("Input data must contain columns: study_id, yi, vi, and doi.")
        }

        n <- length(data$study_id)
        if (length(data$yi) != n || length(data$vi) != n || length(data$doi) != n) {
            # stop("Columns study_id, yi, vi, and doi must all have the same length.")
        }

        print("data after changing dois to retraction dates")
        print(data)

        # (study_id, yi, vi, retract_date)
        retract_date <- as.Date(rep(NA, length(data$doi)))

        # loopa för varje DOI
        for (i in 1:length(data$doi)) {
            doi <- data$doi[i]

            retract_date[i] <- get_retraction_info(doi)
        }

        # new data with retract_date instead of doi
        data <- data.frame(data$study_id, data$yi, data$vi, retract_date)
        colnames(data) <- sub("^data\\.", "", colnames(data))
        # TODO: find better readable renamer function
        
    }

    print("data after changing dois to retraction dates")
    print(data)

    min_retract <- min(data$retract_date, na.rm = TRUE)
    max_retract <- max(data$retract_date, na.rm = TRUE)

    min_retract <- seq.Date(min_retract, by = "-1 month", length.out = 2)[2]

    # 2. Define UI
    ui <- fluidPage(
        titlePanel("Forest Plot retractor"),
        sidebarLayout(
            sidebarPanel(
                h4("Manage Studies"),
                helpText("Uncheck a study to retract it from the meta-analysis."),

                # This checkbox group is dynamic based on the data
                uiOutput("study_selector"),
                checkboxInput(
                    "highlight_retract",
                    "Highlight retracted Studies",
                    value = FALSE
                ),
                checkboxInput(
                    "remove_retract",
                    "Remove retracted Studies",
                    value = FALSE
                ),
                sliderInput(
                    "timeline",
                    "Timeline (Current Date):",
                    min_retract, # min value
                    max_retract, # max value
                    min_retract, # start value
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

            if (isTRUE(input$remove_retract)) {
                dat <- filter(dat, is.na(retract_date) | retract_date > input$timeline)
            }

            dat
        })

        # C. Reactive: Calculate the Meta-Analysis
        meta_model <- reactive({
            dat <- filtered_data()
            # Using metafor's rma (Random-Effects Model)
            rma(yi = yi, vi = vi, data = dat, slab = study_id)
        })

        meta_model_full <- reactive({
            # Using metafor's rma (Random-Effects Model)
            rma(yi = yi, vi = vi, data = data, slab = study_id)
        })

        # D. Render the Forest Plot
        output$forest_plot <- renderPlot({
            # Get the model
            dat <- filtered_data()

            res_filtered <- meta_model()
            res_full <- meta_model_full()

            row_count <- nrow(dat)

            row_cols <- rep("black", row_count)

            if (isTRUE(input$highlight_retract) && !isTRUE(input$remove_retract)) {
                row_cols[!is.na(dat$retract_date) & dat$retract_date <= input$timeline] <- "#FF0000"
            }

            study_rows <- row_count:1

            # Draw forest plot
            forest(res_filtered,
                header = TRUE,
                # rows = study_rows,
                xlab = "Effect Size",
                main = "Meta-Analysis (retracted)",
                # mlab = "Updated model (retracted removed)",
                colout = row_cols,
                ylim = c(-3, row_count + 2),
                addfit = FALSE,
                # fg = row_cols
            )

            addpoly(res_filtered,
                row = 0,
                mlab = "Updated model (retracted removed)",
                col = "black",
                border = "black"
            )

            if (isTRUE(input$remove_retract)) {
                addpoly(res_full,
                    row = -1,
                    mlab = "Original model (all studies)",
                    col = "red",
                    border = "red"
                )
            }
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
    # Temporary example data used for testing
    data <- data.frame(
        study_id = paste("Study", 1:4),
        yi = c(0.2, 0.5, -0.1, 0.3),
        vi = c(0.01, 0.02, 0.015, 0.012),
        doi = c(
            "10.1155/2022/3619308",
            "10.3109/02656736.2012.706729",
            "10.1039/c6tb02289h",
            "10.1016/j.ijscr.2024.110282"
        )
    )

    run_retractor_app(data)
}
