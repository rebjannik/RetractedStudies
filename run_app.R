#' Run the retractor App
#'
#' Launches a Shiny application to visualize and retract studies from a forest plot.
#'
#' @param data A dataframe containing columns 'study_id', 'yi', 'vi', and optionally 'doi'.
#' @import shiny
#' @import metafor
#' @import dplyr
#' @import httr2
#' @export
run_retractor_app <- function(data = NULL) {
    # Load required libraries
    library(shiny)
    library(metafor)
    library(dplyr)
    library(httr2)

    # TODO:
    # [] check if data formatted properly
    # [x] if retraction occurred, find date, and if no date found set date to NA

    # Get retraction date from DOI
    get_status_dates <- function(doi) {
        # Initialize dates as NA
        # Jag har kedjat requesten i en try catch för att hantera runtime errors
        res <- list(retract_date = NA, eoc_date = NA)

        # Safe wrapper to handle API errors without crashing app
        tryCatch(
            {
                # Check if DOI is valid string
                if (is.na(doi) || doi == "") {
                    return(res)
                }

                req <- request(paste0("https://api.crossref.org/works/", doi))
                resp <- req_perform(req)
                metadata <- resp_body_json(resp) # nu borde jsonen vara formatterad för att man ska kunna jobba med den.

                # Check update-to
                update_to <- metadata$message$`update-to`
                updated_by <- metadata$message$`updated-by`

                res <- get_dates(res, update_to) # try getting date for update-to field
                res <- get_dates(res, updated_by) # try getting date for updated-by field
            },
            error = function(e) {
                # light warning to keep the console clean, but verbose is possible
                warning(paste("Failed to fetch DOI:", doi))
            }
        )

        return(res)
    }

    # Get date of retraction or eoc from updates list
    get_dates <- function(res, updates){
        if (!is.null(updates)) {
            for (update in updates) {
                u_type <- update$type
                u_date_parts <- update$updated$`date-parts`[[1]]

                # Ensure date parts exist
                if (!is.null(u_date_parts) && length(u_date_parts) >= 3) {
                    u_date_str <- sprintf("%04d-%02d-%02d", u_date_parts[[1]], u_date_parts[[2]], u_date_parts[[3]])

                    retraction_keywords <- c("retract", "removal", "withdraw", "cancelled", "redact")

                    # We assume that an article cannot be retracted and have an expression of concern simultaneously.

                    # Check for Retraction
                    if (grepl(paste(retraction_keywords, collapse = "|"), u_type, ignore.case = TRUE)) {
                        res$retract_date <- u_date_str
                    }
                    # Check for Expression of Concern
                    else if (grepl("concern", u_type, ignore.case = TRUE)) {
                        res$eoc_date <- u_date_str
                    }
                }
            }
        }

        return (res)
    }

    # 1. Handle data input (use dummy data if none provided)
    if (is.null(data)) {
        message("No data provided. Using dummy data.")
        data <- data.frame(
            study_id = paste("Study", 1:10),
            yi = c(0.2, 0.5, -0.1, 0.3, 0.8, 0.1, -0.2, 0.4, 0.6, 0.05),
            vi = c(0.01, 0.02, 0.015, 0.01, 0.03, 0.01, 0.02, 0.01, 0.025, 0.01),
            retract_date = as.Date(c(NA, "2021-09-01", NA, NA, "2023-06-11", "2025-03-02", NA, NA, NA, NA)),
            eoc_date = as.Date(c(NA, NA, "2020-05-15", NA, "2022-01-01", NA, "2021-01-31", NA, NA, NA))
        )
    } else {
        # Real data processing
        message("Fetching status from CrossRef (this may take a moment)...")

        # Initialize columns
        n <- nrow(data)
        retract_dates <- rep(NA, n)
        eoc_dates <- rep(NA, n)

        # Use standard text progress bar instead of Shiny withProgress
        pb <- txtProgressBar(min = 0, max = n, style = 3)

        # loopa för varje DOI
        for (i in 1:n) {
            if (!is.null(data$doi[i]) && !is.na(data$doi[i]) && data$doi[i] != "") {
                info <- get_status_dates(data$doi[i])
                retract_dates[i] <- info$retract_date
                eoc_dates[i] <- info$eoc_date
            }
            setTxtProgressBar(pb, i)
        }
        close(pb)

        data$retract_date <- as.Date(retract_dates)
        data$eoc_date <- as.Date(eoc_dates)
    }

    print(data)

    # Calculate Timeline Range
    all_dates <- c(data$retract_date, data$eoc_date)
    all_dates <- all_dates[!is.na(all_dates)]

    if (length(all_dates) > 0) {
        min_date <- min(all_dates)
        max_date <- max(all_dates)
        min_date <- seq.Date(min_date, by = "-1 month", length.out = 2)[2]
    } else {
        min_date <- Sys.Date() - 365
        max_date <- Sys.Date()
    }

    # 2. Define UI
    ui <- fluidPage(
        titlePanel("Forest Plot Retractor & EoC"),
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
                sliderInput(
                    "timeline",
                    "Timeline (Current Date):",
                    min = min_date,
                    max = max_date,
                    value = max_date, # Default to showing latest status
                    timeFormat = "%Y-%m-%d"
                ),
                hr(),
                tableOutput("stats_summary")
            ),
            mainPanel(
                plotOutput("forest_plot", height = "600px")
            )
        )
    )

    # 3. Define Server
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
            dat <- filtered_data()
            if (nrow(dat) < 1) {
                return(NULL)
            }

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

    # 4. Launch the App
    shinyApp(ui, server)
}

# Run the app when this script is executed
if (!interactive()) {
    # Temporary example data used for testing
    data <- data.frame(
        study_id = paste("Study", 1:4),
        yi = c(0.2, 0.5, -0.1, 0.3),
        vi = c(0.01, 0.02, 0.015, 0.01),
        doi = c(
            "10.1155/2022/3619308", # Retracted (updated-by)
            "10.1177/17588359231172420", # Retracted (update-to)
            "10.1016/j.jbi.2008.05.006", # Normal
            "10.1073/pnas.1602418113" # Has Concern/Retraction history
        )
    )
    run_retractor_app(data)
}
