source("R/crossref_api.R")
source("R/meta_analysis.R")
source("R/timeline.R")
source("R/app_ui.R")
source("R/app_server.R")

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

    # Get date of retraction or eoc from updates list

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

    print(data) # for debugging purposes
    
    dates <- timeline_range(data)
    min_date <- dates$min
    max_date <- dates$max

    # 4. Launch the App
    shinyApp(ui = app_ui(dates$min, dates$max), server = app_server(data))
}

# Run the app when this script is executed
if (!interactive()) {
    # Temporary example data used for testing
    # OBS! Vi borde behålla så många DOIs här som möjligt för att täcka så många fall som möjligt.
    # Också bra att skriva en kommentar som beskriver fallet, typ som vi redan har gjort.
    data <- data.frame(
        study_id = paste("Study", 1:6),
        yi = c(0.2, 0.5, -0.1, 0.3, 0.4, 0.1),
        vi = c(0.01, 0.02, 0.015, 0.01, 0.01, 0.03),
        doi = c(
            "10.1155/2022/3619308", # Retracted (updated-by)
            "10.1177/17588359231172420", # Retracted (update-to)
            "10.1016/j.jbi.2008.05.006", # Normal
            "10.1073/pnas.1602418113", # Isn't found on crossref as of 21/02/2026
            "10.1371/journal.pgen.1010706", # Only an expression of concern (EOC) as of 21/02/2026
            "10.2147/ott.s280912" # Both retracted and eoc
        )
    )
    run_retractor_app(data)
}
