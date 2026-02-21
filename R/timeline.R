timeline_range <- function(data) {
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

    list(min = min_date, max = max_date)
}
