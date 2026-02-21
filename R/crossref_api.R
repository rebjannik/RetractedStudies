get_dates <- function(res, updates){
    if (!is.null(updates)) {
        for (update in updates) {
            u_type <- update$type
            u_date_parts <- update$updated$`date-parts`[[1]]

            # Ensure date parts exist
            if (!is.null(u_date_parts) && length(u_date_parts) >= 3) {
                u_date_str <- sprintf("%04d-%02d-%02d", u_date_parts[[1]], u_date_parts[[2]], u_date_parts[[3]])

                retraction_keywords <- c("retract", "removal", "withdraw", "cancelled", "redact")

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

            # Check update-to, and updated-by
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
