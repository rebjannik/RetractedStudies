#' Extract status dates from Crossref update entries
#'
#' @param res A list being populated with status fields, including
#'   `retract_date` and `eoc_date`.
#' @param updates A Crossref `update-to` or `updated-by` structure.
#'
#' @details
#' The parser looks for retraction-like keywords in Crossref update types and
#' treats any type containing "concern" as an expression of concern. Only update
#' records with complete year-month-day parts are converted into dates.
#'
#' @return The input `res` list with any detected status dates added.
#' @keywords internal
extract_status_dates_from_updates <- function(res, updates) {
    if (is.null(updates)) {
        return(res)
    }

    for (update in updates) {
        u_type <- update$type
        u_date_parts <- update$updated$`date-parts`[[1]]

        if (is.null(u_type) || is.na(u_type)) {
            next
        }

        if (is.null(u_date_parts) || length(u_date_parts) < 3) {
            next
        }

        u_date_str <- sprintf("%04d-%02d-%02d", u_date_parts[[1]], u_date_parts[[2]], u_date_parts[[3]])
        retraction_keywords <- c("retract", "removal", "withdraw", "cancelled", "redact")

        if (grepl(paste(retraction_keywords, collapse = "|"), u_type, ignore.case = TRUE)) {
            res$retract_date <- u_date_str
        } else if (grepl("concern", u_type, ignore.case = TRUE)) {
            res$eoc_date <- u_date_str
        }
    }

    res
}

#' Look up retraction and concern status for one DOI
#'
#' @param doi A DOI string.
#'
#' @details
#' This function queries the Crossref works API and extracts status dates from
#' both `update-to` and `updated-by` metadata. It always returns a structured
#' result containing `retract_date`, `eoc_date`, `crossref_lookup_status`, and
#' `crossref_lookup_error`, even when lookup fails or the DOI is missing.
#'
#' @return A named list with status dates and lookup metadata for one DOI.
#' @keywords internal
get_status_dates <- function(doi) {
    res <- list(
        retract_date = NA,
        eoc_date = NA,
        crossref_lookup_status = "ok",
        crossref_lookup_error = NA_character_
    )

    res <- tryCatch(
        {
            if (is.na(doi) || trimws(doi) == "") {
                res$crossref_lookup_status <- "missing_doi"
                return(res)
            }

            req <- httr2::request(paste0("https://api.crossref.org/works/", doi))
            resp <- httr2::req_perform(req)
            metadata <- httr2::resp_body_json(resp)

            update_to <- metadata$message$`update-to`
            updated_by <- metadata$message$`updated-by`

            res <- extract_status_dates_from_updates(res, update_to)
            res <- extract_status_dates_from_updates(res, updated_by)
            res
        },
        error = function(e) {
            warning(paste("Failed to fetch DOI:", doi))
            list(
                retract_date = NA,
                eoc_date = NA,
                crossref_lookup_status = "failed",
                crossref_lookup_error = conditionMessage(e)
            )
        }
    )

    res
}

#' Enrich a study dataset with Crossref status fields
#'
#' @param dat A study data frame containing a `doi` column.
#' @param session A Shiny reactive domain used for progress reporting. Use
#'   `NULL` in non-Shiny contexts.
#' @param status_lookup Function used to look up status for a single DOI. The
#'   default is `get_status_dates()`.
#'
#' @details
#' Adds `retract_date`, `eoc_date`, `crossref_lookup_status`, and
#' `crossref_lookup_error` to each row. Rows with missing DOIs are preserved and
#' marked as `missing_doi`. Lookup failures do not stop the pipeline; they are
#' recorded in the dataset so the UI can warn that status is unknown for those
#' studies.
#'
#' @return The input data frame with Crossref-derived status columns added.
#' @keywords internal
fetch_crossref_status_for_dataset <- function(dat,
                                              session = shiny::getDefaultReactiveDomain(),
                                              status_lookup = get_status_dates) {
    if (nrow(dat) < 1) {
        return(dat)
    }

    retract_dates <- rep(NA, nrow(dat))
    eoc_dates <- rep(NA, nrow(dat))
    lookup_status <- rep("missing_doi", nrow(dat))
    lookup_error <- rep(NA_character_, nrow(dat))

    has_doi <- !is.na(dat$doi) & trimws(dat$doi) != ""
    total_with_doi <- sum(has_doi)

    if (total_with_doi == 0) {
        dat$retract_date <- as.Date(retract_dates)
        dat$eoc_date <- as.Date(eoc_dates)
        dat$crossref_lookup_status <- lookup_status
        dat$crossref_lookup_error <- lookup_error
        return(dat)
    }

    enrich_row <- function(i) {
        info <- tryCatch(
            status_lookup(dat$doi[[i]]),
            error = function(e) {
                warning(paste("Failed to fetch DOI:", dat$doi[[i]]))
                list(
                    retract_date = NA,
                    eoc_date = NA,
                    crossref_lookup_status = "failed",
                    crossref_lookup_error = conditionMessage(e)
                )
            }
        )
        retract_dates[[i]] <<- info$retract_date
        eoc_dates[[i]] <<- info$eoc_date
        lookup_status[[i]] <<- if (is.null(info$crossref_lookup_status)) {
            "ok"
        } else {
            info$crossref_lookup_status
        }
        lookup_error[[i]] <<- if (is.null(info$crossref_lookup_error)) {
            NA_character_
        } else {
            info$crossref_lookup_error
        }
    }

    if (is.null(session)) {
        pb <- txtProgressBar(min = 0, max = total_with_doi, style = 3)
        done <- 0

        for (i in which(has_doi)) {
            enrich_row(i)
            done <- done + 1
            setTxtProgressBar(pb, done)
        }
        close(pb)
    } else {
        shiny::withProgress(message = "Fetching status from Crossref...", value = 0, {
            for (i in which(has_doi)) {
                enrich_row(i)
                shiny::incProgress(1 / total_with_doi)
            }
        })
    }

    dat$retract_date <- as.Date(retract_dates)
    dat$eoc_date <- as.Date(eoc_dates)
    dat$crossref_lookup_status <- lookup_status
    dat$crossref_lookup_error <- lookup_error
    dat
}
