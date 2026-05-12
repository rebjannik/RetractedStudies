#' Fetch the reference list for a Crossref work
#'
#' Calls the Crossref works API for `doi` and returns the `reference` array
#' from the response, along with counts describing how many entries had a
#' deposited DOI versus only unstructured citation text.
#'
#' @param doi The DOI of the parent work (e.g. a meta-analysis or review).
#'
#' @return A list with `references` (data frame: key, doi, unstructured),
#'   `total`, `with_doi`, and `without_doi`. On failure, returns an `error`
#'   string in place of the data frame.
#' @keywords internal
fetch_crossref_references <- function(doi) {
    empty <- list(
        references = data.frame(
            key = character(),
            doi = character(),
            unstructured = character(),
            stringsAsFactors = FALSE
        ),
        total = 0L,
        with_doi = 0L,
        without_doi = 0L,
        error = NA_character_
    )

    if (is.null(doi) || is.na(doi) || trimws(doi) == "") {
        empty$error <- "No DOI provided."
        return(empty)
    }

    clean_doi <- trimws(doi)
    clean_doi <- sub("^(?i)doi:\\s*", "", clean_doi, perl = TRUE)
    clean_doi <- sub("^https?://(dx\\.)?doi\\.org/", "", clean_doi, ignore.case = TRUE)

    tryCatch(
        {
            req <- httr2::request(paste0("https://api.crossref.org/works/", clean_doi))
            resp <- httr2::req_perform(req)
            metadata <- httr2::resp_body_json(resp)
            refs <- metadata$message$reference

            if (is.null(refs) || length(refs) == 0) {
                empty$error <- "Crossref returned no reference list for this DOI. The publisher may not have deposited references."
                return(empty)
            }

            key <- vapply(refs, function(r) {
                if (is.null(r$key)) NA_character_ else as.character(r$key)
            }, character(1))
            doi_col <- vapply(refs, function(r) {
                if (is.null(r$DOI)) NA_character_ else as.character(r$DOI)
            }, character(1))
            unstructured <- vapply(refs, function(r) {
                if (is.null(r$unstructured)) NA_character_ else as.character(r$unstructured)
            }, character(1))

            df <- data.frame(
                key = key,
                doi = doi_col,
                unstructured = unstructured,
                stringsAsFactors = FALSE
            )

            with_doi <- sum(!is.na(df$doi) & nzchar(df$doi))
            list(
                references = df,
                total = nrow(df),
                with_doi = with_doi,
                without_doi = nrow(df) - with_doi,
                error = NA_character_
            )
        },
        error = function(e) {
            empty$error <- paste("Failed to fetch references:", conditionMessage(e))
            empty
        }
    )
}

#' Check retraction status for every cited reference of a parent DOI
#'
#' Fetches the reference list for `doi` via Crossref, then looks up the
#' retraction / expression-of-concern status of each cited DOI using
#' `status_lookup`. References without a deposited DOI cannot be checked and
#' are reported separately.
#'
#' @param doi The parent DOI.
#' @param session A Shiny reactive domain for progress reporting, or `NULL`.
#' @param status_lookup Function used to look up status for one DOI.
#'
#' @return A list with `flagged` (data frame of retracted / EoC references),
#'   `checked`, `total`, `without_doi`, and `error`.
#' @keywords internal
check_references_retraction_status <- function(doi,
                                               session = shiny::getDefaultReactiveDomain(),
                                               status_lookup = get_status_dates,
                                               reference_fetcher = fetch_crossref_references) {
    fetched <- reference_fetcher(doi)

    result <- list(
        flagged = data.frame(
            doi = character(),
            retract_date = as.Date(character()),
            eoc_date = as.Date(character()),
            unstructured = character(),
            stringsAsFactors = FALSE
        ),
        checked = 0L,
        total = fetched$total,
        without_doi = fetched$without_doi,
        error = fetched$error
    )

    if (!is.na(fetched$error) || fetched$with_doi == 0) {
        return(result)
    }

    refs <- fetched$references
    has_doi <- !is.na(refs$doi) & nzchar(refs$doi)
    rows <- which(has_doi)

    retract_dates <- rep(NA, length(rows))
    eoc_dates <- rep(NA, length(rows))

    check_one <- function(i, idx) {
        info <- tryCatch(
            status_lookup(refs$doi[[idx]]),
            error = function(e) {
                list(retract_date = NA, eoc_date = NA)
            }
        )
        retract_dates[[i]] <<- info$retract_date
        eoc_dates[[i]] <<- info$eoc_date
    }

    if (is.null(session)) {
        pb <- txtProgressBar(min = 0, max = length(rows), style = 3)
        for (i in seq_along(rows)) {
            check_one(i, rows[[i]])
            setTxtProgressBar(pb, i)
        }
        close(pb)
    } else {
        shiny::withProgress(message = "Checking references against Crossref...", value = 0, {
            for (i in seq_along(rows)) {
                check_one(i, rows[[i]])
                shiny::incProgress(1 / length(rows))
            }
        })
    }

    retract_dates <- as.Date(retract_dates)
    eoc_dates <- as.Date(eoc_dates)
    is_flagged <- !is.na(retract_dates) | !is.na(eoc_dates)

    flagged <- data.frame(
        doi = refs$doi[rows][is_flagged],
        retract_date = retract_dates[is_flagged],
        eoc_date = eoc_dates[is_flagged],
        unstructured = refs$unstructured[rows][is_flagged],
        stringsAsFactors = FALSE
    )

    result$flagged <- flagged
    result$checked <- length(rows)
    result
}
