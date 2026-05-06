#' Required columns for study input data
#'
#' These columns define the minimum input contract used throughout the package.
#' Any study data passed into normalization, validation, enrichment, or the app
#' launcher is expected to provide these fields.
#'
#' @return A character vector of required column names.
required_study_columns <- function() {
    c("study_id", "yi", "vi", "doi")
}

#' Empty study template
#'
#' Creates a zero-row-compatible template for the canonical study input schema.
#' The same column structure is used to seed editable Shiny state and to return
#' empty filtered results without losing expected columns.
#'
#' @return An empty data frame with the canonical study columns.
empty_study_template <- function() {
    data.frame(
        study_id = "",
        yi = NA_real_,
        vi = NA_real_,
        doi = "",
        stringsAsFactors = FALSE
    )
}

#' Normalize study data into the canonical row contract
#'
#' @param dat A data frame containing study rows.
#'
#' @details
#' Input column names are lowercased and trimmed before validation. Required
#' columns are `study_id`, `yi`, `vi`, and `doi`. Optional enrichment columns
#' `retract_date` and `eoc_date` are retained when present and created as
#' missing `Date` columns otherwise. Rows that are completely empty across the
#' editable input columns are dropped.
#'
#' @return A normalized data frame.
normalize_study_data <- function(dat) {
    if (is.null(dat)) {
        return(empty_study_template()[0, ])
    }

    names(dat) <- tolower(trimws(names(dat)))
    required <- required_study_columns()

    missing_cols <- setdiff(required, names(dat))
    if (length(missing_cols) > 0) {
        stop(sprintf(
            "Missing required column(s): %s",
            paste(missing_cols, collapse = ", ")
        ))
    }

    dat <- dat[, intersect(c(required, "retract_date", "eoc_date"), names(dat)), drop = FALSE]
    dat$study_id <- trimws(as.character(dat$study_id))
    dat$doi <- trimws(as.character(dat$doi))
    dat$yi <- suppressWarnings(as.numeric(dat$yi))
    dat$vi <- suppressWarnings(as.numeric(dat$vi))

    if (!"retract_date" %in% names(dat)) {
        dat$retract_date <- as.Date(NA)
    } else {
        dat$retract_date <- as.Date(dat$retract_date)
    }

    if (!"eoc_date" %in% names(dat)) {
        dat$eoc_date <- as.Date(NA)
    } else {
        dat$eoc_date <- as.Date(dat$eoc_date)
    }

    sid_empty <- is.na(dat$study_id) | dat$study_id == ""
    doi_empty <- is.na(dat$doi) | dat$doi == ""
    keep <- !(sid_empty & is.na(dat$yi) & is.na(dat$vi) & doi_empty)
    dat <- dat[keep, , drop = FALSE]

    dat
}

#' Validate normalized study data
#'
#' @param dat A normalized study data frame.
#'
#' @details
#' Validation checks that the canonical required columns are present, that at
#' least one study row exists, and that `study_id`, `yi`, and `vi` contain
#' usable values. The function returns a structured result instead of throwing
#' so the Shiny layer can show user-facing validation messages.
#'
#' @return A list with `valid` and `message`.
validate_study_data <- function(dat) {
    if (is.null(dat) || nrow(dat) < 1) {
        return(list(valid = FALSE, message = "No studies found. Import or add at least one row."))
    }

    required <- required_study_columns()
    missing_cols <- setdiff(required, names(dat))
    if (length(missing_cols) > 0) {
        return(list(
            valid = FALSE,
            message = sprintf(
                "Missing required column(s): %s",
                paste(missing_cols, collapse = ", ")
            )
        ))
    }

    bad_study_id <- which(is.na(dat$study_id) | trimws(dat$study_id) == "")
    if (length(bad_study_id) > 0) {
        return(list(
            valid = FALSE,
            message = sprintf("Missing study_id in row %d.", bad_study_id[[1]])
        ))
    }

    bad_yi <- which(is.na(dat$yi))
    if (length(bad_yi) > 0) {
        return(list(
            valid = FALSE,
            message = sprintf("yi must be numeric in row %d.", bad_yi[[1]])
        ))
    }

    bad_vi <- which(is.na(dat$vi))
    if (length(bad_vi) > 0) {
        return(list(
            valid = FALSE,
            message = sprintf("vi must be numeric in row %d.", bad_vi[[1]])
        ))
    }

    list(valid = TRUE, message = "OK")
}

detect_csv_separator <- function(first_line) {
    seps <- c(";", ",")
    matches <- seps[sapply(seps, function(x) grepl(x, first_line, fixed = TRUE))]

    if (length(matches) < 1) {
        return(",")
    }

    matches[[1]]
}

#' Import study data from CSV
#'
#' @param path Path to the CSV file.
#'
#' @details
#' The importer accepts both comma-separated and semicolon-separated files, then
#' immediately normalizes the result into the canonical study-row contract.
#'
#' @return A normalized data frame.
import_study_csv <- function(path) {
    first_line <- readLines(path, n = 1)
    sep <- detect_csv_separator(first_line)
    dat <- read.csv(path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
    normalize_study_data(dat)
}
