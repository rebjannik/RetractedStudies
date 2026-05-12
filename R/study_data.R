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

#' Columns for the alternate 95%-CI input format
#'
#' Users may supply `ci_lower` and `ci_upper` instead of `vi`. The Shiny layer
#' and CSV importer convert these into the canonical `vi` representation before
#' analysis.
ci_input_columns <- function() {
    c("study_id", "yi", "ci_lower", "ci_upper", "doi")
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

#' Empty CI-format study template
empty_ci_template <- function() {
    data.frame(
        study_id = "",
        yi = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_,
        doi = "",
        stringsAsFactors = FALSE
    )
}

#' Convert a 95% CI into a sampling variance
#'
#' `SE = (upper - lower) / (2 * 1.96)`; `vi = SE^2`. When `ratio_scale = TRUE`,
#' inputs are log-transformed first so the calculation runs on the symmetric
#' scale that meta-analysis expects for OR/RR/HR-style effects.
#'
#' Returns a list with the (possibly log-transformed) `yi` and the computed
#' `vi`. Rows with non-positive bounds in ratio mode, or with `lower > upper`,
#' yield `NA`.
ci_to_variance <- function(yi, lower, upper, ratio_scale = FALSE) {
    yi <- suppressWarnings(as.numeric(yi))
    lower <- suppressWarnings(as.numeric(lower))
    upper <- suppressWarnings(as.numeric(upper))

    if (isTRUE(ratio_scale)) {
        bad <- !is.na(yi) & yi <= 0
        yi[bad] <- NA_real_
        bad_l <- !is.na(lower) & lower <= 0
        lower[bad_l] <- NA_real_
        bad_u <- !is.na(upper) & upper <= 0
        upper[bad_u] <- NA_real_

        yi <- log(yi)
        lower <- log(lower)
        upper <- log(upper)
    }

    swapped <- !is.na(lower) & !is.na(upper) & lower > upper
    if (any(swapped)) {
        tmp <- lower[swapped]
        lower[swapped] <- upper[swapped]
        upper[swapped] <- tmp
    }

    se <- (upper - lower) / (2 * stats::qnorm(0.975))
    vi <- se^2

    list(yi = yi, vi = vi)
}

#' Convert a CI-format study frame into the canonical vi-format frame
#'
#' @param dat A data frame containing at least `study_id`, `yi`, `ci_lower`,
#'   `ci_upper`, and `doi`.
#' @param ratio_scale Logical. When `TRUE`, inputs are log-transformed before
#'   the variance calculation.
convert_ci_input_to_canonical <- function(dat, ratio_scale = FALSE) {
    if (is.null(dat) || nrow(dat) < 1) {
        return(empty_study_template()[0, ])
    }

    if (isTRUE(ratio_scale)) {
        yi_num <- suppressWarnings(as.numeric(dat$yi))
        lo_num <- suppressWarnings(as.numeric(dat$ci_lower))
        up_num <- suppressWarnings(as.numeric(dat$ci_upper))
        bad <- which(
            (!is.na(yi_num) & yi_num <= 0) |
                (!is.na(lo_num) & lo_num <= 0) |
                (!is.na(up_num) & up_num <= 0)
        )
        if (length(bad) > 0) {
            stop(sprintf(
                paste(
                    "Ratio-scale input requires all values to be positive,",
                    "but row %d has a non-positive yi, ci_lower, or ci_upper.",
                    "Uncheck 'Effects are on ratio scale' if your effects are",
                    "on a linear scale (e.g. SMD, mean difference)."
                ),
                bad[[1]]
            ))
        }
    }

    converted <- ci_to_variance(dat$yi, dat$ci_lower, dat$ci_upper, ratio_scale = ratio_scale)

    out <- data.frame(
        study_id = as.character(dat$study_id),
        yi = converted$yi,
        vi = converted$vi,
        doi = as.character(dat$doi),
        stringsAsFactors = FALSE
    )
    out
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
normalize_study_data <- function(dat, ratio_scale = FALSE) {
    if (is.null(dat)) {
        return(empty_study_template()[0, ])
    }

    names(dat) <- tolower(trimws(names(dat)))

    # If the caller supplied CI bounds instead of vi, derive vi up front and
    # then continue through the canonical vi-format path.
    has_ci <- all(c("ci_lower", "ci_upper") %in% names(dat))
    has_vi <- "vi" %in% names(dat)
    if (has_ci && !has_vi) {
        ci_required <- ci_input_columns()
        missing_ci <- setdiff(ci_required, names(dat))
        if (length(missing_ci) > 0) {
            stop(sprintf(
                "Missing required column(s): %s",
                paste(missing_ci, collapse = ", ")
            ))
        }
        dat$study_id <- trimws(as.character(dat$study_id))
        dat$doi <- trimws(as.character(dat$doi))
        dat$yi <- suppressWarnings(as.numeric(dat$yi))
        dat$ci_lower <- suppressWarnings(as.numeric(dat$ci_lower))
        dat$ci_upper <- suppressWarnings(as.numeric(dat$ci_upper))

        sid_empty <- is.na(dat$study_id) | dat$study_id == ""
        doi_empty <- is.na(dat$doi) | dat$doi == ""
        keep <- !(sid_empty & is.na(dat$yi) & is.na(dat$ci_lower) & is.na(dat$ci_upper) & doi_empty)
        dat <- dat[keep, , drop = FALSE]

        dat <- convert_ci_input_to_canonical(dat, ratio_scale = ratio_scale)
        dat$retract_date <- as.Date(NA)
        dat$eoc_date <- as.Date(NA)
        return(dat)
    }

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

#' Detect the input format of a study data frame from its column names
#'
#' Returns `"ci"` when `ci_lower` and `ci_upper` are present and `vi` is not,
#' otherwise `"vi"`.
detect_input_format <- function(dat) {
    nms <- tolower(trimws(names(dat)))
    if (all(c("ci_lower", "ci_upper") %in% nms) && !("vi" %in% nms)) {
        return("ci")
    }
    "vi"
}

#' Import study data from CSV
#'
#' @param path Path to the CSV file.
#' @param ratio_scale Logical. When the CSV is in CI format and `ratio_scale`
#'   is `TRUE`, `yi` and the CI bounds are log-transformed before the variance
#'   calculation. Ignored for vi-format CSVs.
#'
#' @details
#' The importer accepts both comma-separated and semicolon-separated files, and
#' either of the two supported input formats (`vi`, or `ci_lower` + `ci_upper`).
#' The returned data frame is always in the canonical vi format. The detected
#' input format is attached as an `input_format` attribute so callers (e.g. the
#' Shiny layer) can render the original columns back to the user.
#'
#' @return A normalized data frame in canonical (vi) format, with attributes
#'   `input_format` (`"vi"` or `"ci"`) and, when CI input was used, `ci_data`
#'   (the pre-conversion CI-format frame).
import_study_csv <- function(path, ratio_scale = FALSE) {
    first_line <- readLines(path, n = 1)
    sep <- detect_csv_separator(first_line)
    raw <- read.csv(path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
    names(raw) <- tolower(trimws(names(raw)))

    format <- detect_input_format(raw)
    dat <- normalize_study_data(raw, ratio_scale = ratio_scale)

    attr(dat, "input_format") <- format
    if (format == "ci") {
        ci_required <- ci_input_columns()
        missing_ci <- setdiff(ci_required, names(raw))
        if (length(missing_ci) == 0) {
            ci_raw <- raw[, ci_required, drop = FALSE]
            ci_raw$study_id <- trimws(as.character(ci_raw$study_id))
            ci_raw$doi <- trimws(as.character(ci_raw$doi))
            ci_raw$yi <- suppressWarnings(as.numeric(ci_raw$yi))
            ci_raw$ci_lower <- suppressWarnings(as.numeric(ci_raw$ci_lower))
            ci_raw$ci_upper <- suppressWarnings(as.numeric(ci_raw$ci_upper))
            sid_empty <- is.na(ci_raw$study_id) | ci_raw$study_id == ""
            doi_empty <- is.na(ci_raw$doi) | ci_raw$doi == ""
            keep <- !(sid_empty & is.na(ci_raw$yi) & is.na(ci_raw$ci_lower) & is.na(ci_raw$ci_upper) & doi_empty)
            attr(dat, "ci_data") <- ci_raw[keep, , drop = FALSE]
        }
    }
    dat
}
