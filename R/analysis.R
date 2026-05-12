#' Prepare an enriched analysis dataset
#'
#' @param dat A study data frame expected to contain the canonical input columns
#'   `study_id`, `yi`, `vi`, and `doi`.
#' @param session A Shiny reactive domain used for progress reporting. Use
#'   `NULL` in non-Shiny contexts.
#' @param cache A named list keyed by DOI containing previously-fetched status
#'   fields. Hits are reused instead of re-querying Crossref/PubPeer.
#' @param force_refresh If `TRUE`, ignore the cache and re-fetch every row.
#'
#' @details
#' This is the main handoff point between editable input data and the analysis
#' pipeline. It normalizes the input rows, validates the required study-row
#' contract, makes `study_id` values unique, enriches rows with Crossref status
#' fields (`retract_date`, `eoc_date`, `crossref_lookup_status`,
#' `crossref_lookup_error`), and then adds `pubpeer_comments`.
#'
#' @return A list with `data` (the enriched data frame) and `cache` (the
#'   updated DOI-keyed cache).
#' @keywords internal
prepare_analysis_dataset <- function(dat,
                                     session = shiny::getDefaultReactiveDomain(),
                                     cache = list(),
                                     force_refresh = FALSE) {
    normalized <- normalize_study_data(dat)
    check <- validate_study_data(normalized)

    if (!isTRUE(check$valid)) {
        stop(check$message)
    }

    normalized$study_id <- make.unique(normalized$study_id, sep = "_")

    normalized$retract_date <- as.Date(NA)
    normalized$eoc_date <- as.Date(NA)
    normalized$crossref_lookup_status <- NA_character_
    normalized$crossref_lookup_error <- NA_character_
    normalized$pubpeer_comments <- 0L

    has_doi <- !is.na(normalized$doi) & trimws(normalized$doi) != ""
    in_cache <- has_doi & vapply(
        normalized$doi,
        function(d) !is.null(cache[[d]]),
        logical(1)
    )
    use_cache <- in_cache & !isTRUE(force_refresh)
    needs_fetch_idx <- which(!use_cache)

    for (i in which(use_cache)) {
        entry <- cache[[normalized$doi[[i]]]]
        normalized$retract_date[[i]] <- entry$retract_date
        normalized$eoc_date[[i]] <- entry$eoc_date
        normalized$crossref_lookup_status[[i]] <- entry$crossref_lookup_status
        normalized$crossref_lookup_error[[i]] <- entry$crossref_lookup_error
        normalized$pubpeer_comments[[i]] <- entry$pubpeer_comments
    }

    if (length(needs_fetch_idx) > 0) {
        sub <- normalized[needs_fetch_idx, , drop = FALSE]
        sub$retract_date <- NULL
        sub$eoc_date <- NULL
        sub$crossref_lookup_status <- NULL
        sub$crossref_lookup_error <- NULL
        sub$pubpeer_comments <- NULL

        sub <- fetch_crossref_status_for_dataset(sub, session = session)
        sub <- fetch_pubpeer_comments_for_dataset(sub, session = session)

        normalized$retract_date[needs_fetch_idx] <- sub$retract_date
        normalized$eoc_date[needs_fetch_idx] <- sub$eoc_date
        normalized$crossref_lookup_status[needs_fetch_idx] <- sub$crossref_lookup_status
        normalized$crossref_lookup_error[needs_fetch_idx] <- sub$crossref_lookup_error
        normalized$pubpeer_comments[needs_fetch_idx] <- sub$pubpeer_comments

        for (i in needs_fetch_idx) {
            d <- normalized$doi[[i]]
            if (!is.na(d) && trimws(d) != "") {
                cache[[d]] <- list(
                    retract_date = normalized$retract_date[[i]],
                    eoc_date = normalized$eoc_date[[i]],
                    crossref_lookup_status = normalized$crossref_lookup_status[[i]],
                    crossref_lookup_error = normalized$crossref_lookup_error[[i]],
                    pubpeer_comments = normalized$pubpeer_comments[[i]]
                )
            }
        }
    }

    list(data = normalized, cache = cache)
}

#' Filter studies for the active analysis view
#'
#' @param dat An enriched study data frame.
#' @param selected_studies Character vector of `study_id` values to keep.
#' @param timeline A date used to decide whether time-dependent status events are
#'   considered active.
#' @param remove_retract Logical; if `TRUE`, remove studies retracted on or
#'   before `timeline`.
#' @param remove_eoc Logical; if `TRUE`, remove studies with an expression of
#'   concern on or before `timeline`.
#' @param remove_pubpeer Logical; if `TRUE`, remove studies whose
#'   `pubpeer_comments` meet or exceed `pubpeer_threshold`.
#' @param remove_lookup_failed Logical; if `TRUE`, remove studies whose
#'   `crossref_lookup_status` is `"failed"`.
#' @param pubpeer_threshold Integer comment threshold used for PubPeer filtering.
#'
#' @details
#' Filtering is applied in a fixed order: selected studies, then retraction,
#' then expression-of-concern status, then PubPeer thresholding, then Crossref
#' lookup status. When no studies are selected, the function returns a zero-row
#' data frame with the same columns, which keeps downstream plotting and model
#' code stable.
#'
#' @return A filtered study data frame.
#' @keywords internal
filter_studies <- function(dat,
                           selected_studies,
                           timeline,
                           remove_retract = FALSE,
                           remove_eoc = FALSE,
                           remove_pubpeer = FALSE,
                           remove_lookup_failed = FALSE,
                           pubpeer_threshold = 1L) {
    if (is.null(dat)) {
        return(empty_study_template()[0, ])
    }

    if (is.null(selected_studies) || length(selected_studies) == 0) {
        return(dat[0, , drop = FALSE])
    }

    threshold <- if (is.null(pubpeer_threshold)) 1L else as.integer(pubpeer_threshold)

    dat <- dplyr::filter(dat, study_id %in% selected_studies)

    if (isTRUE(remove_retract)) {
        dat <- dplyr::filter(dat, is.na(retract_date) | retract_date > timeline)
    }

    if (isTRUE(remove_eoc)) {
        dat <- dplyr::filter(dat, is.na(eoc_date) | eoc_date > timeline)
    }

    if (isTRUE(remove_pubpeer)) {
        dat <- dplyr::filter(dat, pubpeer_comments < threshold)
    }

    if (isTRUE(remove_lookup_failed) && "crossref_lookup_status" %in% names(dat)) {
        dat <- dplyr::filter(dat, is.na(crossref_lookup_status) | crossref_lookup_status != "failed")
    }

    dat
}

#' Fit the meta-analysis model for the current study set
#'
#' @param dat A filtered or unfiltered study data frame containing `yi`, `vi`,
#'   and `study_id`.
#'
#' @details
#' Returns `NULL` when there are no rows to model so the Shiny layer and plot
#' renderer can handle empty selections without treating them as errors.
#'
#' @return A `metafor::rma` model object, or `NULL` when no model can be fit.
#' @keywords internal
fit_meta_model <- function(dat, model = c("random", "common")) {
    if (is.null(dat) || nrow(dat) < 1) {
        return(NULL)
    }

    model <- match.arg(model)
    method <- if (identical(model, "common")) "EE" else "REML"

    metafor::rma(
        yi = yi,
        vi = vi,
        data = dat,
        slab = study_id,
        method = method
    )
}

#' Summarize a fitted meta-analysis model for display
#'
#' @param res A fitted meta-analysis model returned by `fit_meta_model()`, or
#'   `NULL`.
#'
#' @details
#' Produces the small summary table shown in the Shiny app. A `NULL` model is
#' converted into a single-row "No studies selected" message instead of raising
#' an error.
#'
#' @return A data frame formatted for display in `renderTable()`.
#' @keywords internal
summarize_meta_model <- function(res, ratio_scale = FALSE) {
    if (is.null(res)) {
        return(data.frame(Message = "No studies selected"))
    }

    estimate <- as.numeric(res$b)
    estimate_label <- "Pooled Estimate"
    if (isTRUE(ratio_scale)) {
        estimate <- exp(estimate)
        estimate_label <- "Pooled Estimate (ratio scale)"
    }

    data.frame(
        Metric = c(estimate_label, "I^2 (Heterogeneity)", "tau^2 (Between-study var)", "P-value"),
        Value = c(
            sprintf("%.3f", estimate),
            sprintf("%.1f%%", as.numeric(res$I2)),
            sprintf("%.4f", as.numeric(res$tau2)),
            sprintf("%.3f", as.numeric(res$pval))
        )
    )
}

#' Compute the timeline slider range for enriched study data
#'
#' @param data An enriched study data frame containing `retract_date` and
#'   `eoc_date`.
#'
#' @details
#' The slider range is built from known retraction and expression-of-concern
#' dates. When status dates exist, the minimum is padded back by one month to
#' give the user some pre-event context. When no status dates exist, the range
#' falls back to the last 365 days ending at `Sys.Date()`.
#'
#' @return A list with `min` and `max` `Date` values for the timeline slider.
#' @keywords internal
timeline_range <- function(data) {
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
