prepare_analysis_dataset <- function(dat, session = shiny::getDefaultReactiveDomain()) {
    normalized <- normalize_study_data(dat)
    check <- validate_study_data(normalized)

    if (!isTRUE(check$valid)) {
        stop(check$message)
    }

    normalized$study_id <- make.unique(normalized$study_id, sep = "_")
    enriched <- fetch_crossref_status_for_dataset(normalized, session = session)
    fetch_pubpeer_comments_for_dataset(enriched, session = session)
}

filter_studies <- function(dat,
                           selected_studies,
                           timeline,
                           remove_retract = FALSE,
                           remove_eoc = FALSE,
                           remove_pubpeer = FALSE,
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

    dat
}

fit_meta_model <- function(dat) {
    if (is.null(dat) || nrow(dat) < 1) {
        return(NULL)
    }

    metafor::rma(
        yi = yi,
        vi = vi,
        data = dat,
        slab = study_id
    )
}

summarize_meta_model <- function(res) {
    if (is.null(res)) {
        return(data.frame(Message = "No studies selected"))
    }

    data.frame(
        Metric = c("Pooled Estimate", "I^2 (Heterogeneity)", "P-value"),
        Value = c(
            sprintf("%.3f", as.numeric(res$b)),
            sprintf("%.1f%%", as.numeric(res$I2)),
            sprintf("%.3f", as.numeric(res$pval))
        )
    )
}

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
