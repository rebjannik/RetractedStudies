required_study_columns <- function() {
    c("study_id", "yi", "vi", "doi")
}

empty_study_template <- function() {
    data.frame(
        study_id = "",
        yi = NA_real_,
        vi = NA_real_,
        doi = "",
        stringsAsFactors = FALSE
    )
}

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

    # Remove rows that are completely empty in editable/import columns.
    keep <- !(dat$study_id == "" & is.na(dat$yi) & is.na(dat$vi) & dat$doi == "")
    dat <- dat[keep, , drop = FALSE]

    dat
}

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

import_study_csv <- function(path) {
    seps <- c(";", ",")
    first_line <- readLines(path, n = 1)
    sep <- seps[sapply(seps, function(x) grepl(x, first_line))][1]
    dat <- read.csv(path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
    normalize_study_data(dat)
}

fetch_status_dates_for_dataset <- function(dat, session = shiny::getDefaultReactiveDomain()) {
    if (nrow(dat) < 1) {
        return(dat)
    }

    retract_dates <- rep(NA, nrow(dat))
    eoc_dates <- rep(NA, nrow(dat))

    has_doi <- !is.na(dat$doi) & trimws(dat$doi) != ""
    total_with_doi <- sum(has_doi)

    if (total_with_doi == 0) {
        dat$retract_date <- as.Date(retract_dates)
        dat$eoc_date <- as.Date(eoc_dates)
        return(dat)
    }

    if (is.null(session)) {
        pb <- txtProgressBar(min = 0, max = total_with_doi, style = 3)
        done <- 0

        for (i in seq_len(nrow(dat))) {
            if (!has_doi[[i]]) {
                next
            }

            info <- get_status_dates(dat$doi[[i]])
            retract_dates[[i]] <- info$retract_date
            eoc_dates[[i]] <- info$eoc_date
            done <- done + 1
            setTxtProgressBar(pb, done)
        }
        close(pb)
    } else {
        shiny::withProgress(message = "Fetching status from Crossref...", value = 0, {
            done <- 0
            for (i in seq_len(nrow(dat))) {
                if (!has_doi[[i]]) {
                    next
                }

                info <- get_status_dates(dat$doi[[i]])
                retract_dates[[i]] <- info$retract_date
                eoc_dates[[i]] <- info$eoc_date

                done <- done + 1
                shiny::incProgress(1 / total_with_doi)
            }
        })
    }

    dat$retract_date <- as.Date(retract_dates)
    dat$eoc_date <- as.Date(eoc_dates)
    dat
}

fetch_pubpeer_comments <- function(dat, session = shiny::getDefaultReactiveDomain()) {
    dat$pubpeer_comments <- 0L

    has_doi <- !is.na(dat$doi) & trimws(dat$doi) != ""
    total_with_doi <- sum(has_doi)

    if (total_with_doi == 0) {
        return(dat)
    }

    # Use curl R package for reliable cookie + CSRF handling
    handle <- curl::new_handle()
    curl::handle_setopt(handle, cookiefile = "", cookiejar = "")

    csrf_token <- tryCatch({
        resp <- curl::curl_fetch_memory("https://pubpeer.com/search?q=test", handle = handle)
        html <- rawToChar(resp$content)
        m <- regmatches(html, regexpr('csrf-token" content="[^"]+', html))
        sub('csrf-token" content="', "", m)
    }, error = function(e) NULL)

    if (is.null(csrf_token) || length(csrf_token) == 0 || csrf_token == "") {
        if (!is.null(session)) {
            shiny::showNotification("Could not connect to PubPeer.", type = "warning")
        }
        return(dat)
    }

    fetch_one <- function(doi) {
        tryCatch({
            url <- paste0(
                "https://pubpeer.com/api/search/?q=",
                utils::URLencode(doi, reserved = TRUE),
                "&token=", csrf_token
            )
            curl::handle_setopt(handle,
                httpheader = c(
                    "Accept: application/json",
                    "X-Requested-With: XMLHttpRequest"
                )
            )
            resp <- curl::curl_fetch_memory(url, handle = handle)
            json <- jsonlite::fromJSON(rawToChar(resp$content))
            pubs <- json$publications
            if (is.null(pubs) || length(pubs) == 0) return(0L)
            if (is.data.frame(pubs) && nrow(pubs) > 0) {
                return(as.integer(sum(pubs$comments_total, na.rm = TRUE)))
            }
            0L
        }, error = function(e) 0L)
    }

    if (!is.null(session)) {
        shiny::withProgress(message = "Fetching PubPeer comments...", value = 0, {
            done <- 0
            for (i in seq_len(nrow(dat))) {
                if (!has_doi[[i]]) next
                dat$pubpeer_comments[[i]] <- fetch_one(dat$doi[[i]])
                done <- done + 1
                shiny::incProgress(1 / total_with_doi)
            }
        })
    } else {
        for (i in seq_len(nrow(dat))) {
            if (!has_doi[[i]]) next
            dat$pubpeer_comments[[i]] <- fetch_one(dat$doi[[i]])
        }
    }

    dat
}
