parse_pubpeer_csrf_token <- function(html) {
    if (length(html) == 0 || is.na(html)) {
        return(NULL)
    }

    match <- regmatches(html, regexpr('csrf-token" content="[^"]+', html))
    if (length(match) == 0) {
        return(NULL)
    }

    sub('csrf-token" content="', "", match)
}

get_pubpeer_csrf_token <- function(handle) {
    tryCatch(
        {
            resp <- curl::curl_fetch_memory("https://pubpeer.com/search?q=test", handle = handle)
            parse_pubpeer_csrf_token(rawToChar(resp$content))
        },
        error = function(e) NULL
    )
}

extract_pubpeer_comment_count <- function(publications) {
    if (is.null(publications) || length(publications) == 0) {
        return(0L)
    }

    if (is.data.frame(publications) && nrow(publications) > 0) {
        return(as.integer(sum(publications$comments_total, na.rm = TRUE)))
    }

    0L
}

#' Count PubPeer comments for one DOI
#'
#' @param doi A DOI string.
#' @param handle Optional curl handle reused across lookups.
#' @param csrf_token Optional PubPeer CSRF token reused across lookups.
#'
#' @details
#' Returns `0L` for missing DOIs, missing PubPeer tokens, and request or parsing
#' failures. This keeps PubPeer enrichment additive and non-fatal within the
#' wider analysis pipeline.
#'
#' @return An integer comment count for the DOI.
#' @keywords internal
get_pubpeer_comment_count <- function(doi, handle = NULL, csrf_token = NULL) {
    if (is.na(doi) || trimws(doi) == "") {
        return(0L)
    }

    if (is.null(handle)) {
        handle <- curl::new_handle()
        curl::handle_setopt(handle, cookiefile = "", cookiejar = "")
    }

    if (is.null(csrf_token) || identical(csrf_token, "")) {
        csrf_token <- get_pubpeer_csrf_token(handle)
    }

    if (is.null(csrf_token) || identical(csrf_token, "")) {
        return(0L)
    }

    tryCatch(
        {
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
            extract_pubpeer_comment_count(json$publications)
        },
        error = function(e) 0L
    )
}

#' Enrich a study dataset with PubPeer comment counts
#'
#' @param dat A study data frame containing a `doi` column.
#' @param session A Shiny reactive domain used for progress reporting. Use
#'   `NULL` in non-Shiny contexts.
#'
#' @details
#' Adds a `pubpeer_comments` column to the dataset. PubPeer connection problems
#' do not stop the analysis; the function leaves counts at zero and, when a
#' Shiny session is available, shows a warning notification.
#'
#' @return The input data frame with a `pubpeer_comments` column.
#' @keywords internal
fetch_pubpeer_comments_for_dataset <- function(dat, session = shiny::getDefaultReactiveDomain()) {
    dat$pubpeer_comments <- 0L

    has_doi <- !is.na(dat$doi) & trimws(dat$doi) != ""
    total_with_doi <- sum(has_doi)

    if (total_with_doi == 0) {
        return(dat)
    }

    handle <- curl::new_handle()
    curl::handle_setopt(handle, cookiefile = "", cookiejar = "")
    csrf_token <- get_pubpeer_csrf_token(handle)

    if (is.null(csrf_token) || identical(csrf_token, "")) {
        if (!is.null(session)) {
            shiny::showNotification("Could not connect to PubPeer.", type = "warning")
        }
        return(dat)
    }

    enrich_row <- function(i) {
        dat$pubpeer_comments[[i]] <<- get_pubpeer_comment_count(
            dat$doi[[i]],
            handle = handle,
            csrf_token = csrf_token
        )
    }

    if (!is.null(session)) {
        shiny::withProgress(message = "Fetching PubPeer comments...", value = 0, {
            for (i in which(has_doi)) {
                enrich_row(i)
                shiny::incProgress(1 / total_with_doi)
            }
        })
    } else {
        for (i in which(has_doi)) {
            enrich_row(i)
        }
    }

    dat
}
