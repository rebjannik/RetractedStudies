get_pubpeer_csrf_token <- function(handle) {
    tryCatch(
        {
            resp <- curl::curl_fetch_memory("https://pubpeer.com/search?q=test", handle = handle)
            html <- rawToChar(resp$content)
            match <- regmatches(html, regexpr('csrf-token" content="[^"]+', html))
            sub('csrf-token" content="', "", match)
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
