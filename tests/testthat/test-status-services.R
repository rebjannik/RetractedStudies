test_that("extract_status_dates_from_updates identifies retractions and expressions of concern", {
    res <- list(retract_date = NA, eoc_date = NA)
    updates <- list(
        list(
            type = "retraction",
            updated = list(`date-parts` = list(c(2024, 2, 3)))
        ),
        list(
            type = "expression of concern",
            updated = list(`date-parts` = list(c(2024, 4, 5)))
        )
    )

    parsed <- RetractedStudies:::extract_status_dates_from_updates(res, updates)

    expect_equal(parsed$retract_date, "2024-02-03")
    expect_equal(parsed$eoc_date, "2024-04-05")
})

test_that("fetch_crossref_status_for_dataset records lookup status per row", {
    dat <- data.frame(
        study_id = c("Study A", "Study B", "Study C"),
        yi = c(0.1, 0.2, 0.3),
        vi = c(0.01, 0.02, 0.03),
        doi = c("10.1/ok", "10.1/fail", ""),
        stringsAsFactors = FALSE
    )

    lookup <- function(doi) {
        if (identical(doi, "10.1/fail")) {
            stop("Not found")
        }

        list(
            retract_date = "2024-02-03",
            eoc_date = NA,
            crossref_lookup_status = "ok",
            crossref_lookup_error = NA_character_
        )
    }

    expect_warning(
        enriched <- RetractedStudies:::fetch_crossref_status_for_dataset(
            dat,
            session = NULL,
            status_lookup = lookup
        ),
        "Failed to fetch DOI"
    )

    expect_equal(enriched$crossref_lookup_status, c("ok", "failed", "missing_doi"))
    expect_equal(enriched$crossref_lookup_error[[2]], "Not found")
    expect_true(is.na(enriched$crossref_lookup_error[[1]]))
    expect_equal(enriched$retract_date[[1]], as.Date("2024-02-03"))
})

test_that("get_status_dates marks blank DOIs as missing", {
    result <- RetractedStudies:::get_status_dates("")

    expect_equal(result$crossref_lookup_status, "missing_doi")
    expect_true(is.na(result$crossref_lookup_error))
})

test_that("extract_pubpeer_comment_count handles empty, malformed, and normal payloads", {
    normal <- data.frame(comments_total = c(2, 3, NA))

    expect_equal(RetractedStudies:::extract_pubpeer_comment_count(NULL), 0L)
    expect_equal(RetractedStudies:::extract_pubpeer_comment_count(list()), 0L)
    expect_equal(RetractedStudies:::extract_pubpeer_comment_count(normal), 5L)
})

test_that("parse_pubpeer_csrf_token returns NULL when no token meta tag is present", {
    html <- "<html><head><title>PubPeer</title></head><body>no token here</body></html>"

    expect_null(RetractedStudies:::parse_pubpeer_csrf_token(html))
})

test_that("parse_pubpeer_csrf_token extracts the token value", {
    html <- '<html><head><meta name="csrf-token" content="abc123XYZ"></head></html>'

    expect_equal(RetractedStudies:::parse_pubpeer_csrf_token(html), "abc123XYZ")
})

# Traceability: FR2 (API calls gather retractions/EoCs) and NFR6 (reliable detection via APIs)
# fixture_status_lookup() is defined in helper-fixtures.R

test_that("FR2a / NFR6a: parses retraction date from a real Crossref payload", {
    parsed <- read_fixture_json("crossref_retracted.json")
    res <- list(retract_date = NA, eoc_date = NA)

    out <- RetractedStudies:::extract_status_dates_from_updates(
        res,
        parsed$message$`update-to`
    )

    expect_equal(out$retract_date, "2023-06-15")
    expect_true(is.na(out$eoc_date))
})

test_that("FR2b / NFR6b: parses expression-of-concern date from a real Crossref payload", {
    parsed <- read_fixture_json("crossref_eoc.json")
    res <- list(retract_date = NA, eoc_date = NA)

    out <- RetractedStudies:::extract_status_dates_from_updates(
        res,
        parsed$message$`update-to`
    )

    expect_equal(out$eoc_date, "2024-02-10")
    expect_true(is.na(out$retract_date))
})

test_that("FR2c / NFR6c: clean Crossref payload yields no status dates", {
    parsed <- read_fixture_json("crossref_clean.json")
    res <- list(retract_date = NA, eoc_date = NA)

    out <- RetractedStudies:::extract_status_dates_from_updates(
        res,
        parsed$message$`update-to`
    )

    expect_true(is.na(out$retract_date))
    expect_true(is.na(out$eoc_date))
})

test_that("FR2d: fetch_crossref_status_for_dataset dispatches per DOI to fixture lookups", {
    dat <- data.frame(
        study_id = c("Retracted", "EoC", "Clean", "MissingDOI"),
        yi = c(0.1, 0.2, 0.3, 0.4),
        vi = c(0.01, 0.02, 0.03, 0.04),
        doi = c(
            "10.1000/retracted-example",
            "10.1000/eoc-example",
            "10.1000/clean-example",
            ""
        ),
        stringsAsFactors = FALSE
    )

    enriched <- RetractedStudies:::fetch_crossref_status_for_dataset(
        dat,
        session = NULL,
        status_lookup = fixture_status_lookup()
    )

    expect_equal(enriched$retract_date[[1]], as.Date("2023-06-15"))
    expect_true(is.na(enriched$eoc_date[[1]]))
    expect_equal(enriched$eoc_date[[2]], as.Date("2024-02-10"))
    expect_true(is.na(enriched$retract_date[[3]]) && is.na(enriched$eoc_date[[3]]))
    expect_equal(
        enriched$crossref_lookup_status,
        c("ok", "ok", "ok", "missing_doi")
    )
})
