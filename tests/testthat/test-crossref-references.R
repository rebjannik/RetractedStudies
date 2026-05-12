make_fetcher <- function(refs, total = nrow(refs), error = NA_character_) {
    with_doi <- sum(!is.na(refs$doi) & nzchar(refs$doi))
    function(doi) {
        list(
            references = refs,
            total = total,
            with_doi = with_doi,
            without_doi = total - with_doi,
            error = error
        )
    }
}

test_that("fetch_crossref_references reports an error when DOI is blank", {
    result <- RetractedStudies:::fetch_crossref_references("")

    expect_equal(result$total, 0L)
    expect_false(is.na(result$error))
})

test_that("check_references_retraction_status flags retracted citations", {
    refs <- data.frame(
        key = c("a", "b", "c"),
        doi = c("10.1/retracted", "10.1/clean", "10.1/eoc"),
        unstructured = c("Retracted citation", "Clean citation", "EoC citation"),
        stringsAsFactors = FALSE
    )

    lookup <- function(doi) {
        base <- list(
            retract_date = NA,
            eoc_date = NA,
            crossref_lookup_status = "ok",
            crossref_lookup_error = NA_character_
        )
        if (identical(doi, "10.1/retracted")) base$retract_date <- "2023-06-15"
        if (identical(doi, "10.1/eoc")) base$eoc_date <- "2024-02-10"
        base
    }

    result <- RetractedStudies:::check_references_retraction_status(
        "10.1/parent",
        session = NULL,
        status_lookup = lookup,
        reference_fetcher = make_fetcher(refs)
    )

    expect_equal(result$total, 3L)
    expect_equal(result$checked, 3L)
    expect_equal(result$without_doi, 0L)
    expect_equal(nrow(result$flagged), 2L)
    expect_setequal(result$flagged$doi, c("10.1/retracted", "10.1/eoc"))
    expect_equal(
        result$flagged$retract_date[result$flagged$doi == "10.1/retracted"],
        as.Date("2023-06-15")
    )
    expect_equal(
        result$flagged$eoc_date[result$flagged$doi == "10.1/eoc"],
        as.Date("2024-02-10")
    )
})

test_that("check_references_retraction_status reports references without DOIs", {
    refs <- data.frame(
        key = c("a", "b"),
        doi = c("10.1/retracted", NA_character_),
        unstructured = c(NA_character_, "Smith J. Some paper. 2010."),
        stringsAsFactors = FALSE
    )

    lookup <- function(doi) {
        list(
            retract_date = if (identical(doi, "10.1/retracted")) "2023-06-15" else NA,
            eoc_date = NA,
            crossref_lookup_status = "ok",
            crossref_lookup_error = NA_character_
        )
    }

    result <- RetractedStudies:::check_references_retraction_status(
        "10.1/parent",
        session = NULL,
        status_lookup = lookup,
        reference_fetcher = make_fetcher(refs)
    )

    expect_equal(result$total, 2L)
    expect_equal(result$checked, 1L)
    expect_equal(result$without_doi, 1L)
    expect_equal(nrow(result$flagged), 1L)
})

test_that("check_references_retraction_status propagates fetcher errors", {
    fetcher <- function(doi) {
        list(
            references = data.frame(
                key = character(), doi = character(), unstructured = character(),
                stringsAsFactors = FALSE
            ),
            total = 0L,
            with_doi = 0L,
            without_doi = 0L,
            error = "boom"
        )
    }

    result <- RetractedStudies:::check_references_retraction_status(
        "10.1/parent",
        session = NULL,
        status_lookup = function(doi) stop("should not be called"),
        reference_fetcher = fetcher
    )

    expect_equal(result$error, "boom")
    expect_equal(nrow(result$flagged), 0L)
})

test_that("check_references_retraction_status returns empty result when no DOIs are deposited", {
    refs <- data.frame(
        key = c("a"),
        doi = NA_character_,
        unstructured = "Smith J. Some paper. 2010.",
        stringsAsFactors = FALSE
    )

    result <- RetractedStudies:::check_references_retraction_status(
        "10.1/parent",
        session = NULL,
        status_lookup = function(doi) stop("should not be called"),
        reference_fetcher = make_fetcher(refs)
    )

    expect_equal(result$total, 1L)
    expect_equal(result$checked, 0L)
    expect_equal(result$without_doi, 1L)
    expect_equal(nrow(result$flagged), 0L)
})
