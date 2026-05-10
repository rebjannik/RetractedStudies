fixture_path <- function(name) {
    testthat::test_path("fixtures", name)
}

read_fixture_json <- function(name) {
    jsonlite::fromJSON(fixture_path(name), simplifyVector = FALSE)
}

fixture_status_lookup <- function(retracted_doi = "10.1000/retracted-example",
                                  eoc_doi = "10.1000/eoc-example") {
    retracted <- read_fixture_json("crossref_retracted.json")
    eoc <- read_fixture_json("crossref_eoc.json")
    clean <- read_fixture_json("crossref_clean.json")

    base <- function() list(
        retract_date = NA,
        eoc_date = NA,
        crossref_lookup_status = "ok",
        crossref_lookup_error = NA_character_
    )

    function(doi) {
        if (is.na(doi) || trimws(doi) == "") {
            res <- base()
            res$crossref_lookup_status <- "missing_doi"
            return(res)
        }

        if (identical(doi, retracted_doi)) {
            return(RetractedStudies:::extract_status_dates_from_updates(
                base(),
                retracted$message$`update-to`
            ))
        }

        if (identical(doi, eoc_doi)) {
            return(RetractedStudies:::extract_status_dates_from_updates(
                base(),
                eoc$message$`update-to`
            ))
        }

        RetractedStudies:::extract_status_dates_from_updates(
            base(),
            clean$message$`update-to`
        )
    }
}
