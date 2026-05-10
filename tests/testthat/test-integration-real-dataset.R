# Traceability: NFR7 (R package works on real meta-analysis datasets)
# End-to-end pipeline using a CSV fixture and recorded Crossref payloads via
# function injection. No live network calls — keeps the test deterministic.

test_that("NFR7: full pipeline runs on a fixture meta-analysis dataset without errors", {
    dat <- RetractedStudies:::import_study_csv(fixture_path("sample_meta.csv"))

    enriched <- RetractedStudies:::fetch_crossref_status_for_dataset(
        dat,
        session = NULL,
        status_lookup = fixture_status_lookup()
    )
    enriched$pubpeer_comments <- 0L

    expect_true(any(!is.na(enriched$retract_date)))
    expect_true(any(!is.na(enriched$eoc_date)))
    expect_true("missing_doi" %in% enriched$crossref_lookup_status)

    filtered <- RetractedStudies:::filter_studies(
        dat = enriched,
        selected_studies = enriched$study_id,
        timeline = as.Date("2024-06-01"),
        remove_retract = TRUE,
        remove_eoc = TRUE
    )

    expect_false(any(filtered$study_id %in% c("Study B", "Study C")))

    model_full <- RetractedStudies:::fit_meta_model(enriched)
    model_filtered <- RetractedStudies:::fit_meta_model(filtered)
    expect_s3_class(model_full, "rma.uni")
    expect_s3_class(model_filtered, "rma.uni")

    file <- tempfile(fileext = ".pdf")
    grDevices::pdf(file)
    on.exit(grDevices::dev.off(), add = TRUE)

    expect_invisible(RetractedStudies:::plot_forest_status(
        dat = filtered,
        res_filtered = model_filtered,
        res_full = model_full,
        timeline = as.Date("2024-06-01"),
        highlight_retract = TRUE,
        highlight_eoc = TRUE,
        highlight_pubpeer = FALSE,
        pubpeer_threshold = 1L,
        show_original_model = TRUE
    ))
})
