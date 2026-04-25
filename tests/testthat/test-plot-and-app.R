test_that("plot_forest_status renders without error for populated and empty data", {
    dat <- data.frame(
        study_id = c("Study A", "Study B"),
        yi = c(0.1, 0.2),
        vi = c(0.01, 0.02),
        doi = c("10.1/a", "10.1/b"),
        retract_date = as.Date(c(NA, "2024-05-01")),
        eoc_date = as.Date(c(NA, NA)),
        pubpeer_comments = c(0L, 3L),
        stringsAsFactors = FALSE
    )

    model <- RetractedStudies:::fit_meta_model(dat)
    file <- tempfile(fileext = ".pdf")

    grDevices::pdf(file)
    on.exit(grDevices::dev.off(), add = TRUE)

    expect_invisible(RetractedStudies:::plot_forest_status(
        dat = dat,
        res_filtered = model,
        res_full = model,
        timeline = as.Date("2024-06-01"),
        highlight_retract = TRUE,
        highlight_eoc = TRUE,
        highlight_pubpeer = TRUE,
        pubpeer_threshold = 1L,
        show_original_model = TRUE
    ))

    expect_invisible(RetractedStudies:::plot_forest_status(
        dat = dat[0, , drop = FALSE],
        res_filtered = NULL,
        res_full = NULL,
        timeline = as.Date("2024-06-01")
    ))
})

test_that("run_retractor_app returns a shiny app object", {
    app <- RetractedStudies::run_retractor_app(data.frame(
        study_id = "Study A",
        yi = 0.1,
        vi = 0.01,
        doi = "10.1/a",
        stringsAsFactors = FALSE
    ))

    expect_s3_class(app, "shiny.appobj")
})

test_that("render_crossref_warning appears only for failed DOI lookups", {
    dat <- data.frame(
        study_id = c("Study A", "Study B"),
        doi = c("10.1/a", "10.1/b"),
        crossref_lookup_status = c("ok", "failed"),
        stringsAsFactors = FALSE
    )

    warning_ui <- RetractedStudies:::render_crossref_warning(dat)
    warning_html <- paste(as.character(warning_ui), collapse = " ")

    expect_match(warning_html, "1 Crossref DOI lookup failed")
    expect_match(warning_html, "Study B")
    expect_match(warning_html, "10.1/b")
    expect_null(RetractedStudies:::render_crossref_warning(dat[1, , drop = FALSE]))
})
