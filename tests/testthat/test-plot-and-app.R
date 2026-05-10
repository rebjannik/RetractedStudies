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

test_that("forest_row_colors applies eoc and retract highlights with retract winning", {
    dat <- data.frame(
        retract_date = as.Date(c(NA, NA, "2024-04-01", "2024-07-01", "2024-04-15")),
        eoc_date = as.Date(c(NA, "2024-03-01", NA, NA, "2024-03-15")),
        stringsAsFactors = FALSE
    )

    timeline <- as.Date("2024-06-01")

    cols <- RetractedStudies:::forest_row_colors(dat, timeline,
        highlight_retract = TRUE, highlight_eoc = TRUE
    )
    expect_equal(cols, c("black", "#FFA500", "#FF0000", "black", "#FF0000"))

    cols_off <- RetractedStudies:::forest_row_colors(dat, timeline,
        highlight_retract = FALSE, highlight_eoc = FALSE
    )
    expect_equal(cols_off, rep("black", nrow(dat)))
})

test_that("forest_label_colors highlights only studies meeting the PubPeer threshold", {
    dat <- data.frame(pubpeer_comments = c(0L, 1L, 5L))

    above_one <- RetractedStudies:::forest_label_colors(dat,
        highlight_pubpeer = TRUE, pubpeer_threshold = 1L
    )
    expect_equal(above_one, c("black", "#3CB371", "#3CB371"))

    above_three <- RetractedStudies:::forest_label_colors(dat,
        highlight_pubpeer = TRUE, pubpeer_threshold = 3L
    )
    expect_equal(above_three, c("black", "black", "#3CB371"))

    off <- RetractedStudies:::forest_label_colors(dat,
        highlight_pubpeer = FALSE, pubpeer_threshold = 1L
    )
    expect_equal(off, rep("black", nrow(dat)))

    null_threshold <- RetractedStudies:::forest_label_colors(dat,
        highlight_pubpeer = TRUE, pubpeer_threshold = NULL
    )
    expect_equal(null_threshold, c("black", "#3CB371", "#3CB371"))
})

test_that("forest_plot_height enforces a 600 floor and scales above it", {
    expect_equal(RetractedStudies:::forest_plot_height(0), 600)
    expect_equal(RetractedStudies:::forest_plot_height(5), 600)
    expect_equal(RetractedStudies:::forest_plot_height(20), 1000)
})

test_that("blank_study_slab preserves the character width of each study id", {
    ids <- c("A", "Study 12", "")
    blanks <- RetractedStudies:::blank_study_slab(ids)

    expect_equal(nchar(blanks), nchar(ids))
    expect_true(all(grepl("^ *$", blanks)))
})

# Traceability notes
# FR7 (red bars / orange bars in forest plot) is covered by the forest_row_colors tests above.
# NFR3 (forest plot rendered within reasonable response time) is covered below.
# Out of scope here (need shinytest2): FR6 timeline slider, FR8 reader-comment indicator,
# NFR2 ease of use, NFR4 dynamic update latency. NFR1, NFR5, NFR8-NFR13 are verified by
# CI / R CMD check / inspection rather than by testthat.

test_that("FR7: orange EoC color survives when both highlights are on but no retraction shadows it", {
    dat <- data.frame(
        retract_date = as.Date(c(NA, NA)),
        eoc_date = as.Date(c(NA, "2024-03-01")),
        stringsAsFactors = FALSE
    )

    cols <- RetractedStudies:::forest_row_colors(
        dat,
        timeline = as.Date("2024-06-01"),
        highlight_retract = TRUE,
        highlight_eoc = TRUE
    )

    expect_equal(cols, c("black", "#FFA500"))
})

test_that("NFR3: plot_forest_status renders a 50-row dataset within a loose time budget", {
    set.seed(1)
    dat <- data.frame(
        study_id = sprintf("Study %02d", seq_len(50)),
        yi = rnorm(50, mean = 0.1, sd = 0.05),
        vi = runif(50, 0.005, 0.05),
        doi = sprintf("10.1/test-%02d", seq_len(50)),
        retract_date = as.Date(NA),
        eoc_date = as.Date(NA),
        pubpeer_comments = 0L,
        stringsAsFactors = FALSE
    )

    model <- RetractedStudies:::fit_meta_model(dat)
    file <- tempfile(fileext = ".pdf")
    grDevices::pdf(file)
    on.exit(grDevices::dev.off(), add = TRUE)

    elapsed <- system.time(
        RetractedStudies:::plot_forest_status(
            dat = dat,
            res_filtered = model,
            res_full = model,
            timeline = as.Date("2024-06-01"),
            highlight_retract = TRUE,
            highlight_eoc = TRUE,
            highlight_pubpeer = FALSE,
            pubpeer_threshold = 1L,
            show_original_model = TRUE
        )
    )[["elapsed"]]

    expect_lt(elapsed, 5)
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
