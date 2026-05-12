sample_analysis_data <- function() {
    data.frame(
        study_id = c("Study A", "Study B", "Study C"),
        yi = c(0.1, 0.2, 0.3),
        vi = c(0.01, 0.02, 0.03),
        doi = c("10.1/a", "10.1/b", "10.1/c"),
        retract_date = as.Date(c(NA, "2024-05-01", NA)),
        eoc_date = as.Date(c(NA, NA, "2024-03-01")),
        pubpeer_comments = c(0L, 4L, 1L),
        stringsAsFactors = FALSE
    )
}

test_that("filter_studies applies selection, timeline, and PubPeer rules together", {
    dat <- sample_analysis_data()

    filtered <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = c("Study A", "Study B", "Study C"),
        timeline = as.Date("2024-06-01"),
        remove_retract = TRUE,
        remove_eoc = TRUE,
        remove_pubpeer = TRUE,
        pubpeer_threshold = 2
    )

    expect_equal(filtered$study_id, "Study A")
})

test_that("fit_meta_model and summarize_meta_model produce stable output", {
    dat <- sample_analysis_data()

    model <- RetractedStudies:::fit_meta_model(dat)
    summary_table <- RetractedStudies:::summarize_meta_model(model)

    expect_s3_class(model, "rma.uni")
    expect_equal(summary_table$Metric, c("Pooled Estimate", "I^2 (Heterogeneity)", "tau^2 (Between-study var)", "P-value"))
})

# Traceability: FR3 (selectable inclusion), FR4 (highlight — covered in test-plot-and-app.R via forest_row_colors), FR5 (remove retractions/EoCs)

test_that("FR3: selected_studies restricts the returned rows to that subset", {
    dat <- sample_analysis_data()

    only_a_b <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = c("Study A", "Study B"),
        timeline = as.Date("2024-06-01")
    )
    expect_equal(only_a_b$study_id, c("Study A", "Study B"))

    none <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = character(0),
        timeline = as.Date("2024-06-01")
    )
    expect_equal(nrow(none), 0)
})

test_that("FR5a: remove_retract drops studies retracted on or before the timeline", {
    dat <- sample_analysis_data()

    out <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = dat$study_id,
        timeline = as.Date("2024-06-01"),
        remove_retract = TRUE
    )

    expect_false("Study B" %in% out$study_id)
    expect_true(all(c("Study A", "Study C") %in% out$study_id))
})

test_that("FR5b: remove_eoc drops studies with an EoC on or before the timeline", {
    dat <- sample_analysis_data()

    out <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = dat$study_id,
        timeline = as.Date("2024-06-01"),
        remove_eoc = TRUE
    )

    expect_false("Study C" %in% out$study_id)
    expect_true(all(c("Study A", "Study B") %in% out$study_id))
})

test_that("FR5c: combined removal drops the union of retracted and EoC studies", {
    dat <- sample_analysis_data()

    out <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = dat$study_id,
        timeline = as.Date("2024-06-01"),
        remove_retract = TRUE,
        remove_eoc = TRUE
    )

    expect_equal(out$study_id, "Study A")
})

test_that("FR5d: remove_lookup_failed drops rows with crossref_lookup_status == 'failed'", {
    dat <- sample_analysis_data()
    dat$crossref_lookup_status <- c("ok", "failed", "ok")

    out <- RetractedStudies:::filter_studies(
        dat = dat,
        selected_studies = dat$study_id,
        timeline = as.Date("2024-06-01"),
        remove_lookup_failed = TRUE
    )

    expect_equal(out$study_id, c("Study A", "Study C"))
})

test_that("timeline_range uses status dates when present and falls back otherwise", {
    with_dates <- RetractedStudies:::timeline_range(sample_analysis_data())
    empty_dates <- RetractedStudies:::timeline_range(data.frame(
        retract_date = as.Date(c(NA, NA)),
        eoc_date = as.Date(c(NA, NA))
    ))

    expect_true(with_dates$min < with_dates$max)
    expect_equal(empty_dates$max, Sys.Date())
})
