test_that("normalize_study_data standardizes names, dates, and drops empty rows", {
    raw <- data.frame(
        ` Study_ID ` = c(" Study A ", ""),
        ` YI ` = c("0.25", ""),
        ` VI ` = c("0.04", ""),
        ` DOI ` = c(" 10.1000/test ", ""),
        ` Retract_Date ` = c("2025-01-02", NA),
        stringsAsFactors = FALSE,
        check.names = FALSE
    )

    dat <- RetractedStudies:::normalize_study_data(raw)

    expect_equal(names(dat), c("study_id", "yi", "vi", "doi", "retract_date", "eoc_date"))
    expect_equal(nrow(dat), 1)
    expect_equal(dat$study_id[[1]], "Study A")
    expect_equal(dat$doi[[1]], "10.1000/test")
    expect_equal(dat$yi[[1]], 0.25)
    expect_equal(dat$vi[[1]], 0.04)
    expect_s3_class(dat$retract_date, "Date")
    expect_true(is.na(dat$eoc_date[[1]]))
})

test_that("validate_study_data reports missing study ids and non-numeric columns", {
    missing_id <- data.frame(
        study_id = c("", "Study B"),
        yi = c(0.1, 0.2),
        vi = c(0.01, 0.02),
        doi = c("10.1/a", "10.1/b"),
        stringsAsFactors = FALSE
    )

    invalid_vi <- data.frame(
        study_id = "Study A",
        yi = 0.1,
        vi = NA_real_,
        doi = "10.1/a",
        stringsAsFactors = FALSE
    )

    expect_false(RetractedStudies:::validate_study_data(missing_id)$valid)
    expect_match(RetractedStudies:::validate_study_data(missing_id)$message, "study_id")
    expect_false(RetractedStudies:::validate_study_data(invalid_vi)$valid)
    expect_match(RetractedStudies:::validate_study_data(invalid_vi)$message, "vi must be numeric")
})

# Traceability: FR1 (user can upload their own data)

test_that("FR1a: import_study_csv reads a comma-separated fixture", {
    dat <- RetractedStudies:::import_study_csv(fixture_path("sample_meta.csv"))

    expect_true(all(RetractedStudies:::required_study_columns() %in% names(dat)))
    expect_equal(nrow(dat), 5)
    expect_equal(dat$study_id[[1]], "Study A")
    expect_equal(dat$yi[[1]], 0.10)
})

test_that("FR1b: import_study_csv reads a semicolon-separated fixture", {
    dat <- RetractedStudies:::import_study_csv(fixture_path("sample_meta_semicolon.csv"))

    expect_equal(nrow(dat), 3)
    expect_equal(dat$study_id, c("Study A", "Study B", "Study C"))
    expect_equal(dat$vi[[2]], 0.020)
})

test_that("FR1c: validate_study_data flags malformed CSV with missing required column", {
    raw <- read.csv(fixture_path("sample_meta_malformed.csv"), stringsAsFactors = FALSE)

    expect_error(
        RetractedStudies:::normalize_study_data(raw),
        "Missing required column"
    )

    check <- RetractedStudies:::validate_study_data(raw)
    expect_false(check$valid)
    expect_match(check$message, "vi")
})

test_that("FR1d: normalize_study_data drops fully empty rows and trims whitespace", {
    messy <- data.frame(
        study_id = c("  Study A  ", "", "  ", "Study B"),
        yi = c("0.1", NA, NA, "0.2"),
        vi = c("0.01", NA, NA, "0.02"),
        doi = c("  10.1/a  ", "", "", "10.1/b"),
        stringsAsFactors = FALSE
    )

    dat <- RetractedStudies:::normalize_study_data(messy)

    expect_equal(nrow(dat), 2)
    expect_equal(dat$study_id, c("Study A", "Study B"))
    expect_equal(dat$doi, c("10.1/a", "10.1/b"))
})

test_that("ci_to_variance uses (upper - lower) / 3.92 on a symmetric linear CI", {
    out <- RetractedStudies:::ci_to_variance(0.25, 0.05, 0.45, ratio_scale = FALSE)

    expect_equal(out$yi, 0.25)
    expect_equal(out$vi, ((0.45 - 0.05) / (2 * qnorm(0.975)))^2, tolerance = 1e-10)
})

test_that("ci_to_variance log-transforms ratio inputs before computing vi", {
    out <- RetractedStudies:::ci_to_variance(3.17, 0.13, 79.71, ratio_scale = TRUE)

    expect_equal(out$yi, log(3.17), tolerance = 1e-10)
    expected_vi <- ((log(79.71) - log(0.13)) / (2 * qnorm(0.975)))^2
    expect_equal(out$vi, expected_vi, tolerance = 1e-10)
})

test_that("normalize_study_data accepts ci_lower / ci_upper instead of vi", {
    raw <- data.frame(
        study_id = c("Study A", "Study B"),
        yi = c(0.25, 0.10),
        ci_lower = c(0.05, -0.10),
        ci_upper = c(0.45, 0.30),
        doi = c("10.1/a", "10.1/b"),
        stringsAsFactors = FALSE
    )

    dat <- RetractedStudies:::normalize_study_data(raw)

    expect_true(all(RetractedStudies:::required_study_columns() %in% names(dat)))
    expect_false("ci_lower" %in% names(dat))
    expect_equal(nrow(dat), 2)
    expect_equal(dat$vi[[1]], ((0.45 - 0.05) / (2 * qnorm(0.975)))^2, tolerance = 1e-10)
})

test_that("import_study_csv detects CI format and converts to canonical vi", {
    dat <- RetractedStudies:::import_study_csv(fixture_path("sample_meta_ci.csv"))

    expect_equal(attr(dat, "input_format"), "ci")
    expect_true(all(RetractedStudies:::required_study_columns() %in% names(dat)))
    expect_equal(nrow(dat), 3)
    expect_equal(dat$vi[[1]], ((0.45 - 0.05) / (2 * qnorm(0.975)))^2, tolerance = 1e-10)

    ci_data <- attr(dat, "ci_data")
    expect_false(is.null(ci_data))
    expect_equal(ci_data$ci_lower[[1]], 0.05)
})

test_that("import_study_csv applies ratio-scale log transform when requested", {
    dat <- RetractedStudies:::import_study_csv(
        fixture_path("sample_meta_ci_ratio.csv"),
        ratio_scale = TRUE
    )

    expect_equal(dat$yi[[1]], log(3.17), tolerance = 1e-10)
    expect_equal(
        dat$vi[[1]],
        ((log(79.71) - log(0.13)) / (2 * qnorm(0.975)))^2,
        tolerance = 1e-10
    )
})

test_that("import_study_csv detects comma and semicolon separators", {
    comma_path <- tempfile(fileext = ".csv")
    semi_path <- tempfile(fileext = ".csv")

    writeLines(
        c(
            "study_id,yi,vi,doi",
            "Study A,0.1,0.01,10.1/a"
        ),
        comma_path
    )

    writeLines(
        c(
            "study_id;yi;vi;doi",
            "Study B;0.2;0.02;10.1/b"
        ),
        semi_path
    )

    comma_dat <- RetractedStudies:::import_study_csv(comma_path)
    semi_dat <- RetractedStudies:::import_study_csv(semi_path)

    expect_equal(comma_dat$study_id[[1]], "Study A")
    expect_equal(semi_dat$study_id[[1]], "Study B")
})
