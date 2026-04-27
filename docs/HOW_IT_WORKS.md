# RetractedStudies — How the Application Works (Code-Level Walkthrough)

A comprehensive, file-by-file, function-by-function explanation of how the
`RetractedStudies` R Shiny package operates end-to-end. This document is meant
to give a developer a complete mental model of the runtime: what each piece of
code does, what data flows between them, when functions get called, and what
invariants they preserve.

> Repository: `RetractedStudies` (R package + Shiny app)
> Entry point: `run_app.R`
> Exported function: `run_retractor_app(data = NULL)`
> Sources: `R/*.R`

---

## 1. High-level summary

`RetractedStudies` is an R Shiny application that augments classical
meta-analysis forest plots with publication-status awareness. Given a small
table of meta-analytic effect sizes (`yi`, `vi`) per study and their DOIs, the
app:

1. Lets the user **import or edit** the rows in a DataTable.
2. **Enriches** each row by querying:
   - **Crossref** (`https://api.crossref.org/works/<doi>`) to detect retraction
     dates (`retract_date`) and expression-of-concern dates (`eoc_date`).
   - **PubPeer** (`https://pubpeer.com/api/search/`) to count post-publication
     comments (`pubpeer_comments`).
3. Fits a random-effects meta-analysis model with `metafor::rma()` on both the
   full set and the user-filtered subset.
4. Renders a **status-aware forest plot**:
   - Rows are colored by retraction / EoC status as of a user-chosen
     **timeline date**.
   - Study labels are colored if their PubPeer comment count exceeds a
     threshold.
   - Optionally overlays the original (unfiltered) pooled estimate as a
     dotted reference polygon for visual comparison.
5. Surfaces a **warning panel** for any DOI whose Crossref lookup failed (so
   the user knows status is *unknown*, not *clean*).
6. Allows the user to **download** the rendered forest plot as a PNG.

The package is structured as a normal R package (`DESCRIPTION`, `NAMESPACE`,
`man/`, `tests/testthat/`), but `run_app.R` also sources the modules directly
so the app can be launched script-style with `Rscript run_app.R`.

---

## 2. Repository layout

```
RetractedStudies/
├── DESCRIPTION                  # Package metadata + Imports/Suggests
├── NAMESPACE                    # Exports run_retractor_app, imports shiny
├── LICENSE / README.md
├── run_app.R                    # Sources R/*.R + script-mode launcher
├── RetractedStudies.Rproj
├── Data/
│   └── data.R                   # roxygen docs for sample dataset stub
├── R/
│   ├── study_data.R             # Row-contract: schema, normalize, validate, CSV import
│   ├── status_crossref.R        # Crossref enrichment (retract_date, eoc_date)
│   ├── status_pubpeer.R         # PubPeer enrichment (pubpeer_comments)
│   ├── analysis.R               # Pipeline orchestration, filtering, modeling, summary
│   ├── plot_forest.R            # Status-aware forest plot rendering
│   ├── app_ui.R                 # Shiny UI (CSS + layout)
│   ├── app_server.R             # Shiny server (reactive state + orchestration)
│   └── run_retractor_app.R      # Public entry point that wires UI + server
├── docs/
│   ├── architecture.md          # Auto-generated architecture map
│   ├── data_flow.mmd            # Mermaid data-flow diagram source
│   └── function_call_graph.mmd  # Mermaid call-graph source
├── man/                         # roxygen2-generated .Rd help files
├── scripts/
│   └── generate_architecture_diagram.R
├── tests/
│   ├── testthat.R
│   └── testthat/
│       ├── test-analysis.R
│       ├── test-plot-and-app.R
│       ├── test-status-services.R
│       └── test-study-data.R
└── metadata.json
```

### Dependencies (`DESCRIPTION`)

- **Runtime imports**: `shiny`, `DT`, `dplyr`, `metafor`, `httr2`, `curl`,
  `jsonlite`.
- **Suggests**: `testthat (>= 3.0.0)`.
- **R**: `>= 4.1.0`.

### Namespace (`NAMESPACE`)

```r
export(run_retractor_app)
import(shiny)
```

Only `run_retractor_app()` is exported. Everything else is internal
(`@keywords internal` in roxygen) and is accessed in tests via
`RetractedStudies:::name`.

---

## 3. Application entry point

### 3.1 `run_app.R` — script + module loader

```r
source("R/study_data.R")
source("R/status_crossref.R")
source("R/status_pubpeer.R")
source("R/analysis.R")
source("R/plot_forest.R")
source("R/app_ui.R")
source("R/app_server.R")
source("R/run_retractor_app.R")

if (!interactive()) {
    data <- data.frame(
        study_id = paste("Study", 1:6),
        yi = c(0.2, 0.5, -0.1, 0.3, 0.4, 0.1),
        vi = c(0.01, 0.02, 0.015, 0.01, 0.01, 0.03),
        doi = c(
            "10.1155/2022/3619308",        # Retracted (updated-by)
            "10.1177/17588359231172420",   # Retracted (update-to)
            "10.1016/j.jbi.2008.05.006",   # Normal
            "10.1073/pnas.1602418113",     # Not in Crossref (as of 2026-02-21)
            "10.1371/journal.pgen.1010706",# EoC only
            "10.2147/ott.s280912"          # Both retracted and EoC
        )
    )
    run_retractor_app(data)
}
```

This file does two things:

1. **Module loading via `source()`** — useful when the project is run as a
   script (without `devtools::load_all()` or `library(RetractedStudies)`).
   It also means tests and helper scripts that rely on the package
   namespace get the same definitions.
2. **Script-mode launcher** — when `Rscript run_app.R` is run
   non-interactively, a hand-curated 6-row dataset is fed into the app. Each
   DOI deliberately exercises a different Crossref edge case (clean,
   `update-to`, `updated-by`, missing, EoC-only, both retracted + EoC).

### 3.2 `R/run_retractor_app.R` — public entry function

```r
run_retractor_app <- function(data = NULL) {
    library(shiny)

    initial_data <- NULL
    if (!is.null(data)) {
        initial_data <- tryCatch(
            normalize_study_data(data)[, required_study_columns(), drop = FALSE],
            error = function(e) {
                warning(sprintf("Ignoring initial data: %s", e$message))
                NULL
            }
        )
    }

    shinyApp(ui = app_ui(), server = app_server(initial_data))
}
```

Key behaviors:

- **Defensive seeding**: any `data` argument is normalized first. If
  normalization throws (e.g., missing required column), the app falls back to
  an empty editable grid and emits a warning instead of crashing.
- **Schema pinning**: only the canonical columns from `required_study_columns()`
  are passed in as initial state. Date columns are not seeded; they will be
  re-derived during `Enter Analysis`.
- **Returns** a `shiny.appobj`, which is what `Rscript` and interactive
  callers want.

---

## 4. The study-row contract — `R/study_data.R`

This file owns *the* canonical input schema used everywhere else. It is
deliberately small and free of Shiny dependencies.

### 4.1 `required_study_columns()`

```r
required_study_columns <- function() {
    c("study_id", "yi", "vi", "doi")
}
```

The contract has exactly four user-supplied columns. Status columns
(`retract_date`, `eoc_date`, `crossref_lookup_status`,
`crossref_lookup_error`, `pubpeer_comments`) are **derived** during
enrichment and never required from the user.

### 4.2 `empty_study_template()`

```r
empty_study_template <- function() {
    data.frame(
        study_id = "",
        yi = NA_real_,
        vi = NA_real_,
        doi = "",
        stringsAsFactors = FALSE
    )
}
```

A one-row template used for two purposes:

- Seeding the editable Shiny `reactiveVal()` so the DataTable shows the
  expected columns even before any user input.
- Returning a shape-preserving zero-row frame from filter/normalize paths
  (via `empty_study_template()[0, ]`).

### 4.3 `normalize_study_data(dat)`

Performs schema normalization:

1. `tolower(trimws(names(dat)))` — column names become canonical.
2. Asserts all four required columns are present; otherwise `stop()` with
   the missing names listed.
3. Keeps only required + optionally `retract_date` / `eoc_date` columns.
4. Coerces:
   - `study_id`, `doi` → trimmed character.
   - `yi`, `vi` → numeric (with `suppressWarnings`, so non-numeric becomes
     `NA`).
   - `retract_date`, `eoc_date` → `Date`. If those columns are absent, they
     are added as `as.Date(NA)`.
5. Drops fully-empty rows (where `study_id == ""`, both numeric columns are
   `NA`, and `doi == ""`). This is what lets users add a blank row in the UI
   and still pass validation as long as they fill it before submitting.

Test coverage: `test-study-data.R` confirms it lowercases names, trims
whitespace, parses dates, coerces numerics, and drops fully-empty rows.

### 4.4 `validate_study_data(dat)`

Returns a `list(valid = TRUE/FALSE, message = "...")` instead of throwing.
Reasoning: the Shiny layer needs to display validation problems as
notifications, not as hard errors that kill the reactive graph.

Validation order (short-circuiting, returns the first failure):

1. `nrow(dat) >= 1`.
2. All four required columns present.
3. `study_id` non-empty (no `NA`, no `""` after trim).
4. `yi` is numeric / non-NA in every row.
5. `vi` is numeric / non-NA in every row.

If all checks pass, returns `list(valid = TRUE, message = "OK")`.

### 4.5 `detect_csv_separator(first_line)` and `import_study_csv(path)`

```r
detect_csv_separator <- function(first_line) {
    seps <- c(";", ",")
    matches <- seps[sapply(seps, function(x) grepl(x, first_line, fixed = TRUE))]
    if (length(matches) < 1) return(",")
    matches[[1]]
}

import_study_csv <- function(path) {
    first_line <- readLines(path, n = 1)
    sep <- detect_csv_separator(first_line)
    dat <- read.csv(path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE)
    normalize_study_data(dat)
}
```

- `;` is checked **before** `,` so European-style CSVs (semicolon delimiters
  with comma-as-decimal upstream) get the correct separator. If a line
  contains both `;` and `,`, the first match in `seps` order wins —
  intentionally biased toward `;`.
- The importer immediately re-normalizes through the canonical contract so
  downstream code never has to special-case raw CSV input.

---

## 5. Crossref enrichment — `R/status_crossref.R`

Goal: for each DOI, derive `retract_date` and `eoc_date` from the Crossref
`update-to` and `updated-by` metadata blocks, and record per-row lookup
status so the UI can warn the user when the truth is unknown.

### 5.1 `extract_status_dates_from_updates(res, updates)`

```r
for (update in updates) {
    u_type <- update$type
    u_date_parts <- update$updated$`date-parts`[[1]]

    if (is.null(u_date_parts) || length(u_date_parts) < 3) next

    u_date_str <- sprintf("%04d-%02d-%02d", u_date_parts[[1]], u_date_parts[[2]], u_date_parts[[3]])
    retraction_keywords <- c("retract", "removal", "withdraw", "cancelled", "redact")

    if (grepl(paste(retraction_keywords, collapse = "|"), u_type, ignore.case = TRUE)) {
        res$retract_date <- u_date_str
    } else if (grepl("concern", u_type, ignore.case = TRUE)) {
        res$eoc_date <- u_date_str
    }
}
```

Behavior:

- Iterates either the `update-to` or `updated-by` list returned by Crossref
  (both have the same shape).
- Skips updates without complete year-month-day parts (Crossref sometimes
  returns partial dates).
- Classification is keyword-based, *case-insensitive*:
  - **Retraction-class** types (`retract`, `removal`, `withdraw`,
    `cancelled`, `redact`) → fill `retract_date`.
  - **Concern-class** types (anything containing `concern`) → fill
    `eoc_date`.
- Last write wins: if there are multiple updates of the same class the most
  recent one in the iteration order overwrites earlier ones.

### 5.2 `get_status_dates(doi)` — single-DOI lookup

```r
res <- list(
    retract_date = NA, eoc_date = NA,
    crossref_lookup_status = "ok",
    crossref_lookup_error = NA_character_
)

res <- tryCatch({
    if (is.na(doi) || trimws(doi) == "") {
        res$crossref_lookup_status <- "missing_doi"
        return(res)
    }

    req <- httr2::request(paste0("https://api.crossref.org/works/", doi))
    resp <- httr2::req_perform(req)
    metadata <- httr2::resp_body_json(resp)

    update_to  <- metadata$message$`update-to`
    updated_by <- metadata$message$`updated-by`

    res <- extract_status_dates_from_updates(res, update_to)
    res <- extract_status_dates_from_updates(res, updated_by)
    res
},
error = function(e) {
    warning(paste("Failed to fetch DOI:", doi))
    list(retract_date = NA, eoc_date = NA,
         crossref_lookup_status = "failed",
         crossref_lookup_error = conditionMessage(e))
})
```

Three distinct outcomes are encoded in `crossref_lookup_status`:

| Status | When |
|---|---|
| `ok` | DOI was looked up and Crossref returned parsable JSON |
| `missing_doi` | DOI is `NA` or blank |
| `failed` | The HTTP request or JSON parse threw |

This is critical for UX: a DOI that *fails* to resolve is **not** the same as
a DOI that resolved with no retractions. The `failed` rows are surfaced in a
warning banner so the user knows to double-check them manually.

Both `update-to` and `updated-by` are checked because Crossref records the
relationship from both ends. For some DOIs the retraction record is
expressed as the original work pointing at its retraction notice
(`update-to`); for others the retraction notice points back at the
original (`updated-by`).

### 5.3 `fetch_crossref_status_for_dataset(dat, session, status_lookup)`

The dataset-level enricher:

- Pre-allocates four parallel vectors of length `nrow(dat)`:
  `retract_dates`, `eoc_dates`, `lookup_status` (default `"missing_doi"`),
  `lookup_error`.
- Computes `has_doi` mask. If no row has a DOI, attaches the four columns
  as-is and returns early.
- Defines `enrich_row(i)` as a closure that updates the parallel vectors
  via `<<-`. It wraps the lookup in another `tryCatch` so even if the
  injected `status_lookup` (defaulting to `get_status_dates`) crashes
  unexpectedly, the row is recorded as `failed` with the error message.
- Two branches for progress reporting:
  - **No Shiny session** (e.g., from tests or scripts): a `txtProgressBar`
    on stdout.
  - **Shiny session present** (default `shiny::getDefaultReactiveDomain()`):
    `shiny::withProgress(...)` so the user sees an in-app spinner with
    "Fetching status from Crossref...".
- After the loop, attaches the four columns and returns the data frame.

The `status_lookup` parameter is the **seam for testing**:
`tests/testthat/test-status-services.R` passes a stub function that returns
canned results or throws to assert the `failed` / `ok` branches.

---

## 6. PubPeer enrichment — `R/status_pubpeer.R`

PubPeer does not provide a documented public API for DOI search; the app
mimics what its web UI does, which requires obtaining the page's
CSRF token and replaying it.

### 6.1 `get_pubpeer_csrf_token(handle)`

Fetches `https://pubpeer.com/search?q=test` with `curl::curl_fetch_memory`,
then extracts the token from the page HTML using a regex against the
`<meta name="csrf-token" content="…">` tag. Returns `NULL` on any error.

### 6.2 `extract_pubpeer_comment_count(publications)`

The PubPeer search response contains a `publications` array; each
publication has a `comments_total` field. The function:

- Returns `0L` for `NULL`, empty list, or non-data-frame payloads.
- Sums `comments_total` across rows when `publications` is a populated
  data frame, with `na.rm = TRUE`.

Test coverage in `test-status-services.R` exercises the empty, list-empty,
and populated cases.

### 6.3 `get_pubpeer_comment_count(doi, handle, csrf_token)`

Single-DOI lookup with full short-circuiting:

- Empty / `NA` DOI → `0L`.
- If `handle` is `NULL`, creates a fresh one with empty cookie jars.
- If `csrf_token` is `NULL` or `""`, fetches one via
  `get_pubpeer_csrf_token`. If still missing, returns `0L`.
- Otherwise sends:
  ```
  GET https://pubpeer.com/api/search/?q=<URL-encoded DOI>&token=<csrf>
  Accept: application/json
  X-Requested-With: XMLHttpRequest
  ```
  parses the JSON with `jsonlite::fromJSON`, and feeds the
  `publications` element into `extract_pubpeer_comment_count`.
- Any error inside the `tryCatch` returns `0L`.

The deliberate "default to zero" behavior is a design choice: PubPeer
problems are **non-fatal**. The forest plot can still be drawn; PubPeer-based
highlighting and exclusion just become no-ops for that row.

### 6.4 `fetch_pubpeer_comments_for_dataset(dat, session)`

- Adds `pubpeer_comments = 0L` to every row.
- Computes `has_doi` mask; returns early if no DOIs.
- Creates **one shared curl handle** and **one shared CSRF token** for the
  whole pass — much faster than re-handshaking per row.
- If the CSRF token can't be obtained at all and a Shiny session is
  available, surfaces a `shiny::showNotification("Could not connect to
  PubPeer.", type = "warning")` and returns the dataset with all-zero
  counts.
- Iterates `which(has_doi)` and calls `get_pubpeer_comment_count` per row,
  again with `withProgress` if running inside Shiny.

---

## 7. Analysis pipeline — `R/analysis.R`

This file orchestrates the enrichment + filtering + modeling steps.

### 7.1 `prepare_analysis_dataset(dat, session)`

```r
normalized <- normalize_study_data(dat)
check <- validate_study_data(normalized)
if (!isTRUE(check$valid)) stop(check$message)

normalized$study_id <- make.unique(normalized$study_id, sep = "_")
enriched <- fetch_crossref_status_for_dataset(normalized, session = session)
fetch_pubpeer_comments_for_dataset(enriched, session = session)
```

This is the canonical handoff between **editable user input** and the
**analysis dataset** referenced everywhere else. It:

1. Normalizes (column names, dtypes, drops empty rows).
2. Validates and `stop()`s with a user-facing message; the Shiny server
   catches this `stop()` and presents it as an error notification.
3. Calls `make.unique(study_id, sep = "_")`, so two studies named
   "Smith 2020" become "Smith 2020" and "Smith 2020_1". This guarantees
   stable `slab` labels for `metafor::rma()` and unambiguous selection in
   the checkbox group.
4. Runs **Crossref** enrichment, then **PubPeer** enrichment.
5. Returns the enriched data frame, ready for filtering and modeling.

### 7.2 `filter_studies(dat, selected_studies, timeline, remove_retract, remove_eoc, remove_pubpeer, pubpeer_threshold)`

Applied filters, in fixed order:

1. **Selection**: keep only rows whose `study_id` is in `selected_studies`.
   If `selected_studies` is `NULL` or zero-length, return a shape-preserving
   zero-row frame (`dat[0, , drop = FALSE]`) — the renderer will draw a
   "No studies selected" placeholder.
2. **Retraction**: `is.na(retract_date) | retract_date > timeline`. A study
   retracted *strictly after* the slider date stays in.
3. **EoC**: same logic against `eoc_date`.
4. **PubPeer**: `pubpeer_comments < threshold` removes flagged rows. The
   threshold defaults to `1L` if `NULL`.

Critical invariant: the **same `timeline` value** is used both for filtering
and for highlighting (see §8), so the user sees a consistent "what was
known by date X" view.

### 7.3 `fit_meta_model(dat)`

```r
metafor::rma(yi = yi, vi = vi, data = dat, slab = study_id)
```

Returns `NULL` for empty input so the renderer/summary can degrade
gracefully. With the default `metafor::rma()` arguments the model is a
random-effects meta-analysis using the REML estimator.

### 7.4 `summarize_meta_model(res)`

Produces the small two-column display table:

```
Pooled Estimate    %.3f
I^2 (Heterogeneity) %.1f%%
P-value             %.3f
```

A `NULL` model becomes `data.frame(Message = "No studies selected")`.

### 7.5 `timeline_range(data)`

Computes the slider `min`/`max`:

- Concatenates `retract_date` and `eoc_date` and drops `NA`.
- If any dates exist:
  - `max_date` = newest event.
  - `min_date` = oldest event minus one calendar month. The padding uses
    `seq.Date(min_date, by = "-1 month", length.out = 2)[2]` so the user
    can drag the slider into a "before any events" region for visual
    comparison.
- If no status dates exist, falls back to `[Sys.Date() - 365, Sys.Date()]`
  to give a sensible empty-state range.

---

## 8. Forest plot rendering — `R/plot_forest.R`

This file renders a `metafor::forest()` plot but with custom row colors,
custom label colors, and an optional reference polygon.

### 8.1 Helpers

- **`forest_row_colors(dat, timeline, highlight_retract, highlight_eoc)`**
  - Default `"black"` per row.
  - `highlight_eoc = TRUE` → rows with `eoc_date <= timeline` become
    `"#FFA500"` (orange).
  - `highlight_retract = TRUE` → rows with `retract_date <= timeline`
    become `"#FF0000"` (red). Retraction is applied **after** EoC, so a
    study with both gets the "more severe" red.
- **`forest_label_colors(dat, highlight_pubpeer, pubpeer_threshold)`**
  - Default `"black"`.
  - `highlight_pubpeer = TRUE` and `pubpeer_comments >= threshold` →
    label becomes `"#3CB371"` (medium sea green).
- **`blank_study_slab(study_ids)`** — returns a vector of all-spaces
  strings sized to each `study_id` width. This is fed into `metafor::forest`
  as the `slab` to **suppress** its built-in label rendering, so we can
  draw labels ourselves with our chosen colors (next step).
- **`forest_plot_height(row_count)`** — returns `max(600, row_count * 40
  + 200)` pixels. Used by the PNG download path to keep tall plots
  readable.

### 8.2 `plot_forest_status(...)`

```r
plot_forest_status(dat, res_filtered, res_full, timeline,
                   highlight_retract = TRUE, highlight_eoc = TRUE,
                   highlight_pubpeer = TRUE, pubpeer_threshold = 1L,
                   show_original_model = TRUE)
```

Step by step:

1. **Empty-state guard**: if `dat` has no rows, draw a blank plot with
   "No studies selected" text and return invisibly.
2. **Null model guard**: if `res_filtered` is `NULL`, return invisibly.
3. Compute `row_cols` and `label_cols` from the helpers above.
4. Call `metafor::forest(res_filtered, …)` with:
   - `colout = row_cols` to color the per-study rows.
   - `slab = blank_study_slab(dat$study_id)` to suppress built-in labels.
   - `addfit = FALSE` so we manually add the polygon afterwards.
   - `ylim = c(-3, row_count + 3)` to leave space for two stacked summary
     polygons at the bottom (rows `0` and `-1`).
5. Switch to `par(xpd = NA)` so subsequent `text(...)` calls can draw
   slightly outside the plotting region. Then loop over rows in display
   order (`y_pos = row_count + 1 - r`) and draw each `study_id` at
   `usr[1]` with `pos = 4` (right of x), using `label_cols[r]` as the
   color.
6. Add the **filtered** polygon at row `0` with label
   `"Current Model (Filtered)"`.
7. If `show_original_model = TRUE` and `res_full` is non-NULL, add the
   **full** polygon at row `-1` in gray, dotted, labeled
   `"Original Model (All Studies)"`. The server only sets
   `show_original_model` when at least one exclusion checkbox is on, so
   the comparison polygon only appears when the filtered set actually
   differs from the full set.

---

## 9. Shiny UI — `R/app_ui.R`

`app_ui()` returns a `fluidPage`. The layout has three regions wrapped in
custom CSS classes:

1. **Header (`.focus-header`)** — title + subtitle + "Analysis Workspace"
   chip.
2. **Import stage (`.import-stage`)** — file input, "Import from CSV"
   button, the editable `DT::DTOutput("import_table")`, and a row of
   action buttons:
   - `add_row`
   - `remove_row`
   - `enter_analysis` (the only one that triggers the enrichment pipeline).
3. **Analysis stage** wrapped in `conditionalPanel(condition =
   "output.analysis_ready", …)` — the entire control rail and forest plot
   only appear once enrichment has succeeded. The condition is driven by
   the `output$analysis_ready` reactive in the server, which is forced to
   evaluate even when hidden (see §10.6).

Inside the analysis stage:

- **`.control-rail`** (left, sticky) is split into rail sections:
  - **Studies**: `uiOutput("study_selector")` — server renders a checkbox
    group from `analysis_data()$study_id`.
  - **Highlight**: three `checkboxInput`s — `highlight_retract`,
    `highlight_eoc`, `highlight_pubpeer`. Default `TRUE`.
  - **Exclude Rules**: three `checkboxInput`s — `remove_retract`,
    `remove_eoc`, `remove_pubpeer`. Default `FALSE`.
  - **PubPeer**: `numericInput("pubpeer_threshold", value = 1, min = 1,
    step = 1)`.
  - **Timeline**: `uiOutput("timeline_ui")` — server renders a
    `sliderInput("timeline", …)` whose range comes from `timeline_range()`.
- **`.analysis-stage`** (right) contains:
  - `uiOutput("crossref_warning")` — yellow warning banner for
    failed-DOI rows.
  - **Summary strip**: `tableOutput("stats_summary")` and a static color
    legend with an extra dynamic legend entry for "DOI Lookup Failed"
    when there are any failures.
  - **Plot wrap**: `downloadButton("download_plot")` plus
    `plotOutput("forest_plot", height = "690px")`.

The CSS block at the top defines a small design system (CSS custom
properties for ink/accent/danger colors, gradient backgrounds, sticky
sidebar, responsive breakpoints below 1060 px).

---

## 10. Shiny server — `R/app_server.R`

`app_server(initial_data = NULL)` returns a `function(input, output,
session)` (Shiny's standard server signature).

### 10.1 Reactive state

```r
editable_data <- reactiveVal(empty_study_template())  # rows the user can edit
analysis_data <- reactiveVal(NULL)                    # rows after enrichment
analysis_ready <- reactiveVal(FALSE)                  # gate for the analysis UI
```

If `initial_data` was supplied, it is passed through `normalize_study_data`
inside another `tryCatch`. A normalization failure simply leaves
`editable_data` at its template default.

### 10.2 The editable table

```r
output$import_table <- DT::renderDT({
    DT::datatable(
        editable_data()[, required_study_columns(), drop = FALSE],
        rownames = FALSE, editable = TRUE,
        options = list(pageLength = 10, lengthChange = FALSE)
    )
})
```

`editable = TRUE` makes every cell user-editable. Edits are captured by
DT's built-in `_cell_edit` event:

```r
observeEvent(input$import_table_cell_edit, {
    info <- input$import_table_cell_edit
    dat <- editable_data()
    row <- info$row
    col <- info$col + 1            # DT is 0-based; R is 1-based
    value <- info$value
    col_name <- names(dat)[col]

    if (col_name %in% c("yi", "vi")) {
        dat[row, col] <- suppressWarnings(as.numeric(value))
    } else {
        dat[row, col] <- as.character(value)
    }
    editable_data(dat)
    analysis_ready(FALSE)          # invalidate analysis until re-run
})
```

Note the `+ 1` adjustment for DT's zero-based column index. Editing a cell
also flips `analysis_ready(FALSE)`, hiding the analysis stage until the
user clicks **Enter Analysis** again.

### 10.3 CSV import

```r
observeEvent(input$import_csv, {
    req(input$csv_file)
    imported <- tryCatch(import_study_csv(input$csv_file$datapath),
                         error = function(e) e)
    if (inherits(imported, "error")) {
        showNotification(imported$message, type = "error"); return()
    }
    editable_data(imported[, required_study_columns(), drop = FALSE])
    analysis_ready(FALSE)
    showNotification("CSV imported. You can edit values in the table before analysis.",
                     type = "message")
})
```

Catches all import errors (missing required columns, unreadable file) and
shows them as Shiny notifications instead of crashing the session.

### 10.4 Add / remove row

```r
observeEvent(input$add_row, {
    dat <- editable_data()
    dat[nrow(dat) + 1, ] <- list("", NA_real_, NA_real_, "")
    editable_data(dat); analysis_ready(FALSE)
})

observeEvent(input$remove_row, {
    dat <- editable_data()
    if (nrow(dat) < 1) return()
    dat <- dat[-nrow(dat), , drop = FALSE]
    if (nrow(dat) < 1) dat <- empty_study_template()
    editable_data(dat); analysis_ready(FALSE)
})
```

Removing the last row falls back to the empty template, keeping the
DataTable visible.

### 10.5 Enter Analysis (the enrichment trigger)

```r
observeEvent(input$enter_analysis, {
    enriched <- tryCatch(
        prepare_analysis_dataset(editable_data(), session = session),
        error = function(e) e
    )
    if (inherits(enriched, "error")) {
        showNotification(enriched$message, type = "error"); return()
    }
    analysis_data(enriched)
    analysis_ready(TRUE)
    updateCheckboxGroupInput(session, "selected_studies",
                             choices = enriched$study_id,
                             selected = enriched$study_id)
})
```

This is the only place `prepare_analysis_dataset` is called. By passing
`session = session`, the Crossref/PubPeer enrichers display in-app
progress bars. After enrichment, the checkbox group is pre-populated with
*all* enriched study IDs (initially all selected), so the user starts
with the full set and removes from there.

### 10.6 Exposing `analysis_ready` to the UI

```r
output$analysis_ready <- reactive({ analysis_ready() })
outputOptions(output, "analysis_ready", suspendWhenHidden = FALSE)
```

The `conditionalPanel` in the UI references `output.analysis_ready`. By
default Shiny suspends outputs that are not currently visible — but a
hidden conditionalPanel will *never* see the value flip to TRUE, so the
panel would never reveal itself. `suspendWhenHidden = FALSE` keeps the
output alive so the panel can react when readiness flips.

### 10.7 Dynamic UI outputs

```r
output$study_selector <- renderUI({
    req(analysis_ready())
    dat <- analysis_data()
    checkboxGroupInput("selected_studies", "Include Studies manually:",
                       choices = dat$study_id, selected = dat$study_id)
})

output$timeline_ui <- renderUI({
    req(analysis_ready())
    dates <- timeline_range(analysis_data())
    sliderInput("timeline", "Timeline (Current Date):",
                min = dates$min, max = dates$max, value = dates$max,
                timeFormat = "%Y-%m-%d")
})
```

Both are guarded by `req(analysis_ready())` so they only render after the
first successful Enter Analysis. The slider is initialized at
`dates$max` (the most recent known event), so the default view shows
"all known retractions / EoCs are active".

### 10.8 Crossref warning banner + dynamic legend

```r
crossref_failed_rows <- function(dat) {
    if (is.null(dat) || !"crossref_lookup_status" %in% names(dat)) return(NULL)
    is_failed <- !is.na(dat$crossref_lookup_status) & dat$crossref_lookup_status == "failed"
    failed <- dat[is_failed, , drop = FALSE]
    if (nrow(failed) < 1) return(NULL)
    failed
}

render_crossref_warning <- function(dat) { ... # renders the yellow banner }
```

`render_crossref_warning` builds a Shiny `div` with:
- An `exclamation-triangle` icon and a heading like
  `"3 Crossref DOI lookups failed"` (singular/plural handled).
- A short explanation that those studies are still in the analysis but
  status is unknown.
- A small `<table class="doi-warning-table">` listing each failing study
  and DOI — built with `lapply(seq_len(nrow(failed)), ...)`.

In the server:

```r
output$crossref_warning <- renderUI({ req(analysis_ready()); render_crossref_warning(analysis_data()) })
output$crossref_lookup_legend <- renderUI({
    req(analysis_ready())
    if (is.null(crossref_failed_rows(analysis_data()))) return(NULL)
    div(class = "legend-item", span(class = "dot lookup-failed"), "DOI Lookup Failed")
})
```

The dynamic legend item only appears when there is at least one failed
lookup, keeping the legend honest.

### 10.9 The reactive analysis chain

```r
filtered_data <- reactive({
    req(analysis_ready(), input$timeline)
    filter_studies(
        dat = analysis_data(),
        selected_studies = input$selected_studies,
        timeline = input$timeline,
        remove_retract = isTRUE(input$remove_retract),
        remove_eoc = isTRUE(input$remove_eoc),
        remove_pubpeer = isTRUE(input$remove_pubpeer),
        pubpeer_threshold = input$pubpeer_threshold
    )
})

meta_model      <- reactive({ fit_meta_model(filtered_data()) })
meta_model_full <- reactive({ req(analysis_ready()); fit_meta_model(analysis_data()) })
```

- `filtered_data()` recomputes whenever any control changes (selection,
  timeline, exclude flags, threshold).
- `meta_model()` is the model for the current view.
- `meta_model_full()` is the reference model for the full set (used as the
  dotted polygon overlay).

### 10.10 Plot output and download

```r
output$forest_plot <- renderPlot({
    req(analysis_ready(), input$timeline)
    plot_forest_status(
        dat = filtered_data(),
        res_filtered = meta_model(),
        res_full = meta_model_full(),
        timeline = input$timeline,
        highlight_retract = isTRUE(input$highlight_retract),
        highlight_eoc = isTRUE(input$highlight_eoc),
        highlight_pubpeer = isTRUE(input$highlight_pubpeer),
        pubpeer_threshold = input$pubpeer_threshold,
        show_original_model = isTRUE(input$remove_retract) ||
                              isTRUE(input$remove_eoc) ||
                              isTRUE(input$remove_pubpeer)
    )
})

output$download_plot <- downloadHandler(
    filename = function() paste0("forest_plot_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png"),
    content = function(file) {
        dat <- filtered_data()
        png(file, width = 1200, height = forest_plot_height(nrow(dat)), res = 96)
        on.exit(dev.off(), add = TRUE)
        plot_forest_status(... # same args as above)
    }
)
```

- **Show original model only when filters are active**: the
  `show_original_model` argument is `TRUE` only when at least one of the
  three exclusion checkboxes is on. Without exclusions, the filtered and
  full models are identical, so an overlay would be redundant.
- **Download**: timestamped PNG at 1200 px wide, with height scaled by
  `forest_plot_height()` (max(600, n*40 + 200)) so very large datasets
  remain legible. `on.exit(dev.off(), add = TRUE)` ensures the PNG device
  is always closed.

### 10.11 Stats summary

```r
output$stats_summary <- renderTable({
    req(analysis_ready())
    summarize_meta_model(meta_model())
})
```

Renders the two-column "Metric / Value" table from §7.4 in the upper
strip card.

---

## 11. End-to-end runtime walkthrough

A user session typically proceeds as follows:

1. **Launch.** `run_retractor_app(data)` is called either interactively or
   from `Rscript run_app.R`. It normalizes any seed data and constructs
   `shinyApp(ui = app_ui(), server = app_server(initial_data))`.
2. **Initial render.** Shiny renders the UI. `app_ui()` paints the import
   stage; the analysis stage stays hidden because
   `output$analysis_ready` is `FALSE`.
3. **Edit / import rows.** The user either:
   - Uploads a CSV → `import_csv` event runs `import_study_csv` → updates
     `editable_data`.
   - Edits cells → `import_table_cell_edit` event mutates the cell with
     proper coercion.
   - Adds / removes rows via the corresponding buttons.
   Any of these flips `analysis_ready` back to `FALSE`, ensuring the user
   re-runs enrichment after edits.
4. **Click "Enter Analysis".** The server calls
   `prepare_analysis_dataset(editable_data(), session)`, which runs:
   `normalize → validate → make.unique → fetch_crossref_status_for_dataset
   → fetch_pubpeer_comments_for_dataset`. Progress bars appear. On
   success, `analysis_data` is updated and `analysis_ready(TRUE)` reveals
   the analysis stage. The `selected_studies` checkbox group is
   pre-populated with all enriched study IDs.
5. **Reactive recomputation.** Any subsequent change to the controls
   (selection, timeline slider, highlight/remove checkboxes, PubPeer
   threshold) triggers `filtered_data()` → `meta_model()` →
   `output$forest_plot` and `output$stats_summary`.
6. **Warning banner.** If `crossref_failed_rows(analysis_data())` is
   non-NULL, a yellow warning panel appears above the summary strip and
   the legend gains a "DOI Lookup Failed" item.
7. **Download.** Clicking "Download Plot" runs the same
   `plot_forest_status(...)` call against a PNG device sized via
   `forest_plot_height()`.

### Function call graph

```
run_retractor_app
  ├── normalize_study_data
  ├── required_study_columns
  ├── app_ui
  └── app_server
        ├── empty_study_template
        ├── normalize_study_data
        ├── required_study_columns
        ├── import_study_csv ──► detect_csv_separator + normalize_study_data
        ├── prepare_analysis_dataset
        │     ├── normalize_study_data
        │     ├── validate_study_data
        │     ├── fetch_crossref_status_for_dataset
        │     │     └── get_status_dates
        │     │           └── extract_status_dates_from_updates
        │     └── fetch_pubpeer_comments_for_dataset
        │           ├── get_pubpeer_csrf_token
        │           └── get_pubpeer_comment_count
        │                 ├── get_pubpeer_csrf_token
        │                 └── extract_pubpeer_comment_count
        ├── timeline_range
        ├── render_crossref_warning ──► crossref_failed_rows
        ├── crossref_failed_rows
        ├── filter_studies
        ├── fit_meta_model
        ├── plot_forest_status
        │     ├── forest_row_colors
        │     ├── forest_label_colors
        │     └── blank_study_slab
        ├── forest_plot_height (download path)
        └── summarize_meta_model
```

---

## 12. Tests (`tests/testthat/`)

The test suite uses `testthat` edition 3 (configured in `DESCRIPTION:
Config/testthat/edition: 3`) and is launched via `tests/testthat.R`:

```r
library(testthat); library(RetractedStudies); test_check("RetractedStudies")
```

Per file:

- **`test-study-data.R`** —
  - `normalize_study_data` lowercases names, trims, parses dates, drops
    empty rows.
  - `validate_study_data` flags missing `study_id` and non-numeric `vi`.
  - `import_study_csv` handles both comma- and semicolon-delimited files.
- **`test-status-services.R`** —
  - `extract_status_dates_from_updates` correctly classifies retractions
    vs. expressions of concern.
  - `fetch_crossref_status_for_dataset` records `ok` / `failed` /
    `missing_doi` per row and propagates the error message; uses an
    injected `status_lookup` stub that throws for one DOI.
  - `get_status_dates("")` → `missing_doi`.
  - `extract_pubpeer_comment_count` handles `NULL`, empty list, and
    populated data frames.
- **`test-analysis.R`** —
  - `filter_studies` chains selection + retraction + EoC + PubPeer
    filtering correctly.
  - `fit_meta_model` returns an `rma.uni`; `summarize_meta_model` returns
    the expected three metrics.
  - `timeline_range` derives a sensible range when dates exist and falls
    back to `Sys.Date()` otherwise.
- **`test-plot-and-app.R`** —
  - `plot_forest_status` renders both populated and empty datasets
    (against a temporary PDF device).
  - `run_retractor_app` returns a `shiny.appobj`.
  - `render_crossref_warning` produces HTML mentioning the count, the
    failing study, and DOI; returns `NULL` when nothing failed.

Internal functions are reached as `RetractedStudies:::name` because they
are not exported.

---

## 13. Cross-cutting design choices

- **Single source of truth for the row contract.** All ingestion paths
  funnel through `normalize_study_data` so downstream code never needs
  defensive column checks.
- **Validation returns a result, doesn't throw.** This keeps the Shiny
  reactive graph alive — invalid input becomes a notification, not a
  crash.
- **Enrichment failures are non-fatal.** Crossref failure → row marked
  `failed`, listed in a warning panel. PubPeer failure → counts default
  to `0L` and a one-time warning notification is shown. The model still
  runs.
- **Same renderer for screen and download.** `plot_forest_status()` is
  called from both `output$forest_plot` and `output$download_plot`,
  guaranteeing visual parity.
- **Deterministic empty states.** Every consumer of the dataset has a
  documented "what happens when there are zero rows / NULL model"
  behavior, which keeps the UI usable even mid-edit.
- **Injectable lookup function.** `fetch_crossref_status_for_dataset`
  accepts a `status_lookup` argument so tests can drive it without
  hitting the network.
- **CSS-only visual layer.** The UI is a single CSS block in `app_ui.R`
  defining a small design-system; there is no JS bundle. The layout
  collapses to a single column below 1060 px.
- **`make.unique` on `study_id`.** Required because `metafor` uses
  `slab` for both the on-plot label and as a row identifier; duplicates
  would corrupt the rendering and the checkbox group selection logic.

---

## 14. Known rough edges

(Mirroring `docs/architecture.md`'s closing section.)

- `NAMESPACE` is minimal and not yet generated end-to-end via
  `roxygen2::roxygenize()`.
- All Crossref/PubPeer lookups run **synchronously** inside Shiny event
  handlers. There is no caching layer; each "Enter Analysis" click hits
  the network once per DOI.
- `run_app.R` still `source()`s the modules instead of relying purely on
  the package namespace, which keeps script-mode usage trivially
  reproducible but blurs the package boundary.
- `Data/data.R` documents a `sample_studies` dataset that is not
  actually shipped — only the roxygen stub exists.

---

## 15. Quick reference — module-to-responsibility map

| File | Responsibility |
|---|---|
| `run_app.R` | Module loader + script-mode launcher with seed data |
| `R/run_retractor_app.R` | `run_retractor_app(data)` public entry → `shinyApp(ui, server)` |
| `R/app_ui.R` | Full Shiny UI + design-system CSS |
| `R/app_server.R` | Reactive state, event handlers, dynamic UI, plot/download outputs |
| `R/study_data.R` | Schema (`required_study_columns`), `empty_study_template`, `normalize_study_data`, `validate_study_data`, `detect_csv_separator`, `import_study_csv` |
| `R/status_crossref.R` | `extract_status_dates_from_updates`, `get_status_dates`, `fetch_crossref_status_for_dataset` |
| `R/status_pubpeer.R` | `get_pubpeer_csrf_token`, `extract_pubpeer_comment_count`, `get_pubpeer_comment_count`, `fetch_pubpeer_comments_for_dataset` |
| `R/analysis.R` | `prepare_analysis_dataset`, `filter_studies`, `fit_meta_model`, `summarize_meta_model`, `timeline_range` |
| `R/plot_forest.R` | `forest_row_colors`, `forest_label_colors`, `blank_study_slab`, `forest_plot_height`, `plot_forest_status` |
| `Data/data.R` | roxygen docs only — no actual data shipped |
| `tests/testthat/*.R` | Unit tests for normalize/validate/import, status services, analysis, plot, and app construction |
| `scripts/generate_architecture_diagram.R` | Regenerates `docs/architecture.md`, `docs/data_flow.mmd`, `docs/function_call_graph.mmd` |
