#!/usr/bin/env Rscript

find_repo_root <- function() {
    args <- commandArgs(trailingOnly = FALSE)
    file_arg <- grep("^--file=", args, value = TRUE)

    if (length(file_arg) == 0) {
        return(normalizePath(getwd(), mustWork = TRUE))
    }

    script_path <- sub("^--file=", "", file_arg[[1]])
    normalizePath(file.path(dirname(script_path), ".."), mustWork = TRUE)
}

repo_root <- find_repo_root()
docs_dir <- file.path(repo_root, "docs")
dir.create(docs_dir, showWarnings = FALSE, recursive = TRUE)

relative_path <- function(path) {
    sub(
        paste0("^", gsub("([\\^$.|?*+(){}\\[\\]\\\\])", "\\\\\\1", repo_root), "/?"),
        "",
        normalizePath(path, mustWork = FALSE)
    )
}

runtime_files <- c(
    file.path(repo_root, "run_app.R"),
    sort(list.files(file.path(repo_root, "R"), pattern = "\\.R$", full.names = TRUE))
)
runtime_files <- runtime_files[file.exists(runtime_files)]

is_function_assignment <- function(expr) {
    is.call(expr) &&
        as.character(expr[[1]]) %in% c("<-", "=") &&
        is.symbol(expr[[2]]) &&
        is.call(expr[[3]]) &&
        identical(as.character(expr[[3]][[1]]), "function")
}

extract_top_level_functions <- function(path) {
    expressions <- parse(path)
    out <- list()

    for (expr in expressions) {
        if (!is_function_assignment(expr)) {
            next
        }

        rhs <- expr[[3]]
        out[[length(out) + 1]] <- data.frame(
            name = as.character(expr[[2]]),
            file = relative_path(path),
            stringsAsFactors = FALSE
        )
        out[[length(out)]]$body <- I(list(rhs[[3]]))
    }

    out
}

call_name <- function(expr) {
    head <- expr[[1]]

    if (is.symbol(head)) {
        return(as.character(head))
    }

    if (is.call(head) && as.character(head[[1]]) %in% c("::", ":::")) {
        return(as.character(head[[3]]))
    }

    NA_character_
}

walk_calls <- function(expr) {
    calls <- character()

    if (is.call(expr)) {
        name <- call_name(expr)
        calls <- c(calls, name)

        if (identical(name, "function")) {
            return(c(calls, walk_calls(expr[[3]])))
        }

        if (length(expr) > 1) {
            for (i in 2:length(expr)) {
                calls <- c(calls, walk_calls(expr[[i]]))
            }
        }
    } else if (is.expression(expr)) {
        for (part in as.list(expr)) {
            calls <- c(calls, walk_calls(part))
        }
    }

    calls[!is.na(calls)]
}

function_rows <- do.call(
    rbind,
    unlist(lapply(runtime_files, extract_top_level_functions), recursive = FALSE)
)

function_rows$id <- paste0("fn_", seq_len(nrow(function_rows)))
local_function_names <- unique(function_rows$name)
function_id_by_name <- setNames(function_rows$id, function_rows$name)

edge_rows <- list()
for (i in seq_len(nrow(function_rows))) {
    calls <- unique(walk_calls(function_rows$body[[i]]))
    calls <- intersect(calls, local_function_names)
    calls <- setdiff(calls, function_rows$name[[i]])

    if (length(calls) == 0) {
        next
    }

    for (called in calls) {
        edge_rows[[length(edge_rows) + 1]] <- data.frame(
            from = function_rows$id[[i]],
            to = function_id_by_name[[called]],
            stringsAsFactors = FALSE
        )
    }
}

edges <- if (length(edge_rows) == 0) {
    data.frame(from = character(), to = character(), stringsAsFactors = FALSE)
} else {
    unique(do.call(rbind, edge_rows))
}

quote_label <- function(x) {
    gsub('"', "'", x, fixed = TRUE)
}

build_call_graph <- function() {
    lines <- c("flowchart TD")

    for (file_name in unique(function_rows$file)) {
        lines <- c(lines, sprintf('  subgraph "%s"', quote_label(file_name)))
        rows <- function_rows[function_rows$file == file_name, , drop = FALSE]

        for (i in seq_len(nrow(rows))) {
            lines <- c(lines, sprintf('    %s["%s"]', rows$id[[i]], quote_label(rows$name[[i]])))
        }

        lines <- c(lines, "  end")
    }

    if (nrow(edges) > 0) {
        lines <- c(lines, "")
        for (i in seq_len(nrow(edges))) {
            lines <- c(lines, sprintf("  %s --> %s", edges$from[[i]], edges$to[[i]]))
        }
    }

    lines
}

data_flow <- c(
    "flowchart TD",
    '  csv["CSV upload"] --> import_csv["import_study_csv(path)"]',
    '  initial["Optional initial data.frame"] --> run["run_retractor_app(data)"]',
    '  run --> normalize_initial["normalize_study_data(data)"]',
    '  normalize_initial --> server_seed["app_server(initial_data)"]',
    '  import_csv --> normalize_csv["normalize_study_data(dat)"]',
    '  normalize_csv --> editable["editable_data reactiveVal<br/>study_id, yi, vi, doi"]',
    '  server_seed --> editable',
    '  manual["Table edits / add row / remove row"] --> editable',
    '  editable --> enter["Enter Analysis event"]',
    '  enter --> prepare["prepare_analysis_dataset(dat)"]',
    '  prepare --> normalize_final["normalize_study_data(dat)"]',
    '  normalize_final --> validate["validate_study_data(dat)"]',
    '  validate --> unique_ids["make.unique(study_id)"]',
    '  unique_ids --> crossref_dataset["fetch_crossref_status_for_dataset(dat)"]',
    '  crossref_dataset --> crossref_one["get_status_dates(doi)"]',
    '  crossref_one --> crossref_api["Crossref works API"]',
    '  crossref_api --> parse_updates["extract_status_dates_from_updates(...)"]',
    '  parse_updates --> status_dates["adds retract_date, eoc_date,<br/>crossref_lookup_status, crossref_lookup_error"]',
    '  crossref_one --> crossref_failed["failed DOI lookup<br/>records unknown status"]',
    '  crossref_failed --> status_dates',
    '  status_dates --> pubpeer["fetch_pubpeer_comments_for_dataset(dat)"]',
    '  pubpeer --> pubpeer_one["get_pubpeer_comment_count(doi)"]',
    '  pubpeer --> pubpeer_api["PubPeer search API"]',
    '  pubpeer_api --> pubpeer_parse["extract_pubpeer_comment_count(...)"]',
    '  pubpeer_parse --> comments["adds pubpeer_comments"]',
    '  comments --> analysis["analysis_data reactiveVal"]',
    '  analysis --> lookup_warning["render_crossref_warning(analysis_data())"]',
    '  lookup_warning --> warning_panel["warning panel<br/>affected study + DOI rows"]',
    '  analysis --> lookup_legend["crossref_lookup_legend"]',
    '  lookup_legend --> warning_legend["DOI Lookup Failed legend item"]',
    '  analysis --> timeline["timeline_range(analysis_data())"]',
    '  timeline --> slider["timeline slider"]',
    '  analysis --> filtered["filtered_data reactive<br/>filter_studies(...)"]',
    '  slider --> filtered',
    '  controls["Study selector, highlight flags, exclusion flags, PubPeer threshold"] --> filtered',
    '  filtered --> model_filtered["fit_meta_model(filtered_data())"]',
    '  analysis --> model_full["fit_meta_model(analysis_data())"]',
    '  model_filtered --> forest["plot_forest_status(...)"]',
    '  model_full --> forest',
    '  filtered --> forest',
    '  model_filtered --> stats["summarize_meta_model(...)"]',
    '  model_filtered --> download["download_plot handler<br/>uses plot_forest_status(...)"]',
    '  model_full --> download',
    '  filtered --> download'
)

call_graph <- build_call_graph()

writeLines(call_graph, file.path(docs_dir, "function_call_graph.mmd"))
writeLines(data_flow, file.path(docs_dir, "data_flow.mmd"))

architecture_doc <- c(
    "# RetractedStudies architecture map",
    "",
    "_Generated by `Rscript scripts/generate_architecture_diagram.R`._",
    "",
    "This is an additive understanding aid for the current Shiny app/package-shaped repo. It intentionally documents the current state without changing runtime behavior.",
    "",
    "## Big picture",
    "",
    "The app lets a user provide meta-analysis rows, enriches those rows with publication-status signals, and then recomputes a `metafor` model as the user filters or highlights studies.",
    "",
    "The core row shape is:",
    "",
    "| Column | Meaning | Where it comes from |",
    "| --- | --- | --- |",
    "| `study_id` | Human-readable study label. Made unique before analysis. | CSV/manual input/initial data |",
    "| `yi` | Observed effect size for `metafor::rma()`. | CSV/manual input/initial data |",
    "| `vi` | Sampling variance for `metafor::rma()`. | CSV/manual input/initial data |",
    "| `doi` | DOI used for enrichment. | CSV/manual input/initial data |",
    "| `retract_date` | Retraction-like update date. | Crossref `update-to` / `updated-by` metadata |",
    "| `eoc_date` | Expression-of-concern update date. | Crossref `update-to` / `updated-by` metadata |",
    "| `crossref_lookup_status` | Crossref lookup result: `ok`, `failed`, or `missing_doi`. | Crossref enrichment |",
    "| `crossref_lookup_error` | Error text for failed Crossref lookups. | Crossref enrichment |",
    "| `pubpeer_comments` | Total PubPeer comments found for the DOI. | PubPeer search API |",
    "",
    "## Runtime data flow",
    "",
    "```mermaid",
    data_flow,
    "```",
    "",
    "## Function call graph",
    "",
    "This graph is generated from top-level functions in `run_app.R` and `R/*.R`. It only shows calls between functions defined in this repo, so external calls such as `shiny::withProgress()` and `metafor::rma()` are intentionally omitted.",
    "",
    "```mermaid",
    call_graph,
    "```",
    "",
    "## Module responsibilities",
    "",
    "- `run_app.R`: sources the runtime modules, defines `run_retractor_app()`, loads runtime packages, normalizes optional initial data, and launches `shinyApp(ui = app_ui(), server = app_server(initial_data))`. When run non-interactively with `Rscript run_app.R`, it seeds a small DOI test dataset.",
    "- `R/app_ui.R`: builds the Shiny layout, upload/edit controls, analysis controls, Crossref lookup warning slot, forest plot output, download button, and summary table placeholder.",
    "- `R/app_server.R`: owns reactive state and orchestration. It keeps raw/editable rows in `editable_data`, enriched analysis rows in `analysis_data`, reveals the analysis UI, and renders Crossref lookup warnings when DOI status is unknown.",
    "- `R/study_data.R`: owns the study-row contract: required columns, empty template, normalization, validation, and CSV import.",
    "- `R/status_crossref.R`: fetches DOI metadata from Crossref, extracts retraction/expression-of-concern dates, and records per-row Crossref lookup status/error metadata.",
    "- `R/status_pubpeer.R`: owns PubPeer lookup for individual DOIs and dataset-wide PubPeer enrichment.",
    "- `R/analysis.R`: prepares an enriched analysis dataset, filters studies, fits the `metafor` model, formats summary stats, and calculates the timeline range.",
    "- `R/plot_forest.R`: owns shared forest plot rendering for both on-screen and downloaded output.",
    "- `Data/data.R`: documents a sample dataset object, but it does not currently create the data object itself.",
    "- `code.R`: appears to be scratch/package-setup code rather than part of the app runtime.",
    "",
    "## Current rough edges for CRAN/package work",
    "",
    "- `NAMESPACE` is not generated package metadata yet; it currently contains a plain-language note.",
    "- Crossref and PubPeer calls happen synchronously inside Shiny events. That is fine for understanding, but may need tests, caching, or injectable API clients before CRAN-quality packaging.",
    "- `run_app.R` still sources the runtime modules directly for script-style local usage. That is fine for development, but a future package-focused pass may prefer package loading only.",
    "- Package documentation is started with roxygen comments, but export/import documentation is not yet wired through a generated `NAMESPACE`.",
    "",
    "## Regenerate",
    "",
    "Run:",
    "",
    "```sh",
    "Rscript scripts/generate_architecture_diagram.R",
    "```",
    "",
    "That rewrites `docs/architecture.md`, `docs/data_flow.mmd`, and `docs/function_call_graph.mmd`."
)

writeLines(architecture_doc, file.path(docs_dir, "architecture.md"))

message("Wrote docs/architecture.md")
message("Wrote docs/data_flow.mmd")
message("Wrote docs/function_call_graph.mmd")
