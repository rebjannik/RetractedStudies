# RedactedStudies

An R Shiny package for notifying if a study in the forest plot has been redacted.

## Installation Guide

**Prerequisites**

- R (>= 4.0) installed. On Debian/Ubuntu install with:

```bash
sudo apt update
sudo apt install r-base build-essential libcurl4-openssl-dev libxml2-dev libfontconfig1-dev libfreetype6-dev
```

- A working C/C++ toolchain (for some R package installations).

**Install R packages**

Open R and run:

```r
install.packages(c('shiny','metafor','dplyr', 'httr2'), repos = 'https://cloud.r-project.org/')
```

Optionally, for package development utilities:

```r
install.packages(c('devtools','usethis'), repos = 'https://cloud.r-project.org/')
```

**Run the app**

From the project directory you can run the app with Rscript (starts the Shiny app locally):

```bash
Rscript run_app.R
```

Or from an interactive R session:

```r
source('run_app.R')
run_redactor_app()
```
**note**
Not tested yet - only on bash

When started the app will print a local URL such as `http://127.0.0.1:6170` — open that in your browser.

## Usage guide

- Open the app in a browser, then uncheck studies in the sidebar to redact them from the meta-analysis. The forest plot and summary statistics update automatically.

Files of interest:

- [run_app.R](run_app.R) — app launcher and Shiny app source.
- [Data/data.R](Data/data.R) — example dataset included with documentation.

