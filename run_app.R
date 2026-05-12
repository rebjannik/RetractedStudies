source("R/study_data.R")
source("R/status_crossref.R")
source("R/crossref_references.R")
source("R/status_pubpeer.R")
source("R/analysis.R")
source("R/plot_forest.R")
source("R/app_ui.R")
source("R/app_server.R")
source("R/run_retractor_app.R")

# Run the app when this script is executed
if (!interactive()) {
    # Temporary example data used for testing
    # OBS! Vi borde behålla så många DOIs här som möjligt för att täcka så många fall som möjligt.
    # Också bra att skriva en kommentar som beskriver fallet, typ som vi redan har gjort.
    data <- data.frame(
        study_id = paste("Study", 1:6),
        yi = c(0.2, 0.5, -0.1, 0.3, 0.4, 0.1),
        vi = c(0.01, 0.02, 0.015, 0.01, 0.01, 0.03),
        doi = c(
            "10.1155/2022/3619308", # Retracted (updated-by)
            "10.1177/17588359231172420", # Retracted (update-to)
            "10.1016/j.jbi.2008.05.006", # Normal
            "10.1073/pnas.1602418113", # Isn't found on crossref as of 21/02/2026
            "10.1371/journal.pgen.1010706", # Only an expression of concern (EOC) as of 21/02/2026
            "10.2147/ott.s280912" # Both retracted and eoc
        )
    )
    run_retractor_app(data)
}
