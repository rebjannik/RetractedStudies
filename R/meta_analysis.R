fit_meta_model <- function(dat) {
    if (is.null(dat) || nrow(dat) < 1) {
        return(NULL)
    }

    metafor::rma(
        yi = yi,
        vi = vi,
        data = dat,
        slab = study_id
    )
}
