forest_row_colors <- function(dat, timeline, highlight_retract, highlight_eoc) {
    row_cols <- rep("black", nrow(dat))

    if (isTRUE(highlight_eoc)) {
        is_eoc <- !is.na(dat$eoc_date) & dat$eoc_date <= timeline
        row_cols[is_eoc] <- "#FFA500"
    }

    if (isTRUE(highlight_retract)) {
        is_retracted <- !is.na(dat$retract_date) & dat$retract_date <= timeline
        row_cols[is_retracted] <- "#FF0000"
    }

    row_cols
}

forest_label_colors <- function(dat, highlight_pubpeer, pubpeer_threshold) {
    label_cols <- rep("black", nrow(dat))
    threshold <- if (is.null(pubpeer_threshold)) 1L else as.integer(pubpeer_threshold)

    if (isTRUE(highlight_pubpeer)) {
        is_pubpeer <- dat$pubpeer_comments >= threshold
        label_cols[is_pubpeer] <- "#3CB371"
    }

    label_cols
}

blank_study_slab <- function(study_ids) {
    slab_widths <- nchar(study_ids)
    sapply(slab_widths, function(n) paste(rep(" ", n), collapse = ""))
}

forest_plot_height <- function(row_count) {
    max(600, row_count * 40 + 200)
}

#' Draw the status-aware forest plot
#'
#' @param dat A filtered study data frame to display.
#' @param res_filtered A fitted model for the filtered dataset.
#' @param res_full A fitted model for the unfiltered dataset, used when the
#'   original model should be overlaid.
#' @param timeline A date used to determine active retraction and expression of
#'   concern status.
#' @param highlight_retract Logical; if `TRUE`, color rows retracted on or
#'   before `timeline`.
#' @param highlight_eoc Logical; if `TRUE`, color rows with an expression of
#'   concern on or before `timeline`.
#' @param highlight_pubpeer Logical; if `TRUE`, color labels for studies whose
#'   PubPeer counts meet the threshold.
#' @param pubpeer_threshold Integer comment threshold used for PubPeer
#'   highlighting.
#' @param show_original_model Logical; if `TRUE`, overlay the full model as a
#'   dotted reference polygon.
#'
#' @details
#' This shared renderer is used for both the on-screen Shiny plot and the
#' downloadable image. When `dat` has no rows, it draws a "No studies selected"
#' placeholder instead of failing. Highlight colors are derived from enriched
#' status columns such as `retract_date`, `eoc_date`, and `pubpeer_comments`.
#'
#' @return Invisible `NULL`, called for its plotting side effects.
#' @keywords internal
plot_forest_status <- function(dat,
                               res_filtered,
                               res_full,
                               timeline,
                               highlight_retract = TRUE,
                               highlight_eoc = TRUE,
                               highlight_pubpeer = TRUE,
                               pubpeer_threshold = 1L,
                               show_original_model = TRUE,
                               ratio_scale = FALSE) {
    atransf <- if (isTRUE(ratio_scale)) exp else FALSE
    xlab <- if (isTRUE(ratio_scale)) "Effect Size (ratio scale)" else "Effect Size"
    refline <- if (isTRUE(ratio_scale)) 0 else 0
    if (is.null(dat) || nrow(dat) < 1) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "No studies selected")
        return(invisible(NULL))
    }

    if (is.null(res_filtered)) {
        return(invisible(NULL))
    }

    row_count <- nrow(dat)
    row_cols <- forest_row_colors(dat, timeline, highlight_retract, highlight_eoc)
    label_cols <- forest_label_colors(dat, highlight_pubpeer, pubpeer_threshold)

    metafor::forest(
        res_filtered,
        header = TRUE,
        xlab = xlab,
        main = "Meta-Analysis Status Monitor",
        colout = row_cols,
        ylim = c(-3, row_count + 3),
        addfit = FALSE,
        slab = blank_study_slab(dat$study_id),
        atransf = atransf
    )

    graphics::par(xpd = NA)
    usr <- graphics::par("usr")

    for (r in seq_len(row_count)) {
        y_pos <- row_count + 1 - r
        graphics::text(usr[1], y_pos, dat$study_id[r], pos = 4, col = label_cols[r])
    }

    metafor::addpoly(
        res_filtered,
        row = 0,
        mlab = "Current Model (Filtered)",
        col = "black",
        border = "black",
        atransf = atransf
    )

    if (isTRUE(show_original_model) && !is.null(res_full)) {
        metafor::addpoly(
            res_full,
            row = -1,
            mlab = "Original Model (All Studies)",
            col = "gray",
            border = "gray",
            lty = "dotted",
            atransf = atransf
        )
    }

    invisible(NULL)
}
