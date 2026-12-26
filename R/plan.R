# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Plan the igvShiny calls a validated action list would produce
#'
#' Pure function used by .applyActions and by the evaluation: zoom and pan
#' are resolved to the showGenomicRegion call R computes, against the
#' current locus, threading the locus through compound requests. No Shiny
#' session is touched.
#'
#' @param actions List of validated action lists.
#' @param state Browser state list (locus is the starting window).
#' @return List of planned calls: showGenomicRegion (with region), loadTrack,
#'   removeTracksByName (with character trackNames), removeUserAddedTracks,
#'   clarify or unsupported (with message).
#' @noRd
.planActions <- function(actions, state) {
    locus <- state[["locus"]]
    planned <- list()
    for (a in actions) {
        name <- a[["action"]]
        if (identical(name, "zoom") || identical(name, "pan")) {
            region <- if (identical(name, "zoom")) {
                .zoomRegion(locus, a[["direction"]], a[["factor"]])
            } else {
                .panRegion(locus, a[["direction"]], a[["screens"]])
            }
            if (is.null(region)) {
                planned <- c(planned, list(.clarifyAction(
                    "I need a chromosome window (chr:start-end) to zoom or pan; navigate to one first."
                )))
            } else {
                locus <- region
                planned <- c(planned, list(list(action = "showGenomicRegion", region = region)))
            }
        } else if (identical(name, "showGenomicRegion")) {
            locus <- a[["region"]]
            planned <- c(planned, list(a))
        } else if (identical(name, "removeTracksByName")) {
            a[["trackNames"]] <- unlist(a[["trackNames"]], use.names = FALSE)
            planned <- c(planned, list(a))
        } else {
            planned <- c(planned, list(a))
        }
    }
    planned
}
