#' Split validated actions into an immediate part and a deferred tail
#'
#' After a showGenomicRegion whose region is not a "chr:start-end" window
#' (a gene symbol, a whole chromosome), R does not know the coordinates:
#' igv.js reports them later through the currentGenomicRegion input event.
#' When a zoom or pan follows such a jump, the remaining actions are kept
#' pending (per session) and run when the locus event arrives. A jump to
#' explicit coordinates keeps the synchronous threading of .planActions.
#' The server re-splits the tail when it runs it, so a chain of jumps and
#' moves defers step by step. Pure function; no session is touched. Used
#' by the server and by the evaluation script.
#'
#' @param actions List of validated action lists.
#' @return List with \code{now} (actions to apply immediately) and
#'   \code{pending} (the deferred tail, an empty list when nothing must
#'   wait for the locus event).
#' @noRd
.splitPending <- function(actions) {
    if (!is.list(actions)) {
        actions <- list()
    }
    for (i in seq_along(actions)) {
        a <- actions[[i]]
        if (!identical(a[["action"]], "showGenomicRegion") ||
            !is.null(.parseLocus(a[["region"]]))) {
            next
        }
        tail <- if (i < length(actions)) {
            actions[seq.int(i + 1L, length(actions))]
        } else {
            list()
        }
        if (any(vapply(tail, function(b) {
            identical(b[["action"]], "zoom") || identical(b[["action"]], "pan")
        }, logical(1L)))) {
            return(list(now = actions[seq_len(i)], pending = tail))
        }
    }
    list(now = actions, pending = list())
}

#' The last jump of a request, when it goes by name
#'
#' @param actions Actions about to be applied.
#' @param from Locus the browser shows before they run.
#' @return List with \code{region} and \code{from}, or NULL when the last
#'   jump (if any) goes to explicit coordinates.
#' @noRd
.lastNamedJump <- function(actions, from) {
    moves <- c("showGenomicRegion", "zoom", "pan")
    jumps <- Filter(function(a) a[["action"]] %in% moves, actions)
    if (length(jumps) == 0L) {
        return(NULL)
    }
    last <- jumps[[length(jumps)]]
    if (!identical(last[["action"]], "showGenomicRegion") ||
        !is.null(.parseLocus(last[["region"]]))) {
        return(NULL)
    }
    list(region = last[["region"]], from = from)
}

#' Replace a jump to where the browser already is by its coordinates
#'
#' igvShiny sends no locus event for such a jump, so a zoom waiting for one
#' would expire. Only the first jump can start from the current locus.
#'
#' @param actions List of validated action lists.
#' @param windows Named list: upper-case region name to reported window.
#' @param locus Locus the browser shows now.
#' @return The actions, with the first jump's region replaced if it applies.
#' @noRd
.resolveCurrentJump <- function(actions, windows, locus) {
    i <- Position(function(a) identical(a[["action"]], "showGenomicRegion"),
        actions)
    if (!is.na(i)) {
        known <- windows[[toupper(actions[[i]][["region"]])]]
        if (!is.null(known) && identical(known, locus)) {
            actions[[i]][["region"]] <- known
        }
    }
    actions
}
