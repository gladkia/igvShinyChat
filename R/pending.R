# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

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

#' Does a request leave the browser at coordinates computed in R?
#'
#' @param actions Actions applied now.
#' @return TRUE when the last move is a zoom, a pan or a jump to
#'   "chr:start-end"; FALSE for a jump by name or no move at all.
#' @noRd
.endsAtCoordinates <- function(actions) {
    moves <- c("showGenomicRegion", "zoom", "pan")
    i <- Position(function(a) a[["action"]] %in% moves, actions, right = TRUE)
    if (is.na(i)) {
        return(FALSE)
    }
    last <- actions[[i]]
    !identical(last[["action"]], "showGenomicRegion") ||
        !is.null(.parseLocus(last[["region"]]))
}
