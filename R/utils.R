# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Internal helpers shared across igvShinyChat
#'
#' Small utilities used by the parser, the validator and the action applier.
#' None of them is exported.
#'
#' @name igvShinyChat-internal
#' @keywords internal
#' @noRd
NULL

#' Build the fallback clarify action
#'
#' @return A one-element action list asking the user to rephrase.
#' @noRd
.clarifyFallback <- function() {
    list(list(
        action = "clarify",
        message = "I could not understand that, could you rephrase?"
    ))
}

#' Build a clarify action with a custom message
#'
#' @param message Character scalar shown to the user.
#' @return A single action list.
#' @noRd
.clarifyAction <- function(message) {
    list(action = "clarify", message = message)
}

#' Build an unsupported action with a custom message
#'
#' @param message Character scalar shown to the user.
#' @return A single action list.
#' @noRd
.unsupportedAction <- function(message) {
    list(action = "unsupported", message = message)
}

#' Test for a non-empty character scalar
#'
#' @param x Any R object.
#' @return TRUE when x is a length-one character vector that is not NA and
#'   not the empty string.
#' @noRd
.isString <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

#' Test for a finite positive number
#'
#' @param x Any R object.
#' @return TRUE when x is a length-one numeric vector, finite and > 0.
#' @noRd
.isPositiveNumber <- function(x) {
    is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x > 0
}

#' Names of tracks in a state list
#'
#' @param tracks A list of track lists (each with a name element), or NULL.
#' @return Character vector of track names (possibly empty).
#' @noRd
.trackNames <- function(tracks) {
    if (is.null(tracks) || length(tracks) == 0L) {
        return(character(0L))
    }
    vapply(tracks, function(tr) {
        nm <- tr[["name"]]
        if (.isString(nm)) nm else ""
    }, character(1L))
}
