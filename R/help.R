# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Build the reply to a help action from the real browser state
#'
#' The model only picks the topic; the answer text is built here in R from
#' the state the app supplied, so it cannot invent tracks or capabilities.
#'
#' @param topic "tracks" or "actions" (the validator normalises anything
#'   else to "actions").
#' @param state Browser state list (genome, loaded_tracks, available_tracks).
#' @return Character scalar, the message to show in the chat.
#' @noRd
.helpReply <- function(topic, state) {
    if (identical(topic, "tracks")) {
        return(.helpTracksReply(state))
    }
    paste(
        "Here is what I can do:",
        "- navigate: go to a gene, a chromosome, chr:position or chr:start-end",
        "- zoom in or out by a factor",
        "- pan left or right by screen widths",
        "- load a track from the list of available tracks, or from a URL you give me",
        "- remove tracks by name, or remove all tracks added in this chat",
        "- answer questions about the available tracks or these actions",
        sep = "\n"
    )
}

#' The tracks part of the help reply, built from the state
#'
#' @param state Browser state list.
#' @return Character scalar.
#' @noRd
.helpTracksReply <- function(state) {
    fmt <- function(trs) {
        vapply(trs, function(tr) {
            type <- tr[["type"]]
            if (.isString(type)) {
                sprintf("%s (%s)", tr[["name"]], type)
            } else {
                as.character(tr[["name"]])
            }
        }, character(1L))
    }
    avail <- state[["available_tracks"]]
    loaded <- state[["loaded_tracks"]]
    if (is.null(avail)) {
        avail <- list()
    }
    if (is.null(loaded)) {
        loaded <- list()
    }
    parts <- character(0L)
    if (length(avail) == 0L) {
        parts <- c(parts,
            "No tracks are available to load in this session. You can ask me to load a track from a URL you provide.")
    } else {
        parts <- c(parts, sprintf("Available tracks you can load: %s.",
            toString(fmt(avail))))
    }
    loading <- vapply(loaded, function(tr) isTRUE(tr[["loading"]]), logical(1L))
    if (any(!loading)) {
        parts <- c(parts, sprintf("Currently loaded: %s.", toString(fmt(loaded[!loading]))))
    } else {
        parts <- c(parts, "No tracks are loaded yet.")
    }
    if (any(loading)) {
        parts <- c(parts, sprintf("Still loading: %s.", toString(fmt(loaded[loading]))))
    }
    paste(parts, collapse = "\n")
}
