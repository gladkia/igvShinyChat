# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Parse model output into a list of actions
#'
#' Accepts the list produced by ellmer structured output (with or without the
#' \code{actions} wrapper) or a JSON string. Repairs the shape drift observed
#' in the prototype: markdown fences, a bare action object, a bare array of
#' action objects, or a single action not wrapped in a list. Anything that
#' cannot be repaired becomes a single clarify action; this function never
#' throws.
#'
#' @param x A list (structured output) or a character scalar (JSON text).
#' @return A list of action lists, each with at least an \code{action} element.
#' @noRd
.parseActions <- function(x) {
    if (is.character(x)) {
        if (length(x) != 1L || is.na(x)) {
            return(.clarifyFallback())
        }
        parsed <- .parseJsonText(x)
        if (is.null(parsed)) {
            return(.clarifyFallback())
        }
        x <- parsed
    }
    if (!is.list(x)) {
        return(.clarifyFallback())
    }
    if (!is.null(x[["actions"]])) {
        actions <- x[["actions"]]
        if (is.list(actions) && !is.null(actions[["action"]])) {
            actions <- list(actions)
        }
    } else if (!is.null(x[["action"]])) {
        actions <- list(x)
    } else if (length(x) > 0L && is.null(names(x)) &&
        all(vapply(x, function(a) is.list(a) && !is.null(a[["action"]]), logical(1L)))) {
        actions <- x
    } else {
        return(.clarifyFallback())
    }
    if (!is.list(actions)) {
        return(.clarifyFallback())
    }
    actions <- Filter(function(a) is.list(a) && .isString(a[["action"]]), actions)
    if (length(actions) == 0L) {
        return(.clarifyFallback())
    }
    actions
}

#' Parse JSON text, repairing fences and stray prose
#'
#' @param text Character scalar, possibly wrapped in markdown fences or
#'   surrounded by prose.
#' @return The parsed list, or NULL when nothing usable was found.
#' @noRd
.parseJsonText <- function(text) {
    text <- trimws(text)
    text <- sub("^```[a-zA-Z]*\\s*", "", text)
    text <- sub("\\s*```$", "", text)
    text <- trimws(text)
    out <- .tryJson(text)
    if (!is.null(out)) {
        return(out)
    }
    # Balance the JSON delimiters by scanning every character: gregexpr
    # collapses adjacent closers ("}]}") into one match, so a position list
    # from it miscounts the depth.
    chars <- strsplit(text, "", fixed = TRUE)[[1L]]
    depth <- 0L
    start <- 0L
    for (pos in seq_along(chars)) {
        ch <- chars[[pos]]
        if (ch == "{" || ch == "[") {
            if (depth == 0L) {
                start <- pos
            }
            depth <- depth + 1L
        } else if (ch == "}" || ch == "]") {
            if (depth > 0L) {
                depth <- depth - 1L
                if (depth == 0L) {
                    out <- .tryJson(substr(text, start, pos))
                    if (!is.null(out)) {
                        return(out)
                    }
                }
            }
        }
    }
    NULL
}

#' jsonlite::fromJSON that returns NULL instead of throwing
#'
#' @param text Character scalar of JSON.
#' @return Parsed list or NULL.
#' @noRd
.tryJson <- function(text) {
    tryCatch(
        jsonlite::fromJSON(text, simplifyVector = FALSE),
        error = function(e) NULL
    )
}
