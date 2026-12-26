# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Most actions accepted from one model reply, on top of one per available
#' track ("load all samples" is one action per track)
#' @noRd
.maxActions <- 10L

#' Validate actions against the browser state and the user prompt
#'
#' The track guard, in code rather than in the prompt: the model may only
#' name tracks that exist in the browser state (loaded tracks for removal,
#' available tracks for loading), and a URL is accepted only when it appears
#' verbatim in the user prompt. Unknown action names and wrong value types
#' are rewritten to clarify. The prototype showed models invent both track
#' names and URLs; this validator cannot be talked out of its rules.
#'
#' @param actions List of action lists, as produced by \code{.parseActions}.
#' @param state List with \code{genome}, \code{locus}, \code{loaded_tracks}
#'   and \code{available_tracks}.
#' @param userPrompt Character scalar, the user's message this turn.
#' @return A cleaned list of actions; never throws.
#' @noRd
.validateActions <- function(actions, state, userPrompt) {
    if (!is.list(actions) || length(actions) == 0L) {
        return(.clarifyFallback())
    }
    if (!is.character(userPrompt) || length(userPrompt) != 1L || is.na(userPrompt)) {
        userPrompt <- ""
    }
    loaded <- .trackNames(state[["loaded_tracks"]])
    avail <- state[["available_tracks"]]
    if (is.null(avail)) {
        avail <- list()
    }
    limit <- .maxActions + length(avail)
    if (length(actions) > limit) {
        return(list(.clarifyAction(sprintf(
            "That is more than %d steps at once; could you split it up?", limit))))
    }
    out <- lapply(actions, function(a) {
        .validateOne(a, loaded, avail, userPrompt)
    })
    out
}

#' Validate one action
#'
#' @param a A single action list.
#' @param loaded Character vector of loaded track names.
#' @param avail List of available-track lists (name, type, url).
#' @param userPrompt Character scalar.
#' @return The action unchanged when legal, otherwise a clarify or
#'   unsupported action.
#' @noRd
.validateOne <- function(a, loaded, avail, userPrompt) {
    if (!is.list(a) || !.isString(a[["action"]])) {
        return(.clarifyAction("I could not understand that action, could you rephrase?"))
    }
    switch(a[["action"]],
        showGenomicRegion = .validateRegion(a),
        zoom = .validateZoom(a),
        pan = .validatePan(a),
        loadTrack = .validateLoad(a, avail, userPrompt),
        removeTracksByName = .validateRemove(a, loaded),
        removeUserAddedTracks = a,
        help = .validateHelp(a),
        clarify = .validateMessage(a),
        unsupported = .validateMessage(a),
        .clarifyAction(sprintf("I do not know the action \"%s\".", a[["action"]]))
    )
}

#' Validate a help action
#'
#' The topic is normalised: anything other than "tracks" (including a
#' missing or unknown topic) becomes "actions". Extra fields are dropped;
#' the reply text is built in R from the state, never by the model.
#'
#' @param a Action list.
#' @return The action with a legal topic.
#' @noRd
.validateHelp <- function(a) {
    topic <- if (identical(a[["topic"]], "tracks")) "tracks" else "actions"
    list(action = "help", topic = topic)
}

#' Validate a showGenomicRegion action
#'
#' The region must be a gene symbol or chromosome name (letters, digits and
#' \code{_ . -} only), alone or followed by a position (\code{chr:pos}) or a
#' window (\code{chr:start-end}); thousands separators in the coordinates are
#' removed. Anything else becomes a clarify, so free text never reaches
#' igvShiny as a region.
#'
#' @param a Action list.
#' @return The action (region normalised) or a clarify replacement.
#' @noRd
.validateRegion <- function(a) {
    region <- trimws(if (.isString(a[["region"]])) a[["region"]] else "")
    # a coordinate: plain digits, or groups of three with thousands separators
    num <- "([0-9]+|[0-9]{1,3}(,[0-9]{3})+)"
    # perl: R's default engine miscounts the nested {3} and accepts "55019017,55211628"
    if (grepl(sprintf("^[A-Za-z0-9_.-]+(:%s(-%s)?)?$", num, num), region, perl = TRUE)) {
        region <- gsub(",", "", region, fixed = TRUE)
        # a window must also make sense: start >= 1 and end >= start
        if (!grepl(":", region, fixed = TRUE) || grepl(":0*[1-9][0-9]*$", region) ||
            !is.null(.parseLocus(region))) {
            a[["region"]] <- region
            return(a)
        }
    }
    .clarifyAction(paste("Which region should I show? Give a gene symbol,",
        "a chromosome, chr:position or chr:start-end."))
}

#' Validate a zoom action
#'
#' @param a Action list.
#' @return The action or a clarify replacement.
#' @noRd
.validateZoom <- function(a) {
    if (!identical(a[["direction"]], "in") && !identical(a[["direction"]], "out")) {
        return(.clarifyAction("Should I zoom in or out?"))
    }
    factor <- a[["factor"]]
    if (!.isPositiveNumber(factor) || factor < 1.01 || factor > 1000) {
        return(.clarifyAction(
            "By what factor should I zoom? Please give a number between 1.01 and 1000."))
    }
    a
}

#' Validate a pan action
#'
#' @param a Action list.
#' @return The action or a clarify replacement.
#' @noRd
.validatePan <- function(a) {
    if (!identical(a[["direction"]], "left") && !identical(a[["direction"]], "right")) {
        return(.clarifyAction("Should I pan left or right?"))
    }
    screens <- a[["screens"]]
    if (!.isPositiveNumber(screens) || screens > 100) {
        return(.clarifyAction(
            "How many screens should I pan? Please give a number above 0 and at most 100."))
    }
    a
}

#' Validate a loadTrack action
#'
#' A load is legitimate only when the name is in the catalogue, or when the
#' URL was supplied by the user as a discrete token of their message. A URL
#' the model produced on its own is a fabrication: igvShiny would go and
#' fetch it. A catalogue name echoed together with its own listed URL is
#' normalised to a load by name; a catalogue name with a different URL is
#' ambiguous and becomes clarify. Only a URL from the user must be http(s) or
#' ftp: catalogue URLs are the app author's and may be relative or gs://.
#'
#' @param a Action list.
#' @param avail List of available-track lists (name, type, url).
#' @param userPrompt Character scalar.
#' @return The action or a clarify replacement.
#' @noRd
.validateLoad <- function(a, avail, userPrompt) {
    name <- a[["name"]]
    url <- a[["url"]]
    if (!.isString(name)) {
        return(.clarifyAction("Which track should I load?"))
    }
    if (!is.null(url) && !.isString(url)) {
        return(.clarifyAction("That track URL does not look right, could you rephrase?"))
    }
    availNames <- .trackNames(avail)
    if (name %in% availNames) {
        if (is.null(url)) {
            return(a)
        }
        listed <- avail[[which(availNames == name)[[1L]]]][["url"]]
        if (identical(url, listed)) {
            # load by name: the model merely echoed the catalogue URL
            a[["url"]] <- NULL
            return(a)
        }
        return(.clarifyAction(sprintf(
            "There is already a track named \"%s\" with a different URL; which one did you mean?",
            name)))
    }
    if (.isString(url) && .urlInPrompt(url, userPrompt)) {
        if (!.isHttpUrl(url)) {
            return(.clarifyAction(
                "Track URLs must start with http://, https:// or ftp://."))
        }
        return(a)
    }
    .clarifyAction(sprintf("There is no track named \"%s\" in this session.", name))
}

#' Test for an http(s) or ftp URL without whitespace
#'
#' @param url Character scalar.
#' @return TRUE when url has an allowed scheme.
#' @noRd
.isHttpUrl <- function(url) {
    grepl("^(https?|ftp)://[^[:space:]]+$", url, ignore.case = TRUE)
}

#' Test whether a URL appears as a discrete token of the user prompt
#'
#' Substring matching is not enough: a fabricated shorter URL inside a
#' longer one the user typed would pass. Split the prompt on whitespace and
#' require equality with a whole token, after trimming trailing sentence
#' punctuation (and matching leading quote/bracket characters).
#'
#' @param url Character scalar.
#' @param userPrompt Character scalar.
#' @return TRUE when the URL is a token of the prompt.
#' @noRd
.urlInPrompt <- function(url, userPrompt) {
    tokens <- strsplit(userPrompt, "[[:space:]]+")[[1L]]
    # "]" must come first in a POSIX bracket expression to be literal
    tokens <- sub("[].,;:)>\"'?!`]+$", "", tokens)
    tokens <- sub("^[[(<\"'`]+", "", tokens)
    url %in% tokens
}

#' Validate a removeTracksByName action
#'
#' @param a Action list.
#' @param loaded Character vector of loaded track names.
#' @return The action or a clarify replacement.
#' @noRd
.validateRemove <- function(a, loaded) {
    nms <- a[["trackNames"]]
    if (is.character(nms) && length(nms) == 1L) {
        nms <- as.list(nms)
    }
    ok <- is.list(nms) && length(nms) > 0L &&
        all(vapply(nms, .isString, logical(1L)))
    if (!ok) {
        return(.clarifyAction("Which tracks should I remove?"))
    }
    nms <- unlist(nms, use.names = FALSE)
    if (!all(nms %in% loaded)) {
        return(.clarifyAction("Those track names are not loaded."))
    }
    a[["trackNames"]] <- as.list(nms)
    a
}

#' Validate a clarify or unsupported action
#'
#' @param a Action list.
#' @return The action, with a generic message substituted when missing.
#' @noRd
.validateMessage <- function(a) {
    if (!.isString(a[["message"]])) {
        a[["message"]] <- "Could you rephrase that?"
    }
    a
}
