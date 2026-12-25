# Test helpers: fixture loading, the fake chat, and the expected applied
# action list for each evaluation case.

# Load the 21 evaluation cases and the two browser states.
fixtureCases <- function() {
    lines <- readLines(test_path("fixtures", "cases.jsonl"))
    lapply(lines, function(ln) jsonlite::fromJSON(ln, simplifyVector = FALSE))
}

fixtureStates <- function() {
    jsonlite::fromJSON(test_path("fixtures", "states.json"), simplifyVector = FALSE)
}

stateA <- function() {
    fixtureStates()[["A"]]
}

tracksA <- function() {
    data.frame(
        name = c("normal.bam", "variants.vcf", "genes.bed"),
        type = c("alignment", "variant", "annotation"),
        url = c("https://data.example.org/normal.bam",
            "https://data.example.org/variants.vcf",
            "https://data.example.org/genes.bed"),
        stringsAsFactors = FALSE
    )
}

# Capture igvShiny calls: the exported functions are replaced with recorders
# scoped to the calling test frame.
mockIgv <- function(env) {
    env$calls <- list()
    record <- function(name) {
        function(session, id, ...) {
            args <- list(...)
            if (length(args) == 1L && is.null(names(args))) {
                # showGenomicRegion / removeTracksByName pass one unnamed arg
                argName <- if (identical(name, "showGenomicRegion")) "region" else "trackNames"
                names(args) <- argName
            }
            env$calls <- c(env$calls, list(c(list(fn = name, id = id), args)))
        }
    }
    testthat::local_mocked_bindings(
        showGenomicRegion = record("showGenomicRegion"),
        loadBamTrackFromURL = record("loadBamTrackFromURL"),
        loadBedGraphTrackFromURL = record("loadBedGraphTrackFromURL"),
        removeTracksByName = record("removeTracksByName"),
        getTrackNames = function(session, id, requestId = NULL) {
            env$requests <- c(env$requests, requestId)
            env$callsBefore <- c(env$callsBefore, length(env$calls))
        },
        removeUserAddedTracks = record("removeUserAddedTracks"),
        .package = "igvShiny",
        .env = parent.frame()
    )
}

# A fake ellmer-like chat: only the methods igvShinyChat calls. Returns the
# canned response keyed by the user prompt; no network, no model.
fakeChat <- function(responses) {
    state <- new.env(parent = emptyenv())
    state$system <- NULL
    state$calls <- list()
    list(
        clone = function() fakeChat(responses),
        set_system_prompt = function(value) {
            state$system <- value
            invisible(NULL)
        },
        get_system_prompt = function() state$system,
        chat_structured = function(..., type = NULL, echo = "none", convert = TRUE) {
            msg <- list(...)[[1L]]
            state$calls <- c(state$calls, list(msg))
            prompt <- sub("^.*User request: ", "", msg)
            if (!prompt %in% names(responses)) {
                stop("fakeChat: no golden response for prompt: ", prompt)
            }
            responses[[prompt]]
        },
        chat = function(..., echo = "none") {
            stop("fakeChat: plain chat should not be reached")
        },
        calls = function() state$calls
    )
}

# A fake chat that answers every fixture case with its golden v2 actions
# (falling back to the v1 golden where no v2 form exists).
goldenChat <- function() {
    cases <- fixtureCases()
    responses <- list()
    for (case in cases) {
        golden <- if (!is.null(case$golden_v2)) case$golden_v2 else case$golden
        responses[[case$prompt]] <- golden
    }
    fakeChat(responses)
}

# The action list a case should end up with after parse -> validate ->
# apply-planning: zoom/pan replaced by the region R computes. Cases with
# locus_after_jump exercise the pending path: the tail is planned against
# the simulated locus event, not the starting locus.
expectedApplied <- function(case, states) {
    state <- states[[case$state]]
    golden <- if (!is.null(case$golden_v2)) case$golden_v2 else case$golden
    actions <- igvShinyChat:::.parseActions(golden)
    actions <- igvShinyChat:::.validateActions(actions, state, case$prompt)
    parts <- igvShinyChat:::.splitPending(actions)
    planWith <- function(acts, locus) {
        lapply(acts, function(a) {
            if (identical(a$action, "zoom")) {
                region <- igvShinyChat:::.zoomRegion(locus, a$direction, a$factor)
                locus <<- region
                return(list(action = "showGenomicRegion", region = region))
            }
            if (identical(a$action, "pan")) {
                region <- igvShinyChat:::.panRegion(locus, a$direction, a$screens)
                locus <<- region
                return(list(action = "showGenomicRegion", region = region))
            }
            if (identical(a$action, "showGenomicRegion")) {
                locus <<- a$region
            }
            if (identical(a$action, "removeTracksByName")) {
                a$trackNames <- unlist(a$trackNames, use.names = FALSE)
            }
            a
        })
    }
    planned <- planWith(parts$now, state$locus)
    if (length(parts$pending) > 0L) {
        planned <- c(planned, planWith(parts$pending, case$locus_after_jump))
    }
    planned
}

# Capture what the chat panel shows: shinychat delivers assistant messages
# through session$sendCustomMessage("shinyChatMessage", ...). Wrapping the
# session's sender records the reply texts, scoped to the calling frame.
captureChat <- function(env) {
    env$chat <- character(0L)
    testthat::local_mocked_bindings(
        chat_append_message = function(id, msg, chunk = TRUE, ..., session) {
            env$chat <- c(env$chat, msg$content)
            invisible(NULL)
        },
        .package = "shinychat",
        .env = parent.frame()
    )
}
