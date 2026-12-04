# A fake ellmer-like chat object: only the methods igvShinyChat calls.
# Returns canned responses keyed by the user prompt; records every message
# it was sent. No network, no model. Used by the tests (via the copy in
# tests/testthat/helper-fake-chat.R) and by eval-nav.R --fake.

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

# Build a fake chat answering each case with its golden actions
# (golden_v2 where present, else golden).
goldenChatFromCases <- function(cases) {
    responses <- list()
    for (case in cases) {
        golden <- if (!is.null(case$golden_v2)) case$golden_v2 else case$golden
        responses[[case$prompt]] <- golden
    }
    fakeChat(responses)
}