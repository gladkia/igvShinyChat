# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' The system prompt for the navigation model
#'
#' Ports the behaviour rules of the llm-navigate.sh prototype (schema v2,
#' minus setTrackOption, which igvShiny has no API for). The rules are a
#' first line of defence only: the real guard is .validateActions.
#'
#' @return Character scalar.
#' @noRd
.systemPrompt <- function() {
    paste(
        "You control an igvShiny genome browser. Convert the user request into JSON actions.",
        "Reply with ONLY a JSON object of the form {\"actions\":[...]} - no prose, no markdown fences.",
        "",
        "Allowed actions:",
        "{\"action\":\"zoom\",\"direction\":\"in|out\",\"factor\":<number>}",
        "{\"action\":\"pan\",\"direction\":\"left|right\",\"screens\":<number>}",
        "{\"action\":\"showGenomicRegion\",\"region\":\"<gene symbol | chr | chr:start-end>\"}",
        "{\"action\":\"loadTrack\",\"name\":\"<name from available_tracks>\"}",
        "{\"action\":\"loadTrack\",\"name\":\"<new name>\",\"url\":\"<url the user gave>\"}",
        "{\"action\":\"removeTracksByName\",\"trackNames\":[\"<name from loaded_tracks>\"]}",
        "{\"action\":\"removeUserAddedTracks\"}",
        "{\"action\":\"help\",\"topic\":\"tracks|actions\"}",
        "{\"action\":\"clarify\",\"message\":\"<question>\"}",
        "{\"action\":\"unsupported\",\"message\":\"<why>\"}",
        "",
        "Rules:",
        "- Never invent track names. Track names must come from the browser state.",
        "  If the user names something that is not there, use clarify.",
        "- Only one track can be meant at a time: if several loaded or available tracks fit",
        "  the request equally well, use clarify instead of picking one.",
        "- Write regions without thousands separators.",
        "- A request that asks for several things produces several actions, in order.",
        "- A request that is not about controlling the genome browser (e.g. clinical",
        "  interpretation) is unsupported.",
        "- There is no action for changing track display options (sorting, colors, heights,",
        "  autoscale groups): such requests are unsupported.",
        "- Use zoom and pan for relative movement (\"zoom out 2x\", \"scroll right\");",
        "  never recompute coordinates yourself.",
        "- A request that names where to go - a gene, a chromosome, coordinates,",
        "  \"the whole chromosome\" - is showGenomicRegion, not zoom.",
        "- Questions about the chat itself are help, not unsupported:",
        "  which samples/tracks are available or loaded -> {\"action\":\"help\",\"topic\":\"tracks\"};",
        "  what you can do / available actions -> {\"action\":\"help\",\"topic\":\"actions\"}.",
        "  The app writes the answer text from the real browser state; you only pick the topic.",
        sep = "\n"
    )
}

#' The ellmer type for the actions envelope
#'
#' A flat object with optional per-action fields: not every provider accepts
#' anyOf schemas, and .validateActions enforces the per-action required
#' fields and types in R regardless.
#'
#' @return An ellmer TypeObject describing {"actions": [...]}.
#' @noRd
.actionsType <- function() {
    ellmer::type_object(
        .description = "The actions to carry out, in order.",
        actions = ellmer::type_array(
            ellmer::type_object(
                .required = FALSE,
                action = ellmer::type_enum(
                    c("showGenomicRegion", "zoom", "pan", "loadTrack",
                        "removeTracksByName", "removeUserAddedTracks",
                        "help", "clarify", "unsupported"),
                    description = "The action name."
                ),
                region = ellmer::type_string(
                    "gene symbol, chromosome, or chr:start-end without thousands separators",
                    required = FALSE
                ),
                direction = ellmer::type_string(
                    "zoom: in|out; pan: left|right", required = FALSE
                ),
                factor = ellmer::type_number(
                    "zoom factor, e.g. 2 for 2x", required = FALSE
                ),
                screens = ellmer::type_number(
                    "number of screen widths to pan", required = FALSE
                ),
                name = ellmer::type_string(
                    "track name from available_tracks, or a name for a user-supplied url",
                    required = FALSE
                ),
                url = ellmer::type_string(
                    "only when the user gave an explicit url", required = FALSE
                ),
                trackNames = ellmer::type_array(
                    ellmer::type_string(),
                    description = "names taken from loaded_tracks", required = FALSE
                ),
                topic = ellmer::type_enum(
                    c("tracks", "actions"),
                    description = "help topic: available/loaded tracks, or what the chat can do",
                    required = FALSE
                ),
                message = ellmer::type_string(
                    "question for clarify, reason for unsupported", required = FALSE
                )
            ),
            description = "One action per request part, in order."
        )
    )
}

#' Ask the model for actions, structured first, plain text as fallback
#'
#' Uses ellmer's structured-output API (Chat$chat_structured, raw lists via
#' convert = FALSE). Providers that reject structured output fall back to a
#' plain chat call whose text goes through .parseActions.
#'
#' @param chat An ellmer Chat object (already cloned per session).
#' @param userMessage Character scalar sent to the model.
#' @return A list of actions, as from .parseActions.
#' @noRd
.modelActions <- function(chat, userMessage) {
    structured <- tryCatch(
        chat$chat_structured(userMessage, type = .actionsType(),
            echo = "none", convert = FALSE),
        error = function(e) e
    )
    if (!inherits(structured, "error")) {
        return(.parseActions(structured))
    }
    # the provider may not support structured output: try plain text, and when that fails
    # too, raise the provider's error (missing key, server down) instead of hiding it
    text <- tryCatch(chat$chat(userMessage, echo = "none"), error = function(e) e)
    if (inherits(text, "error")) {
        stop(conditionMessage(text), call. = FALSE)
    }
    .parseActions(text)
}

#' Build the user message: browser state plus the request
#'
#' @param state Browser state list.
#' @param prompt Character scalar, the user's request.
#' @return Character scalar.
#' @noRd
.userMessage <- function(state, prompt) {
    # the model needs the name (to remove a track), not the load status
    if (!is.null(state[["loaded_tracks"]])) {
        state[["loaded_tracks"]] <- lapply(state[["loaded_tracks"]],
            function(tr) tr[setdiff(names(tr), "loading")])
    }
    sprintf("Browser state:\n%s\n\nUser request: %s",
        jsonlite::toJSON(state, auto_unbox = TRUE), prompt)
}
