#' Chat panel UI for an igvShiny browser
#'
#' A shinychat panel that pairs with \code{\link{igvChatServer}}. Place it
#' next to an \code{igvShiny::igvShinyOutput()} in your app or module UI.
#'
#' @param id Module id; the same id must be passed to
#'   \code{\link{igvChatServer}}.
#' @return A shinychat UI tag list.
#' @export
#' @examples
#' if (interactive()) {
#'   ui <- shiny::fluidPage(igvChatUI("nav"))
#' }
igvChatUI <- function(id) {
    shinychat::chat_ui(shiny::NS(id)("chat"),
        placeholder = "Ask the browser: go to BRCA1, zoom out 2x, load a track...",
        height = "100%")
}

#' Chat panel server for an igvShiny browser
#'
#' Wires a shinychat panel to an igvShiny widget in the same session. Each
#' user message is sent to the (per-session cloned) ellmer chat with the
#' browser state; the model's reply is parsed, repaired, validated against
#' the state and the user's own words, and only then applied through
#' igvShiny's exported functions. Zoom and pan arithmetic happens in R, not
#' in the model. Works both when called from a plain server function and
#' from inside a Shiny module.
#'
#' @param id Module id, matching \code{\link{igvChatUI}}.
#' @param igvId The outputId of the igvShiny widget, as addressed in this
#'   session: the bare id in a plain app, \code{session$ns("igv")} inside a
#'   module.
#' @param chat An ellmer Chat object, created by the app author with any
#'   provider (local OpenAI-compatible server, Claude, OpenAI, ...). The
#'   package stores no provider configuration and no keys. The object is
#'   cloned once per session, so concurrent users do not share history.
#' @param tracks Optional data frame of tracks the user may load by name,
#'   with columns \code{name}, \code{type} and \code{url}. Types map to
#'   igvShiny's URL loaders: alignment (BAM), cram, bedgraph, gff3, junction.
#'   Types without a URL loader (e.g. variant) are reported as unsupported.
#' @param session The Shiny session; defaults to the current reactive domain.
#' @param genome Optional genome id (e.g. "hg38") reported to the model as
#'   part of the browser state. igvShiny does not expose the widget's genome
#'   on the R side, so the app author supplies it.
#' @return Invisible NULL; called for its side effects.
#' @export
#' @examples
#' if (interactive()) {
#'   server <- function(input, output, session) {
#'     output$igv <- igvShiny::renderIgvShiny(
#'       igvShiny::igvShiny(igvShiny::parseAndValidateGenomeSpec("hg38"))
#'     )
#'     chat <- ellmer::chat_openai_compatible(
#'       base_url = Sys.getenv("LLM_BASE_URL"),
#'       model = Sys.getenv("LLM_MODEL"),
#'       api_key = Sys.getenv("LLM_API_KEY")
#'     )
#'     igvChatServer("nav", igvId = "igv", chat = chat)
#'   }
#' }
igvChatServer <- function(id, igvId, chat, tracks = NULL,
    session = shiny::getDefaultReactiveDomain(), genome = NULL) {
    stopifnot(.isString(igvId))
    if (!is.null(tracks)) {
        stopifnot(is.data.frame(tracks),
            all(c("name", "type", "url") %in% names(tracks)))
    }
    shiny::moduleServer(id, function(input, output, session) {
        .chatSession(session, igvId, chat, tracks, genome)
    })
}

#' Per-session chat wiring, shared by plain and module use
#'
#' @param session The (possibly module-scoped) Shiny session.
#' @param igvId Widget outputId as addressed in this session.
#' @param chat The user-supplied ellmer Chat object.
#' @param tracks Available-tracks data frame or NULL.
#' @param genome Genome id or NULL.
#' @return Invisible NULL.
#' @noRd
.chatSession <- function(session, igvId, chat, tracks, genome = NULL) {
    chatClone <- chat$clone()
    chatClone$set_system_prompt(.systemPrompt())
    loaded <- shiny::reactiveVal(list())
    # The chat UI lives in this module's namespace (igvChatUI(id)): shinychat
    # names its input <ns(chat)>_user_input, and session$input resolves names
    # through the module ns, so the name to watch here is "chat_user_input".
    # Use session$input, not the module function's input argument: observers
    # run later, after the module frame is gone, and the session survives.
    shiny::observeEvent(session$input[["chat_user_input"]], {
        prompt <- session$input[["chat_user_input"]]
        if (is.list(prompt)) {
            prompt <- prompt[[1L]]
        }
        if (!.isString(prompt)) {
            return()
        }
        shinychat::chat_append_message("chat",
            list(role = "user", content = prompt), chunk = FALSE,
            session = session)
        state <- list(
            genome = genome,
            locus = .currentLocus(session$input, igvId, session),
            loaded_tracks = loaded(),
            available_tracks = .tracksAsList(tracks)
        )
        reply <- tryCatch({
            actions <- .modelActions(chatClone, .userMessage(state, prompt))
            actions <- .validateActions(actions, state, prompt)
            .applyActions(actions, session, igvId, state, tracks, loaded)
        }, error = function(e) {
            sprintf("Something went wrong talking to the model: %s",
                conditionMessage(e))
        })
        shinychat::chat_append_message("chat",
            list(role = "assistant", content = reply), chunk = FALSE,
            session = session)
    })
    invisible(NULL)
}

#' Convert the available-tracks data frame to the state's list form
#'
#' @param tracks Data frame with name, type, url, or NULL.
#' @return List of track lists (possibly empty).
#' @noRd
.tracksAsList <- function(tracks) {
    if (is.null(tracks) || NROW(tracks) == 0L) {
        return(list())
    }
    lapply(seq_len(NROW(tracks)), function(i) {
        list(name = as.character(tracks[["name"]][[i]]),
            type = as.character(tracks[["type"]][[i]]),
            url = as.character(tracks[["url"]][[i]]))
    })
}
