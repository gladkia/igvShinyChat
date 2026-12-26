# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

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
#'   ui <- bslib::page_fluid(igvChatUI("nav"))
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
#' in the model. After a jump by name (gene, whole chromosome) a relative
#' move waits for the locus event igv.js reports, and is dropped with a
#' note after 10 seconds or a new user message. Works both when called
#' from a plain server function and from inside a Shiny module.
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
#'   igvShiny's URL loaders: alignment (BAM), cram, bedgraph, gff3, junction,
#'   variant (VCF; a \code{.vcf.gz} needs its \code{.tbi} next to it).
#'   Types without a URL loader (e.g. annotation) are reported as unsupported.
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
#'       credentials = function() Sys.getenv("LLM_API_KEY", "none")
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
    # Actions deferred until igv.js reports the window after a jump by name
    # (gene, whole chromosome): R cannot compute zoom/pan coordinates before
    # the locus event arrives. NULL when nothing is waiting. Each entry
    # carries its own deadline token so an expired timer cannot drop a newer
    # request's pending actions.
    pending <- shiny::reactiveVal(NULL)
    # Loads sent to the browser and not yet confirmed: track names by request
    # id, oldest first. igvShiny answers getTrackNames after the loads queued
    # before it have finished, so the reply tells which tracks are really there.
    checks <- new.env(parent = emptyenv())
    checks$n <- 0L
    checks$open <- list()
    checkLoads <- function(names) {
        checks$n <- checks$n + 1L
        id <- paste0(session$ns("load"), checks$n)
        checks$open[[id]] <- names
        igvShiny::getTrackNames(session, igvId, requestId = id)
    }
    browserState <- function() {
        list(
            genome = genome,
            locus = .currentLocus(session$input, igvId, session),
            loaded_tracks = loaded(),
            available_tracks = .tracksAsList(tracks)
        )
    }
    say <- function(text) {
        shinychat::chat_append_message("chat",
            list(role = "assistant", content = text), chunk = FALSE,
            session = session)
    }
    # Apply what can run now; hold the zoom/pan tail until the locus event.
    # Shared by the message observer and the locus observer, so a pending
    # tail that itself jumps by name re-defers the same way.
    runActions <- function(actions) {
        state <- browserState()
        parts <- .splitPending(actions)
        sent <- new.env(parent = emptyenv())
        note <- .applyActions(parts$now, session, igvId, state, tracks, loaded,
            onLoad = function(name) sent$names <- union(sent$names, name))
        if (length(sent$names) > 0L) {
            checkLoads(sent$names)
        }
        if (.endsAtCoordinates(parts$now)) {
            # igvShiny reports no locus event after a jump to coordinates, so
            # the next zoom would start from the old window: ask for it.
            igvShiny::getGenomicRegion(session, igvId)
        }
        if (length(parts$pending) > 0L) {
            token <- new.env(parent = emptyenv())
            pending(list(actions = parts$pending, token = token))
            note <- paste(note, paste("I will carry out the rest once the",
                "browser reports the new region."))
            # One-shot expiry: after 10 s, drop this request's pending
            # actions (identified by the token) and say so in the chat.
            # The first run only arms the timer; the timer's invalidation
            # triggers the second run, which does the work.
            token$armed <- FALSE
            obs <- shiny::observe({
                if (!token$armed) {
                    token$armed <- TRUE
                    shiny::invalidateLater(10000, session)
                    return()
                }
                cur <- shiny::isolate(pending())
                if (!is.null(cur) && identical(cur$token, token)) {
                    pending(NULL)
                    say(paste("The browser did not report the new region",
                        "in time; I dropped the pending follow-up.",
                        "Please ask again."))
                }
                obs$destroy()
            })
        }
        note
    }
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
        # A new request supersedes anything still waiting for the locus event.
        if (!is.null(pending())) {
            pending(NULL)
            say(paste("I dropped the pending follow-up from your previous",
                "request; you sent a new message before the browser",
                "reported the new region."))
        }
        # shinychat shows the user's own message already; append only the reply
        reply <- tryCatch({
            state <- browserState()
            actions <- .modelActions(chatClone, .userMessage(state, prompt))
            actions <- .validateActions(actions, state, prompt)
            runActions(actions)
        }, error = function(e) {
            sprintf("Something went wrong talking to the model: %s",
                conditionMessage(e))
        })
        say(reply)
    })
    # igv.js reports the window through the same inputs .currentLocus reads.
    # The widget's ns is unknown here, so watch every candidate name at the
    # root session; .currentLocus picks the first one that carries a value.
    root <- session$rootScope()
    # igvShiny reports no locus until the view first moves, so a zoom as the
    # first request would have no window to start from: ask once the browser is
    # there. igvReady carries the widget's id and fires again on a re-render.
    # For an app that starts at a gene name igvShiny <= 1.11.24 answers with that
    # name, not a window, and the first zoom still has to ask.
    shiny::observeEvent(root$input[["igvReady"]], {
        if (identical(root$input[["igvReady"]], igvId)) {
            igvShiny::getGenomicRegion(session, igvId)
        }
    }, domain = root)
    shiny::observeEvent(.locusSignal(root, igvId), {
        entry <- pending()
        if (is.null(entry)) {
            return()
        }
        locus <- .currentLocus(session$input, igvId, session)
        if (is.null(.parseLocus(locus))) {
            # A gene symbol or whole chromosome: keep waiting for the window.
            return()
        }
        pending(NULL)
        # An error here would end the Shiny session.
        say(tryCatch(runActions(entry$actions), error = function(e) {
            sprintf("Something went wrong with the follow-up: %s",
                conditionMessage(e))
        }))
    }, ignoreInit = TRUE, domain = root)
    shiny::observeEvent(root$input[[paste0("trackNamesReply.", igvId)]], {
        reply <- root$input[[paste0("trackNamesReply.", igvId)]]
        id <- reply[["requestId"]]
        if (!.isString(id) || !(id %in% names(checks$open))) {
            return()
        }
        # Replies come in request order. An older request still open was
        # dropped (the widget rendered again), so this reply settles it too.
        settled <- seq_len(match(id, names(checks$open)))
        # a track removed in the meantime is not worth a message
        names <- intersect(unlist(checks$open[settled]), .trackNames(loaded()))
        checks$open <- checks$open[-settled]
        failed <- setdiff(names, unlist(reply[["trackNames"]]))
        # leave alone a name that a newer request is loading again
        done <- setdiff(names, unlist(checks$open))
        loaded(lapply(
            Filter(function(tr) !(tr[["name"]] %in% intersect(failed, done)), loaded()),
            function(tr) {
                if (tr[["name"]] %in% done) {
                    tr[["loading"]] <- NULL
                }
                tr
            }))
        if (length(names) > 0L) {
            ok <- Filter(function(tr) tr[["name"]] %in% setdiff(names, failed), loaded())
            say(.loadResult(ok, failed))
        }
    }, domain = root)
    invisible(NULL)
}

#' The chat message once igv.js has finished loading tracks
#'
#' igv.js adds a BAM or CRAM track without reading it: a wrong address fails
#' later, when reads are fetched, so those tracks get a caveat.
#'
#' @param ok List of the tracks (name, type) now in the browser.
#' @param failed Names of the tracks that did not load.
#' @return Character scalar.
#' @noRd
.loadResult <- function(ok, failed) {
    reads <- Filter(function(tr) tr[["type"]] %in% c("alignment", "cram"), ok)
    paste(c(
        if (length(ok) > 0L) sprintf("Added %s to the browser.", toString(.trackNames(ok))),
        if (length(reads) > 0L) {
            sprintf(paste("Reads of %s are fetched as you navigate, so a wrong",
                "address shows only then."), toString(.trackNames(reads)))
        },
        if (length(failed) > 0L) {
            sprintf(paste("Could not load %s. Check that the file and its",
                "index exist and that the server allows access from this page."),
                toString(failed))
        }), collapse = "\n")
}

#' A reactive that changes whenever the widget's locus event fires
#'
#' Reads every candidate input name .currentLocus would read, so a change
#' on any of them invalidates the observer. Reading them all (not stopping
#' at the first non-NULL) keeps the dependency set complete.
#'
#' @param root The root Shiny session.
#' @param igvId Widget outputId as addressed in this session.
#' @return Character vector of the current values (NULL entries dropped);
#'   its only purpose is to carry the reactive dependencies.
#' @noRd
.locusSignal <- function(root, igvId) {
    vals <- lapply(.locusInputNames(igvId), function(nm) root$input[[nm]])
    unlist(vals, use.names = FALSE)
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
