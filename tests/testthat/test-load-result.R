# A load is confirmed by igvShiny's getTrackNames reply, which comes after the
# load has settled in igv.js. The reply is simulated with setInputs.

loadApp <- function(env) {
    load <- function(...) {
        list(actions = lapply(c(...), function(n) list(action = "loadTrack", name = n)))
    }
    chat <- fakeChat(list(
        "load a" = load("a"),
        "load both" = load("a", "b"),
        "load gene track" = load("g"),
        "remove a" = list(actions = list(
            list(action = "removeTracksByName", trackNames = list("a")))),
        "which tracks" = list(actions = list(list(action = "help", topic = "tracks")))))
    tracks <- data.frame(name = c("a", "b", "g"), type = c("alignment", "bedgraph", "annotation"),
        url = c("https://x.org/a.bam", "https://x.org/b.bedgraph", "https://x.org/g.bed"))
    shiny::shinyApp(shiny::fluidPage(), function(input, output, session) {
        igvChatServer("nav", igvId = "igv", chat = chat, tracks = tracks)
    })
}

test_that("a load is reported as done only after the browser confirms it", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    shiny::testServer(loadApp(env), {
        session$setInputs("nav-chat_user_input" = "load both")
        expect_identical(env$chat, "Loading a...\nLoading b...")
        expect_length(env$requests, 1L)
        # the request follows both loads
        expect_identical(env$callsBefore, 2L)
        # a reply to somebody else's request changes nothing
        session$setInputs("trackNamesReply.igv" = list(requestId = "other", trackNames = list()))
        expect_length(env$chat, 1L)
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[1L]], trackNames = list("ref", "b")))
        expect_match(env$chat[[2L]], "Added b to the browser.\nCould not load a. ", fixed = TRUE)
        session$setInputs("nav-chat_user_input" = "which tracks")
        expect_match(env$chat[[3L]], "Currently loaded: b (bedgraph).", fixed = TRUE)
    })
})

test_that("a failed load does not drop a track that is being loaded again", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    shiny::testServer(loadApp(env), {
        session$setInputs("nav-chat_user_input" = "load a")
        session$setInputs("nav-chat_user_input" = "which tracks")
        expect_match(env$chat[[2L]], "No tracks are loaded yet.\nStill loading: a (alignment).",
            fixed = TRUE)
        session$setInputs("nav-chat_user_input" = "load a")
        expect_length(unique(env$requests), 2L)
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[1L]], trackNames = list()))
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[2L]], trackNames = list("a")))
        expect_match(env$chat[[5L]], "^Added a to the browser\\.\nReads of a are fetched")
        session$setInputs("nav-chat_user_input" = "which tracks")
        expect_match(env$chat[[6L]], "Currently loaded: a (alignment).", fixed = TRUE)
    })
})

test_that("a track removed while loading, or never sent, gets no result message", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    shiny::testServer(loadApp(env), {
        session$setInputs("nav-chat_user_input" = "load gene track")
        expect_length(env$requests, 0L)
        session$setInputs("nav-chat_user_input" = "load a")
        session$setInputs("nav-chat_user_input" = "remove a")
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[1L]], trackNames = list("a")))
        expect_identical(env$chat[-1L], c("Loading a...", "Removed a."))
    })
})

test_that("a request the browser dropped is settled by the next reply", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    shiny::testServer(loadApp(env), {
        session$setInputs("nav-chat_user_input" = "load both")
        session$setInputs("nav-chat_user_input" = "load a")
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[2L]], trackNames = list()))
        expect_match(env$chat[[3L]], "^Could not load a, b\\.")
        session$setInputs("nav-chat_user_input" = "which tracks")
        expect_match(env$chat[[4L]], "No tracks are loaded yet.$")
    })
})

test_that("two chats on one widget in a module report only their own loads", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    chat <- function(name) {
        fakeChat(list(go = list(actions = list(list(action = "loadTrack", name = name)))))
    }
    tracks <- data.frame(name = c("a", "b"), type = "bedgraph",
        url = c("https://x.org/a.bedgraph", "https://x.org/b.bedgraph"))
    app <- shiny::shinyApp(shiny::fluidPage(), function(input, output, session) {
        igvChatServer("one", igvId = "mod-igv", chat = chat("a"), tracks = tracks)
        igvChatServer("two", igvId = "mod-igv", chat = chat("b"), tracks = tracks)
    })
    shiny::testServer(app, {
        session$setInputs("one-chat_user_input" = "go")
        session$setInputs("two-chat_user_input" = "go")
        expect_length(unique(env$requests), 2L)
        for (id in env$requests) {
            session$setInputs("trackNamesReply.mod-igv" =
                list(requestId = id, trackNames = list("a", "b")))
        }
        expect_identical(env$chat[-(1:2)],
            c("Added a to the browser.", "Added b to the browser."))
    })
})

test_that("the result names the tracks whose reads are fetched later", {
    ok <- list(list(name = "r", type = "cram"), list(name = "v", type = "variant"))
    expect_identical(.loadResult(ok, character(0L)), paste0("Added r, v to the browser.\n",
        "Reads of r are fetched as you navigate, so a wrong address shows only then."))
})

test_that("the model does not see the load status", {
    state <- list(loaded_tracks = list(list(name = "a", type = "cram", loading = TRUE)))
    expect_match(.userMessage(state, "x"), '"loaded_tracks":[{"name":"a","type":"cram"}]', fixed = TRUE)
})

test_that("a GFF3 track goes through the real igvShiny loader", {
    sent <- list()
    session <- list(sendCustomMessage = function(type, message) {
        if (identical(type, "loadGFF3TrackFromURL")) {
            sent[[length(sent) + 1L]] <<- message
        }
    })
    .dispatchLoad("gff3", session, "igv", "g", "https://x.org/a.gff3.gz")
    .dispatchLoad("gff3", session, "igv", "g", "https://x.org/a.gff3")
    expect_identical(vapply(sent, `[[`, "", "indexURL"), c("https://x.org/a.gff3.gz.tbi", ""))
    # a plain file is read whole, so it is drawn at any zoom
    expect_identical(vapply(sent, `[[`, 0, "visibilityWindow"), c(1000000, -1))
})
