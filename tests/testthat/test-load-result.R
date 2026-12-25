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
        session$setInputs("nav-chat_user_input" = "load a")
        expect_length(unique(env$requests), 2L)
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[1L]], trackNames = list()))
        session$setInputs("trackNamesReply.igv" =
            list(requestId = env$requests[[2L]], trackNames = list("a")))
        expect_match(env$chat[[5L]], "^Added a to the browser\\.\nReads are fetched")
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
