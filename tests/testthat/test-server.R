# testServer() integration: plain server and inside a module. igvShiny's
# exported functions are mocked with local_mocked_bindings (helper mockIgv);
# the fake chat answers with golden actions. No network, no model, no browser.

test_that("plain server: a user message produces the expected igvShiny call", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list("go to BRCA1" = list(actions = list(
        list(action = "showGenomicRegion", region = "BRCA1")))))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat)
        }
    )
    shiny::testServer(app, {
        session$setInputs("currentGenomicRegion.igv" = "chr1:155,000,000-155,010,000")
        session$setInputs("nav-chat_user_input" = "go to BRCA1")
    })
    expect_length(env$calls, 1L)
    expect_identical(env$calls[[1L]]$fn, "showGenomicRegion")
    expect_identical(env$calls[[1L]]$id, "igv")
    expect_identical(env$calls[[1L]]$region, "BRCA1")
})

test_that("plain server: zoom uses the locus from the currentGenomicRegion input", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list("zoom out 2x" = list(actions = list(
        list(action = "zoom", direction = "out", factor = 2)))))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat)
        }
    )
    shiny::testServer(app, {
        session$setInputs("currentGenomicRegion.igv" = "chr1:155,000,000-155,010,000")
        session$setInputs("nav-chat_user_input" = "zoom out 2x")
    })
    expect_identical(env$calls[[1L]]$region, "chr1:154995000-155015000")
})

test_that("plain server: hallucinated track is clarified, nothing is loaded", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list("add the RNA-seq track" = list(actions = list(
        list(action = "loadTrack", name = "RNA-seq",
            url = "https://data.example.org/RNA-seq.bam")))))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat, tracks = tracksA())
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "add the RNA-seq track")
    })
    expect_length(env$calls, 0L)
})

test_that("module: chat and igv inside one moduleServer, namespaced igvId", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list(
        "go to TP53 and add the variants" = list(actions = list(
            list(action = "showGenomicRegion", region = "TP53"),
            list(action = "loadTrack", name = "normal.bam"))),
        "zoom in 2x" = list(actions = list(
            list(action = "zoom", direction = "in", factor = 2)))
    ))
    mod <- function(id) {
        shiny::moduleServer(id, function(input, output, session) {
            igvChatServer("nav", igvId = session$ns("igv"), chat = chat,
                tracks = tracksA())
        })
    }
    shiny::testServer(mod, {
        # The JS emits ns + "currentGenomicRegion." + bare-id; Shiny strips
        # the ns before the module's input sees it. setInputs on the module
        # scope re-adds the ns, mirroring the real event.
        session$setInputs("currentGenomicRegion.igv" = "chr7:55,019,017-55,211,628")
        session$setInputs("nav-chat_user_input" = "go to TP53 and add the variants")
        # The browser would now report the new locus; mirror that event.
        session$setInputs("currentGenomicRegion.igv" = "TP53")
        session$setInputs("nav-chat_user_input" = "zoom in 2x")
    })
    expect_length(env$calls, 2L)
    expect_identical(env$calls[[1L]]$fn, "showGenomicRegion")
    expect_identical(env$calls[[1L]]$region, "TP53")
    expect_identical(env$calls[[2L]]$fn, "loadBamTrackFromURL")
    # igvId stays namespaced: loaders address the HTML element id
    expect_true(all(vapply(env$calls, function(cl) endsWith(cl$id, "-igv"), logical(1L))))
    # After showGenomicRegion TP53 the locus is a gene symbol, so the zoom
    # that follows has no window and must not produce a third igv call.
})

test_that("module: zoom reads the module-scoped locus event", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list("zoom out 2x" = list(actions = list(
        list(action = "zoom", direction = "out", factor = 2)))))
    mod <- function(id) {
        shiny::moduleServer(id, function(input, output, session) {
            igvChatServer("nav", igvId = session$ns("igv"), chat = chat)
        })
    }
    shiny::testServer(mod, {
        session$setInputs("currentGenomicRegion.igv" = "chr1:155,000,000-155,010,000")
        session$setInputs("nav-chat_user_input" = "zoom out 2x")
    })
    expect_length(env$calls, 1L)
    expect_identical(env$calls[[1L]]$region, "chr1:154995000-155015000")
})

test_that("module: loaded tracks accumulate and removals see them", {
    env <- new.env()
    mockIgv(env)
    chat <- fakeChat(list(
        "add a track for the normal sample" = list(actions = list(
            list(action = "loadTrack", name = "normal.bam"))),
        "remove normal.bam" = list(actions = list(
            list(action = "removeTracksByName", trackNames = list("normal.bam"))))
    ))
    mod <- function(id) {
        shiny::moduleServer(id, function(input, output, session) {
            igvChatServer("nav", igvId = session$ns("igv"), chat = chat,
                tracks = tracksA())
        })
    }
    shiny::testServer(mod, {
        session$setInputs("nav-chat_user_input" = "add a track for the normal sample")
        session$setInputs("nav-chat_user_input" = "remove normal.bam")
    })
    expect_length(env$calls, 2L)
    expect_identical(env$calls[[1L]]$fn, "loadBamTrackFromURL")
    expect_identical(env$calls[[2L]]$fn, "removeTracksByName")
    expect_identical(env$calls[[2L]]$trackNames, "normal.bam")
})
