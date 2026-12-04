# Pending actions after a jump by name: the zoom/pan tail waits for the
# locus event igv.js reports, expires after 10 s, and is cancelled by a new
# user message. shiny::testServer with the fake chat; igvShiny mocked; chat
# replies captured with captureChat (helper-fake-chat.R).

pendingChat <- function() {
    fakeChat(list(
        "go to TP53, zoom out 3x" = list(actions = list(
            list(action = "showGenomicRegion", region = "TP53"),
            list(action = "zoom", direction = "out", factor = 3))),
        "zoom in 2x" = list(actions = list(
            list(action = "zoom", direction = "in", factor = 2))),
        "go to BRCA1" = list(actions = list(
            list(action = "showGenomicRegion", region = "BRCA1")))
    ))
}

test_that("jump by name + zoom: only the jump runs until the locus event", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = pendingChat())
        }
    )
    shiny::testServer(app, {
        session$setInputs("currentGenomicRegion.igv" = "chr1:155,000,000-155,010,000")
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        # Only the jump: the zoom must wait for the browser's locus event.
        expect_length(env$calls, 1L)
        expect_identical(env$calls[[1L]]$fn, "showGenomicRegion")
        expect_identical(env$calls[[1L]]$region, "TP53")
        expect_match(env$chat[[1L]], "Showing TP53", fixed = TRUE)
        expect_match(env$chat[[1L]], "once the browser reports", fixed = TRUE)
        # The gene symbol itself is not a window: keep waiting.
        session$setInputs("currentGenomicRegion.igv" = "TP53")
        expect_length(env$calls, 1L)
        # igv.js reports the coordinates: the pending zoom runs on them.
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,668,402-7,687,550")
        expect_length(env$calls, 2L)
        expect_identical(env$calls[[2L]]$fn, "showGenomicRegion")
        expect_identical(env$calls[[2L]]$region, "chr17:7649254-7706698")
        expect_match(env$chat[[2L]], "Showing chr17:7649254-7706698.", fixed = TRUE)
        # A later locus event must not re-run the (already consumed) zoom.
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,600,000-7,700,000")
        expect_length(env$calls, 2L)
    })
})

test_that("pending actions expire after 10 seconds and the chat says so", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = pendingChat())
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        expect_length(env$calls, 1L)
        session$elapse(9999)
        # not yet expired: the locus event still completes the zoom
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,668,402-7,687,550")
        expect_length(env$calls, 2L)
        expect_identical(env$calls[[2L]]$region, "chr17:7649254-7706698")
    })
    # fresh session: let the deadline pass with no locus event
    env2 <- new.env()
    mockIgv(env2)
    captureChat(env2)
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        expect_length(env2$calls, 1L)
        session$elapse(10000)
        expect_length(env2$chat, 2L)
        expect_match(env2$chat[[2L]], "did not report the new region", fixed = TRUE)
        expect_match(env2$chat[[2L]], "dropped the pending follow-up", fixed = TRUE)
        # A late locus event must not resurrect the expired zoom.
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,668,402-7,687,550")
        expect_length(env2$calls, 1L)
    })
})

test_that("a new user message cancels pending actions and says so", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = pendingChat())
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        expect_length(env$calls, 1L)
        session$setInputs("nav-chat_user_input" = "go to BRCA1")
        # the cancel note, then the new request's reply
        expect_match(env$chat[[2L]], "dropped the pending follow-up", fixed = TRUE)
        expect_match(env$chat[[3L]], "Showing BRCA1.", fixed = TRUE)
        expect_length(env$calls, 2L)
        expect_identical(env$calls[[2L]]$region, "BRCA1")
        # The cancelled zoom must not run on the next locus event.
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,668,402-7,687,550")
        expect_length(env$calls, 2L)
    })
})

test_that("jump to explicit coordinates keeps synchronous threading", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    chat <- fakeChat(list("go to chr7:55019017-55211628, zoom in 2x" = list(actions = list(
        list(action = "showGenomicRegion", region = "chr7:55019017-55211628"),
        list(action = "zoom", direction = "in", factor = 2)))))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat)
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to chr7:55019017-55211628, zoom in 2x")
        # both calls happen at once, no waiting for a locus event
        expect_length(env$calls, 2L)
        expect_identical(env$calls[[1L]]$region, "chr7:55019017-55211628")
        expect_identical(env$calls[[2L]]$region, "chr7:55067170-55163476")
        expect_false(grepl("once the browser reports", env$chat[[1L]], fixed = TRUE))
    })
})

test_that("module: pending zoom reads the module-scoped locus event", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    mod <- function(id) {
        shiny::moduleServer(id, function(input, output, session) {
            igvChatServer("nav", igvId = session$ns("igv"), chat = pendingChat())
        })
    }
    shiny::testServer(mod, {
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        expect_length(env$calls, 1L)
        expect_identical(env$calls[[1L]]$region, "TP53")
        session$setInputs("currentGenomicRegion.igv" = "chr17:7,668,402-7,687,550")
        expect_length(env$calls, 2L)
        expect_identical(env$calls[[2L]]$region, "chr17:7649254-7706698")
        expect_true(endsWith(env$calls[[2L]]$id, "-igv"))
    })
})

test_that("zoom after a jump to the gene already shown needs no locus event", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    chat <- fakeChat(list(
        "go to TP53" = list(actions = list(
            list(action = "showGenomicRegion", region = "TP53"))),
        "go to TP53, zoom out 3x" = list(actions = list(
            list(action = "showGenomicRegion", region = "TP53"),
            list(action = "zoom", direction = "out", factor = 3)))))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat)
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to TP53")
        session$setInputs("currentGenomicRegion.igv" = "chr17:7668402-7687550")
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        # igvShiny stays silent: the locus did not change
        expect_length(env$calls, 3L)
        expect_identical(env$calls[[3L]]$region, "chr17:7649254-7706698")
    })
})

test_that("an error in the follow-up is reported, not raised", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    env$fail <- FALSE
    testthat::local_mocked_bindings(
        .applyActions = function(...) if (env$fail) stop("boom") else "ok",
        .package = "igvShinyChat")
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = pendingChat())
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "go to TP53, zoom out 3x")
        env$fail <- TRUE
        session$setInputs("currentGenomicRegion.igv" = "chr17:7668402-7687550")
        expect_match(env$chat[[2L]], "follow-up: boom", fixed = TRUE)
    })
})
