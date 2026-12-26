test_that("currentLocus reads the plain event name", {
    session <- shiny::MockShinySession$new()
    session$setInputs("currentGenomicRegion.igv" = "chr1:100-200")
    shiny::isolate({
        out <- .currentLocus(session$input, "igv", session)
        expect_identical(out, "chr1:100-200")
    })
})

test_that("currentLocus reads the module-scoped event name", {
    session <- shiny::MockShinySession$new()
    scoped <- session$makeScope("mod")
    # The JS emits both names at root level; the module-scoped one is
    # ns + "currentGenomicRegion." + bare id.
    session$setInputs("mod-currentGenomicRegion.igv" = "chr2:300-400")
    shiny::isolate({
        out <- .currentLocus(scoped$input, scoped$ns("igv"), scoped)
        expect_identical(out, "chr2:300-400")
    })
})

test_that("currentLocus returns NULL before any event", {
    session <- shiny::MockShinySession$new()
    shiny::isolate({
        expect_null(.currentLocus(session$input, "igv", session))
    })
})

test_that("currentLocus prefers the exact widget id over another widget", {
    session <- shiny::MockShinySession$new()
    session$setInputs("currentGenomicRegion.other" = "chr9:1-2")
    session$setInputs("currentGenomicRegion.igv" = "chr1:100-200")
    shiny::isolate({
        expect_identical(.currentLocus(session$input, "igv", session), "chr1:100-200")
    })
})

test_that("the chat asks for the window when its own widget is ready", {
    asked <- character(0L)
    local_mocked_bindings(getGenomicRegion = function(session, id, ...) asked <<- c(asked, id),
        .package = "igvShiny")
    app <- shiny::shinyApp(shiny::fluidPage(), function(input, output, session) {
        igvChatServer("nav", igvId = "mod-igv", chat = fakeChat(list()))
    })
    shiny::testServer(app, {
        session$setInputs(igvReady = "other")
        expect_length(asked, 0L)
        session$setInputs(igvReady = "mod-igv")
        expect_identical(asked, "mod-igv")
    })
})
