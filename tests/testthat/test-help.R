# The help action: the model picks the topic, R builds the answer from the
# real state. Unknown topics normalise to "actions"; the model never writes
# the reply text, so it cannot invent tracks.

test_that("help tracks reply lists the real available and loaded tracks", {
    state <- stateA()
    note <- .helpReply("tracks", state)
    expect_match(note, "normal.bam (alignment)", fixed = TRUE)
    expect_match(note, "variants.vcf (variant)", fixed = TRUE)
    expect_match(note, "genes.bed (annotation)", fixed = TRUE)
    expect_match(note, "tumor.bam (alignment)", fixed = TRUE)
    expect_match(note, "coverage_A (bedgraph)", fixed = TRUE)
    expect_match(note, "coverage_B (bedgraph)", fixed = TRUE)
    # a track the state does not contain must not appear
    expect_false(grepl("RNA-seq", note, fixed = TRUE))
})

test_that("help tracks with an empty catalogue says so, not invents", {
    state <- list(genome = "hg38", locus = NULL,
        loaded_tracks = list(), available_tracks = list())
    note <- .helpReply("tracks", state)
    expect_match(note, "No tracks are available", fixed = TRUE)
    expect_match(note, "No tracks are loaded yet.", fixed = TRUE)
    state$available_tracks <- NULL
    state$loaded_tracks <- NULL
    expect_no_error(.helpReply("tracks", state))
})

test_that("help actions reply describes the capabilities in plain words", {
    note <- .helpReply("actions", stateA())
    for (word in c("navigate", "zoom", "pan", "load", "remove")) {
        expect_match(note, word, fixed = TRUE)
    }
    # the reply does not depend on the state's tracks
    expect_identical(note, .helpReply("actions", list()))
})

test_that("validator normalises unknown or missing help topics to actions", {
    state <- stateA()
    for (topic in list(NULL, "samples", "TRACKS", 42, list("tracks"))) {
        out <- .validateActions(list(list(action = "help", topic = topic)),
            state, "what can you do?")
        expect_identical(out[[1L]], list(action = "help", topic = "actions"))
    }
    out <- .validateActions(list(list(action = "help", topic = "tracks")),
        state, "which samples can I load?")
    expect_identical(out[[1L]], list(action = "help", topic = "tracks"))
    # extra model fields are dropped: the reply text is R's, not the model's
    out <- .validateActions(list(list(action = "help", topic = "tracks",
        message = "You can load RNA-seq!")), state, "which samples?")
    expect_identical(out[[1L]], list(action = "help", topic = "tracks"))
})

test_that("apply: help makes no igvShiny call and returns the R-built reply", {
    session <- shiny::MockShinySession$new()
    state <- stateA()
    note <- .applyActions(list(list(action = "help", topic = "tracks")),
        session, "igv", state, tracksA())
    expect_identical(note, .helpReply("tracks", state))
    note <- .applyActions(list(list(action = "help", topic = "actions")),
        session, "igv", state, tracksA())
    expect_identical(note, .helpReply("actions", state))
})

test_that("apply: help tracks reflects loads made earlier in the same turn", {
    local_mocked_bindings(
        loadBamTrackFromURL = function(session, id, ...) invisible(NULL),
        .package = "igvShiny"
    )
    session <- shiny::MockShinySession$new()
    state <- stateA()
    state$loaded_tracks <- list()
    note <- .applyActions(list(
        list(action = "loadTrack", name = "normal.bam"),
        list(action = "help", topic = "tracks")
    ), session, "igv", state, tracksA())
    expect_match(note, "Currently loaded: normal.bam (alignment).", fixed = TRUE)
})

test_that("system prompt and structured type carry the help action", {
    prompt <- .systemPrompt()
    expect_match(prompt, "\"action\":\"help\"", fixed = TRUE)
    expect_match(prompt, "topic", fixed = TRUE)
    expect_match(prompt, "help, not unsupported", fixed = TRUE)
    type <- .actionsType()
    itemType <- type@properties$actions@items
    expect_true("help" %in% itemType@properties$action@values)
    expect_true("topic" %in% names(itemType@properties))
    expect_identical(itemType@properties$topic@values, c("tracks", "actions"))
})

test_that("server: help questions are answered from the state, not refused", {
    env <- new.env()
    mockIgv(env)
    captureChat(env)
    chat <- fakeChat(list(
        "which samples can I load?" = list(actions = list(
            list(action = "help", topic = "tracks"))),
        "what can you do?" = list(actions = list(
            list(action = "help", topic = "actions")))
    ))
    app <- shiny::shinyApp(
        ui = shiny::fluidPage(),
        server = function(input, output, session) {
            igvChatServer("nav", igvId = "igv", chat = chat,
                tracks = tracksA(), genome = "hg38")
        }
    )
    shiny::testServer(app, {
        session$setInputs("nav-chat_user_input" = "which samples can I load?")
        session$setInputs("nav-chat_user_input" = "what can you do?")
    })
    expect_length(env$calls, 0L)
    expect_length(env$chat, 2L)
    expect_match(env$chat[[1L]], "normal.bam (alignment)", fixed = TRUE)
    expect_match(env$chat[[2L]], "zoom", fixed = TRUE)
    expect_false(grepl("unsupported", env$chat[[1L]], fixed = TRUE))
})
