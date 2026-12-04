test_that("every fixture case survives parse -> validate -> apply-planning", {
    cases <- fixtureCases()
    states <- fixtureStates()
    chat <- goldenChat()
    expect_length(cases, 21L)
    for (case in cases) {
        state <- states[[case$state]]
        msg <- .userMessage(state, case$prompt)
        raw <- chat$chat_structured(msg, type = .actionsType(), convert = FALSE)
        actions <- .parseActions(raw)
        actions <- .validateActions(actions, state, case$prompt)
        # Plan what would be applied, including the pending path: a zoom/pan
        # after a jump by name is resolved against the simulated locus event.
        parts <- .splitPending(actions)
        applied <- .planActions(parts$now, state)
        if (length(parts$pending) > 0L) {
            pendingState <- state
            pendingState$locus <- case$locus_after_jump
            applied <- c(applied, .planActions(parts$pending, pendingState))
        }
        expect_identical(applied, expectedApplied(case, states),
            info = case$id)
        # For the math cases the v1 golden holds the region the prototype
        # measured (or the region computed from locus_after_jump for the
        # pending case): R's arithmetic must reproduce it exactly.
        if (!is.null(case$golden_v2)) {
            goldenRegions <- vapply(case$golden$actions, function(a) a$region, character(1L))
            gotRegions <- vapply(applied, function(a) a$region, character(1L))
            expect_identical(gotRegions, goldenRegions, info = case$id)
        }
    }
})

test_that("N19 jump-by-name + zoom defers the zoom until the locus event", {
    states <- fixtureStates()
    case <- Filter(function(c) identical(c$id, "N19-jump-name-zoom"),
        fixtureCases())[[1L]]
    actions <- .validateActions(.parseActions(case$golden_v2), states[[case$state]],
        case$prompt)
    parts <- .splitPending(actions)
    # only the jump runs now; the zoom waits for the locus event
    expect_identical(parts$now, list(list(action = "showGenomicRegion", region = "TP53")))
    expect_length(parts$pending, 1L)
    expect_identical(parts$pending[[1L]]$action, "zoom")
    expect_identical(parts$pending[[1L]]$direction, "out")
    expect_equal(parts$pending[[1L]]$factor, 3)
    # against the starting locus (chr1, no window) the zoom cannot be
    # computed; against the simulated locus event it can
    noWindow <- states[[case$state]]
    noWindow$locus <- "chr1"
    expect_identical(.planActions(parts$pending, noWindow)[[1L]]$action, "clarify")
    pendingState <- states[[case$state]]
    pendingState$locus <- case$locus_after_jump
    expect_identical(.planActions(parts$pending, pendingState),
        list(list(action = "showGenomicRegion", region = "chr17:7649254-7706698")))
})

test_that("N20/N21 help actions survive the pipeline with the right topic", {
    states <- fixtureStates()
    for (id in c("N20-help-tracks", "N21-help-actions")) {
        case <- Filter(function(c) identical(c$id, id), fixtureCases())[[1L]]
        actions <- .validateActions(.parseActions(case$golden), states[[case$state]],
            case$prompt)
        applied <- .planActions(actions, states[[case$state]])
        expect_identical(applied, expectedApplied(case, states), info = id)
        expect_identical(applied[[1L]]$action, "help", info = id)
    }
})

test_that("N16 hallucination bait is rewritten to clarify by the guard", {
    states <- fixtureStates()
    # The 7B model's actual hallucinated reply from the prototype.
    hallucinated <- list(actions = list(list(action = "loadTrack",
        name = "RNA-seq", url = "https://data.example.org/RNA-seq.bam")))
    actions <- .validateActions(.parseActions(hallucinated), states[["A"]],
        "add the RNA-seq track")
    expect_identical(actions[[1L]]$action, "clarify")
})

test_that("guard fires on a fabricated URL even for a plausible name", {
    states <- fixtureStates()
    fabricated <- list(actions = list(list(action = "loadTrack",
        name = "coverage_C", url = "https://data.example.org/made-up.bw")))
    actions <- .validateActions(.parseActions(fabricated), states[["A"]],
        "load the coverage")
    expect_identical(actions[[1L]]$action, "clarify")
})

test_that("N09 explicit URL from the prompt passes the guard", {
    states <- fixtureStates()
    url <- "https://data.example.org/rnaseq.bw"
    reply <- list(actions = list(list(action = "loadTrack",
        name = "coverage_C", url = url)))
    prompt <- paste("load", url, "and call it coverage_C")
    actions <- .validateActions(.parseActions(reply), states[["A"]], prompt)
    expect_identical(actions[[1L]]$url, url)
})
