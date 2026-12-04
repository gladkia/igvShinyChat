test_that("every fixture case survives parse -> validate -> apply-planning", {
    cases <- fixtureCases()
    states <- fixtureStates()
    chat <- goldenChat()
    expect_length(cases, 18L)
    for (case in cases) {
        state <- states[[case$state]]
        msg <- .userMessage(state, case$prompt)
        raw <- chat$chat_structured(msg, type = .actionsType(), convert = FALSE)
        actions <- .parseActions(raw)
        actions <- .validateActions(actions, state, case$prompt)
        # Plan what would be applied: zoom/pan become the region R computes.
        applied <- .planActions(actions, state)
        expect_identical(applied, expectedApplied(case, states),
            info = case$id)
        # For the math cases the v1 golden holds the region the prototype
        # measured: R's arithmetic must reproduce it exactly.
        if (!is.null(case$golden_v2)) {
            goldenRegions <- vapply(case$golden$actions, function(a) a$region, character(1L))
            gotRegions <- vapply(applied, function(a) a$region, character(1L))
            expect_identical(gotRegions, goldenRegions, info = case$id)
        }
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
