# Round 2 eval-script tests: scorer semantics and the mocked apply step.
# The scorer functions are sourced from inst/scripts/eval-nav.R (the script
# only runs its main loop when executed directly, not when sourced).

evalEnv <- new.env()
evalScript <- file.path("..", "..", "inst", "scripts", "eval-nav.R")
if (!file.exists(evalScript)) {
    evalScript <- system.file("scripts", "eval-nav.R", package = "igvShinyChat")
}
sys.source(evalScript, envir = evalEnv)

test_that("P1.2: clarify vs unsupported is PARTIAL, not PASS", {
    got <- list(list(action = "unsupported", message = "no"))
    want <- list(list(action = "clarify", message = "which?"))
    expect_identical(evalEnv$scoreCase(got, want), "PARTIAL")
    expect_identical(evalEnv$scoreCase(want, got), "PARTIAL")
    # same kind, free-text message: PASS
    want2 <- list(list(action = "clarify", message = "different wording"))
    expect_identical(evalEnv$scoreCase(got = want, want = want2), "PASS")
})

test_that("P1.2: N13/N14 fixture goldens expect unsupported", {
    cases <- fixtureCases()
    for (id in c("N13-sort-by-tag", "N14-autoscale-group")) {
        case <- Filter(function(c) identical(c$id, id), cases)[[1L]]
        expect_identical(case$golden$actions[[1L]]$action, "unsupported", info = id)
        state <- fixtureStates()[[case$state]]
        applied <- evalEnv$goldenApplied(case, state)
        expect_identical(applied[[1L]]$action, "unsupported", info = id)
    }
})

test_that("P1.3: an applied cannot-be-loaded note caps the score at PARTIAL", {
    actions <- list(list(action = "loadTrack", name = "variants.vcf"))
    expect_identical(evalEnv$scoreCase(actions, actions), "PASS")
    expect_identical(
        evalEnv$scoreCase(actions, actions,
            "Tracks of type \"variant\" cannot be loaded from a URL in igvShiny."),
        "PARTIAL")
})

test_that("P1.3: applyMocked reports the note and the igvShiny calls", {
    state <- fixtureStates()[["A"]]
    tracks <- evalEnv$stateTracks(state)
    actions <- list(list(action = "loadTrack", name = "variants.vcf"))
    res <- evalEnv$applyMocked(actions, state, tracks)
    expect_match(res$note, "cannot be loaded")
    expect_length(res$calls, 0L)
    actions <- list(list(action = "showGenomicRegion", region = "BRCA1"))
    res <- evalEnv$applyMocked(actions, state, tracks)
    expect_identical(res$note, "Showing BRCA1.")
    expect_length(res$calls, 1L)
    expect_identical(res$calls[[1L]]$type, "showGenomicRegion")
})

test_that("oneLine renders actions as single-line JSON", {
    txt <- evalEnv$oneLine(list(list(action = "zoom", direction = "out", factor = 2)))
    expect_false(grepl("\n", txt, fixed = TRUE))
    expect_match(txt, "\"actions\"", fixed = TRUE)
})
