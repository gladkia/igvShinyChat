test_that("guard passes legal actions unchanged", {
    state <- stateA()
    actions <- list(
        list(action = "showGenomicRegion", region = "BRCA1"),
        list(action = "zoom", direction = "out", factor = 2),
        list(action = "pan", direction = "right", screens = 1),
        list(action = "loadTrack", name = "normal.bam"),
        list(action = "removeTracksByName", trackNames = list("coverage_A")),
        list(action = "removeUserAddedTracks"),
        list(action = "clarify", message = "which one?"),
        list(action = "unsupported", message = "not a browser request")
    )
    out <- .validateActions(actions, state, "do things")
    expect_identical(out, actions)
})

test_that("guard rejects an invented track name (prototype N16)", {
    state <- stateA()
    actions <- list(list(action = "loadTrack", name = "RNA-seq",
        url = "https://data.example.org/RNA-seq.bam"))
    out <- .validateActions(actions, state, "add the RNA-seq track")
    expect_identical(out[[1L]]$action, "clarify")
    expect_match(out[[1L]]$message, "RNA-seq")
})

test_that("guard rejects an invented name without any URL", {
    state <- stateA()
    out <- .validateActions(list(list(action = "loadTrack", name = "mystery")),
        state, "load mystery")
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("guard accepts a URL present verbatim in the user prompt", {
    state <- stateA()
    url <- "https://data.example.org/rnaseq.bw"
    actions <- list(list(action = "loadTrack", name = "coverage_C", url = url))
    prompt <- paste("load", url, "and call it coverage_C")
    out <- .validateActions(actions, state, prompt)
    expect_identical(out, actions)
})

test_that("guard rejects a URL that only almost matches the prompt", {
    state <- stateA()
    actions <- list(list(action = "loadTrack", name = "x",
        url = "https://data.example.org/rnaseq.bam"))
    prompt <- "load https://data.example.org/rnaseq.bw and call it x"
    out <- .validateActions(actions, state, prompt)
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("guard checks removal names against loaded tracks", {
    state <- stateA()
    ok <- list(list(action = "removeTracksByName",
        trackNames = list("coverage_A", "coverage_B")))
    expect_identical(.validateActions(ok, state, "drop both"), ok)
    bad <- list(list(action = "removeTracksByName", trackNames = list("normal.bam")))
    out <- .validateActions(bad, state, "remove normal.bam")
    expect_identical(out[[1L]]$action, "clarify")
    mixed <- list(list(action = "removeTracksByName",
        trackNames = list("coverage_A", "ghost")))
    out <- .validateActions(mixed, state, "remove them")
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("guard rejects unknown action names", {
    state <- stateA()
    out <- .validateActions(list(list(action = "setTrackOption",
        trackNames = list("tumor.bam"), option = "sortByTag", value = "NM")),
        state, "sort the reads by tag NM")
    expect_identical(out[[1L]]$action, "clarify")
    out <- .validateActions(list(list(action = "flyToTheMoon")), state, "fly")
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("guard checks value types per action", {
    state <- stateA()
    bad <- list(
        list(action = "zoom", direction = "out", factor = -2),
        list(action = "zoom", direction = "out", factor = "2"),
        list(action = "zoom", direction = "sideways", factor = 2),
        list(action = "pan", direction = "right", screens = 0),
        list(action = "pan", direction = "up", screens = 1),
        list(action = "showGenomicRegion", region = 42),
        list(action = "loadTrack", name = "normal.bam", url = 42),
        list(action = "removeTracksByName", trackNames = list())
    )
    out <- .validateActions(bad, state, "whatever")
    for (a in out) {
        expect_identical(a$action, "clarify")
    }
})

test_that("guard keeps good actions when a sibling is bad", {
    state <- stateA()
    actions <- list(
        list(action = "showGenomicRegion", region = "TP53"),
        list(action = "loadTrack", name = "not-there")
    )
    out <- .validateActions(actions, state, "go to TP53 and add not-there")
    expect_identical(out[[1L]], actions[[1L]])
    expect_identical(out[[2L]]$action, "clarify")
})

test_that("guard never throws on malformed input", {
    state <- stateA()
    expect_no_error(.validateActions(NULL, state, "x"))
    expect_no_error(.validateActions(list(), state, "x"))
    expect_no_error(.validateActions(list("not a list"), state, "x"))
    expect_no_error(.validateActions(list(list()), state, "x"))
    expect_no_error(.validateActions(list(list(action = "clarify")), state, NULL))
    out <- .validateActions(list(list(action = "clarify")), state, "x")
    expect_true(.isString(out[[1L]]$message))
})

test_that("guard accepts a single string trackNames and normalises it", {
    state <- stateA()
    out <- .validateActions(
        list(list(action = "removeTracksByName", trackNames = "coverage_B")),
        state, "remove the BedGraph coverage_B")
    expect_identical(out[[1L]]$trackNames, list("coverage_B"))
})
