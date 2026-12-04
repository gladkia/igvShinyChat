# Round 2 guard tests: URL token equality, load-by-name normalisation,
# zoom/pan range clamps. Each of these failed before the corresponding fix
# (evidence: .hermes/r2-fail-before.log).

test_that("P1.1: a URL that is only a substring of a prompt token is rejected", {
    state <- stateA()
    prompt <- "load https://data.example.org/rnaseq.bw and call it coverage_C"
    invented <- list(list(action = "loadTrack", name = "coverage_C",
        url = "https://data.example.org/rnaseq"))
    out <- .validateActions(invented, state, prompt)
    expect_identical(out[[1L]]$action, "clarify")
    # prefix of the host is equally fabricated
    invented <- list(list(action = "loadTrack", name = "x",
        url = "https://data.example.org"))
    out <- .validateActions(invented, state, prompt)
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("P1.1: a URL token with trailing punctuation is accepted", {
    state <- stateA()
    url <- "https://data.example.org/rnaseq.bw"
    actions <- list(list(action = "loadTrack", name = "coverage_C", url = url))
    for (punct in c(".", ",", ";", ":", ")", "]", ">", "\"", "'")) {
        prompt <- paste0("load ", url, punct, " please")
        out <- .validateActions(actions, state, prompt)
        expect_identical(out[[1L]]$action, "loadTrack", info = punct)
    }
    # quoted and bracketed whole tokens
    out <- .validateActions(actions, state, paste0("load \"", url, "\" now"))
    expect_identical(out[[1L]]$action, "loadTrack")
    out <- .validateActions(actions, state, paste0("load (", url, ") now"))
    expect_identical(out[[1L]]$action, "loadTrack")
})

test_that("P1.1: exact token still passes (existing behaviour kept)", {
    state <- stateA()
    url <- "https://data.example.org/rnaseq.bw"
    actions <- list(list(action = "loadTrack", name = "coverage_C", url = url))
    out <- .validateActions(actions, state, paste("load", url, "and call it coverage_C"))
    expect_identical(out, actions)
})

test_that("normalise: catalogue name + its own listed url becomes load-by-name", {
    state <- stateA()
    actions <- list(list(action = "loadTrack", name = "normal.bam",
        url = "https://data.example.org/normal.bam"))
    out <- .validateActions(actions, state, "add a track for the normal sample")
    expect_identical(out, list(list(action = "loadTrack", name = "normal.bam")))
})

test_that("normalise: catalogue name + a DIFFERENT url is clarified", {
    state <- stateA()
    actions <- list(list(action = "loadTrack", name = "normal.bam",
        url = "https://elsewhere.example.org/other.bam"))
    out <- .validateActions(actions, state,
        "load https://elsewhere.example.org/other.bam as normal.bam")
    expect_identical(out[[1L]]$action, "clarify")
})

test_that("P2.2: zoom factor outside [1.01, 1000] is clarified", {
    state <- stateA()
    for (f in c(1, 0.5, 1000.1, 1e300)) {
        out <- .validateActions(
            list(list(action = "zoom", direction = "out", factor = f)),
            state, "zoom")
        expect_identical(out[[1L]]$action, "clarify", info = as.character(f))
    }
    for (f in c(1.01, 2, 1000)) {
        out <- .validateActions(
            list(list(action = "zoom", direction = "in", factor = f)),
            state, "zoom")
        expect_identical(out[[1L]]$action, "zoom", info = as.character(f))
    }
})

test_that("P2.2: pan screens outside (0, 100] is clarified", {
    state <- stateA()
    for (s in c(0, -1, 100.5, 1e300)) {
        out <- .validateActions(
            list(list(action = "pan", direction = "right", screens = s)),
            state, "pan")
        expect_identical(out[[1L]]$action, "clarify", info = as.character(s))
    }
    for (s in c(0.5, 1, 100)) {
        out <- .validateActions(
            list(list(action = "pan", direction = "left", screens = s)),
            state, "pan")
        expect_identical(out[[1L]]$action, "pan", info = as.character(s))
    }
})

test_that("URL guard accepts a URL followed by ? or ! and one quoted in backticks", {
    url <- "https://data.example.org/file.bw"
    expect_true(.urlInPrompt(url, paste0("can you load ", url, "?")))
    expect_true(.urlInPrompt(url, paste0("load ", url, "!")))
    expect_true(.urlInPrompt(url, paste0("load `", url, "` please")))
    expect_false(.urlInPrompt("https://data.example.org/file", paste0("load `", url, "`")))
})
