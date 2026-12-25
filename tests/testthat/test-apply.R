# Capture igvShiny calls made through a mock session. The loaders send
# custom messages; recording them verifies exactly what would reach the
# widget, without a browser.

recordingSession <- function() {
    session <- shiny::MockShinySession$new()
    log <- new.env(parent = emptyenv())
    log$messages <- list()
    session$sendCustomMessage <- function(type, message) {
        log$messages <- c(log$messages, list(list(type = type, message = message)))
    }
    session$igvLog <- function() log$messages
    session
}

test_that("apply: showGenomicRegion reaches igvShiny with the right id", {
    calls <- list()
    local_mocked_bindings(
        showGenomicRegion = function(session, id, region) {
            calls <<- c(calls, list(list(id = id, region = region)))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    state <- list(locus = "chr1:100-200", loaded_tracks = list())
    note <- .applyActions(list(list(action = "showGenomicRegion", region = "BRCA1")),
        session, "igv", state)
    expect_identical(calls, list(list(id = "igv", region = "BRCA1")))
    expect_identical(note, "Showing BRCA1.")
})

test_that("apply: zoom and pan send the region R computed", {
    calls <- list()
    local_mocked_bindings(
        showGenomicRegion = function(session, id, region) {
            calls <<- c(calls, list(list(id = id, region = region)))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    state <- list(locus = "chr1:155,000,000-155,010,000", loaded_tracks = list())
    actions <- list(
        list(action = "zoom", direction = "out", factor = 2),
        list(action = "pan", direction = "right", screens = 1)
    )
    note <- .applyActions(actions, session, "igv", state)
    expect_identical(calls[[1L]]$region, "chr1:154995000-155015000")
    # pan operates on the zoomed window, threading the locus
    expect_identical(calls[[2L]]$region, "chr1:155015000-155035000")
    expect_match(note, "chr1:155015000-155035000")
})

test_that("apply: zoom without a window asks to navigate first", {
    local_mocked_bindings(
        showGenomicRegion = function(session, id, region) stop("must not be called"),
        .package = "igvShiny"
    )
    session <- recordingSession()
    state <- list(locus = "chr1", loaded_tracks = list())
    note <- .applyActions(list(list(action = "zoom", direction = "in", factor = 2)),
        session, "igv", state)
    expect_match(note, "chr:start-end")
})

test_that("apply: loadTrack by name dispatches to the BAM URL loader", {
    calls <- list()
    local_mocked_bindings(
        loadBamTrackFromURL = function(session, id, trackName, bamURL, indexURL, ...) {
            calls <<- c(calls, list(list(id = id, trackName = trackName,
                bamURL = bamURL, indexURL = indexURL)))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    state <- list(locus = "chr1:1-100", loaded_tracks = list())
    loaded <- shiny::reactiveVal(list())
    shiny::isolate({
        note <- .applyActions(list(list(action = "loadTrack", name = "normal.bam")),
            session, "igv", state, tracksA(), loaded)
        expect_identical(calls[[1L]]$trackName, "normal.bam")
        expect_identical(calls[[1L]]$bamURL, "https://data.example.org/normal.bam")
        expect_identical(calls[[1L]]$indexURL, "https://data.example.org/normal.bam.bai")
        expect_identical(note, "Loading normal.bam...")
        expect_identical(.trackNames(loaded()), "normal.bam")
    })
})

test_that("apply: bedgraph and explicit-URL loads use the right loaders", {
    bgCalls <- list()
    local_mocked_bindings(
        loadBedGraphTrackFromURL = function(session, id, trackName, url, ...) {
            bgCalls <<- c(bgCalls, list(list(trackName = trackName, url = url)))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    tracks <- data.frame(name = "cov", type = "bedgraph",
        url = "https://x.org/cov.bedgraph", stringsAsFactors = FALSE)
    state <- list(locus = NULL, loaded_tracks = list())
    .applyActions(list(list(action = "loadTrack", name = "cov")),
        session, "igv", state, tracks)
    expect_identical(bgCalls[[1L]]$url, "https://x.org/cov.bedgraph")
    note <- .applyActions(
        list(list(action = "loadTrack", name = "coverage_C", url = "https://x.org/r.bw")),
        session, "igv", state, tracks)
    expect_identical(bgCalls[[2L]]$trackName, "coverage_C")
    expect_identical(note, "Loading coverage_C...")
})

test_that("apply: types without a URL loader become unsupported", {
    session <- recordingSession()
    state <- list(locus = NULL, loaded_tracks = list())
    note <- .applyActions(list(list(action = "loadTrack", name = "genes.bed")),
        session, "igv", state, tracksA())
    expect_match(note, "cannot be loaded from a URL")
})

test_that("apply: a VCF loads by url, with an index only when gzipped", {
    sent <- list()
    local_mocked_bindings(
        loadTrack = function(session, id, track, ...) {
            sent <<- c(sent, list(track))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    state <- list(locus = NULL, loaded_tracks = list())
    note <- .applyActions(list(
        list(action = "loadTrack", name = "variants.vcf"),
        list(action = "loadTrack", name = "v2", url = "https://x.org/b.vcf.gz")),
        session, "igv", state, tracksA())
    expect_match(note, "Loading variants.vcf...", fixed = TRUE)
    expect_identical(sent[[1L]]$type, "variant")
    expect_false(sent[[1L]]$indexed)
    expect_identical(sent[[2L]]$indexURL, "https://x.org/b.vcf.gz.tbi")
})

test_that("apply: removals call igvShiny and update the loaded list", {
    calls <- list()
    local_mocked_bindings(
        removeTracksByName = function(session, id, trackNames) {
            calls <<- c(calls, list(list(id = id, trackNames = trackNames)))
        },
        removeUserAddedTracks = function(session, id) {
            calls <<- c(calls, list(list(id = id, all = TRUE)))
        },
        .package = "igvShiny"
    )
    session <- recordingSession()
    loaded <- shiny::reactiveVal(list(
        list(name = "coverage_A", type = "bedgraph"),
        list(name = "coverage_B", type = "bedgraph")
    ))
    state <- list(locus = NULL, loaded_tracks = shiny::isolate(loaded()))
    shiny::isolate({
        note <- .applyActions(
            list(list(action = "removeTracksByName", trackNames = list("coverage_A"))),
            session, "igv", state, NULL, loaded)
        expect_identical(calls[[1L]]$trackNames, "coverage_A")
        expect_identical(.trackNames(loaded()), "coverage_B")
        expect_identical(note, "Removed coverage_A.")
        state$loaded_tracks <- loaded()
        .applyActions(list(list(action = "removeUserAddedTracks")),
            session, "igv", state, NULL, loaded)
        expect_true(isTRUE(calls[[2L]]$all))
        expect_length(loaded(), 0L)
    })
})

test_that("apply: clarify and unsupported return their messages verbatim", {
    session <- recordingSession()
    state <- list(locus = NULL, loaded_tracks = list())
    note <- .applyActions(list(
        list(action = "clarify", message = "Which sample?"),
        list(action = "unsupported", message = "Not a browser request.")
    ), session, "igv", state)
    expect_identical(note, "Which sample?\nNot a browser request.")
    expect_length(session$igvLog(), 0L)
})
