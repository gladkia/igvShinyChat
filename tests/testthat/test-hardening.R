test_that("region: free text and markup become clarify", {
    for (bad in c("<script>alert(1)</script> ; drop", "go to the place", "a b",
        "drop everything:5-9", "chr1:", "chr1:0", "chr1:,", "chr1:9-5", "chr1:1-2-3",
        "chr7:55019017,55211628")) {
        out <- .validateRegion(list(action = "showGenomicRegion", region = bad))
        expect_identical(out[["action"]], "clarify")
    }
})

test_that("region: symbols, chromosomes and loci pass, loci are normalised", {
    for (ok in c("BRCA1", "HLA-A", "chr7", "chrUn_gl000220", "all",
        "chr7:55249071", "chr7:5-9")) {
        a <- list(action = "showGenomicRegion", region = ok)
        expect_identical(.validateRegion(a), a)
    }
    out <- .validateRegion(list(action = "showGenomicRegion",
        region = "chr7:55,019,017-55,211,628"))
    expect_identical(out[["region"]], "chr7:55019017-55211628")
    out <- .validateRegion(list(action = "showGenomicRegion", region = " chr7:55,249,071 "))
    expect_identical(out[["region"]], "chr7:55249071")
})

test_that("guard: URL schemes other than http, https and ftp are rejected", {
    for (url in c("file:///etc/passwd", "javascript:alert", "data:text/plain,x")) {
        actions <- list(list(action = "loadTrack", name = "x", url = url))
        out <- .validateActions(actions, list(), paste("load", url))
        expect_identical(out[[1L]][["action"]], "clarify")
        expect_match(out[[1L]][["message"]], "must start with")
    }
    url <- "ftp://x.org/a.bam"
    actions <- list(list(action = "loadTrack", name = "x", url = url))
    expect_identical(.validateActions(actions, list(), paste("load", url)), actions)
})

test_that("guard: an oversized action list becomes one clarify", {
    actions <- rep(list(list(action = "help", topic = "tracks")), .maxActions + 1L)
    out <- .validateActions(actions, list(), "hi")
    expect_length(out, 1L)
    expect_identical(out[[1L]][["action"]], "clarify")
    ok <- rep(list(list(action = "help", topic = "tracks")), .maxActions)
    expect_length(.validateActions(ok, list(), "hi"), .maxActions)
})

test_that("guard: every track of a large catalogue can be loaded at once", {
    avail <- lapply(seq_len(.maxActions + 2L), function(i) {
        list(name = paste0("s", i), type = "alignment", url = paste0("https://x.org/", i, ".bam"))
    })
    actions <- lapply(avail, function(tr) list(action = "loadTrack", name = tr[["name"]]))
    out <- .validateActions(actions, list(available_tracks = avail), "load all samples")
    expect_identical(out, actions)
    over <- rep(actions[1L], .maxActions + length(avail) + 1L)
    out <- .validateActions(over, list(available_tracks = avail), "load all samples")
    expect_length(out, 1L)
    expect_identical(out[[1L]][["action"]], "clarify")
})

test_that("guard: a catalogue track may have a URL that is not http", {
    for (url in c("gs://bucket/a.bam", "session/abc/dataobj/a.bam?w=1")) {
        state <- list(available_tracks = list(list(name = "s1", type = "alignment", url = url)))
        out <- .validateActions(list(list(action = "loadTrack", name = "s1", url = url)),
            state, "load s1")
        expect_identical(out, list(list(action = "loadTrack", name = "s1")))
    }
})

test_that("index URL goes on the path, before any query string", {
    expect_identical(.indexUrl("https://x.org/a.bam", ".bai"), "https://x.org/a.bam.bai")
    expect_identical(.indexUrl("https://b.s3.amazonaws.com/a.bam?X-Amz-Signature=abc", ".bai"),
        "https://b.s3.amazonaws.com/a.bam.bai?X-Amz-Signature=abc")
    expect_identical(.indexUrl("https://x.org/a.vcf.gz#frag", ".tbi"),
        "https://x.org/a.vcf.gz.tbi#frag")
    expect_identical(.indexUrl("https://x.org/download?file=a.bam", ".bai"),
        "https://x.org/download?file=a.bam.bai")
})

test_that("variant with a signed .vcf.gz URL is read without an index", {
    sent <- list()
    local_mocked_bindings(loadTrack = function(session, id, config) {
        sent[[length(sent) + 1L]] <<- config
    }, .package = "igvShiny")
    .dispatchLoad("variant", NULL, "igv", "v", "https://x.org/b.vcf.gz?sig=1")
    expect_null(sent[[1L]][["indexURL"]])
    expect_false(sent[[1L]][["indexed"]])
    .dispatchLoad("variant", NULL, "igv", "v", "https://x.org/get?file=b.vcf.gz")
    expect_identical(sent[[2L]][["indexURL"]], "https://x.org/get?file=b.vcf.gz.tbi")
})

test_that("BAM, CRAM and GFF3 loads put the index extension on the file name", {
    sent <- list()
    record <- function(session, id, trackName, ..., indexURL) {
        sent[[trackName]] <<- indexURL
    }
    local_mocked_bindings(loadBamTrackFromURL = record, loadCramTrackFromURL = record,
        loadGFF3TrackFromURL = record, .package = "igvShiny")
    .dispatchLoad("alignment", NULL, "igv", "b", "https://x.org/a.bam?t=1")
    .dispatchLoad("cram", NULL, "igv", "c", "https://x.org/a.cram?t=1")
    .dispatchLoad("gff3", NULL, "igv", "g", "https://x.org/a.gff3.gz?t=1")
    expect_identical(sent, list(b = "https://x.org/a.bam.bai?t=1",
        c = "https://x.org/a.cram.crai?t=1", g = "https://x.org/a.gff3.gz.tbi?t=1"))
})
