test_that("region: free text and markup become clarify", {
    for (bad in c("<script>alert(1)</script> ; drop", "go to the place", "chr1:100", "a b")) {
        out <- .validateRegion(list(action = "showGenomicRegion", region = bad))
        expect_identical(out[["action"]], "clarify")
    }
})

test_that("region: symbols, chromosomes and loci pass, loci are normalised", {
    for (ok in c("BRCA1", "HLA-A", "chr7", "chrUn_gl000220", "all")) {
        a <- list(action = "showGenomicRegion", region = ok)
        expect_identical(.validateRegion(a), a)
    }
    out <- .validateRegion(list(action = "showGenomicRegion",
        region = "chr7:55,019,017-55,211,628"))
    expect_identical(out[["region"]], "chr7:55019017-55211628")
})

test_that("guard: URL schemes other than http, https and ftp are rejected", {
    for (url in c("file:///etc/passwd", "javascript:alert(1)", "data:text/plain,x")) {
        actions <- list(list(action = "loadTrack", name = "x", url = url))
        out <- .validateActions(actions, list(), paste("load", url))
        expect_identical(out[[1L]][["action"]], "clarify")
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

test_that("index URL goes on the path, before any query string", {
    expect_identical(.indexUrl("https://x.org/a.bam", ".bai"), "https://x.org/a.bam.bai")
    expect_identical(.indexUrl("https://b.s3.amazonaws.com/a.bam?X-Amz-Signature=abc", ".bai"),
        "https://b.s3.amazonaws.com/a.bam.bai?X-Amz-Signature=abc")
    expect_identical(.indexUrl("https://x.org/a.vcf.gz#frag", ".tbi"),
        "https://x.org/a.vcf.gz.tbi#frag")
})

test_that("variant with a signed .vcf.gz URL gets a tabix index", {
    sent <- list()
    local_mocked_bindings(loadTrack = function(session, id, config) {
        sent[[length(sent) + 1L]] <<- config
    }, .package = "igvShiny")
    .dispatchLoad("variant", NULL, "igv", "v", "https://x.org/b.vcf.gz?sig=1")
    expect_identical(sent[[1L]][["indexURL"]], "https://x.org/b.vcf.gz.tbi?sig=1")
})
