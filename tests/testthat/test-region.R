test_that("zoom out 2x doubles the width around the center (prototype N04)", {
    out <- .zoomRegion("chr1:155,000,000-155,010,000", "out", 2)
    expect_identical(out, "chr1:154995000-155015000")
})

test_that("zoom in 2x halves the width around the center (prototype N05)", {
    out <- .zoomRegion("chr1:155,000,000-155,010,000", "in", 2)
    expect_identical(out, "chr1:155002500-155007500")
})

test_that("pan right by one screen shifts by the window width (prototype N06)", {
    out <- .panRegion("chr1:155,000,000-155,010,000", "right", 1)
    expect_identical(out, "chr1:155010000-155020000")
})

test_that("pan left shifts left and clamps start at 1", {
    out <- .panRegion("chr2:100-199", "left", 1)
    expect_identical(out, "chr2:1-100")
    out <- .panRegion("chr2:100-199", "left", 0.5)
    expect_identical(out, "chr2:50-149")
})

test_that("zoom keeps integer coordinates and clamps at 1", {
    out <- .zoomRegion("chr3:1-10", "out", 4)
    expect_identical(out, "chr3:1-37")
    out <- .zoomRegion("chr3:5-6", "in", 4)
    expect_identical(out, "chr3:5-6")
})

test_that("zoom and pan accept separator-free loci too", {
    expect_identical(.zoomRegion("chr7:1000-1999", "out", 2), "chr7:500-2498")
    expect_identical(.panRegion("chr7:1000-1999", "right", 2), "chr7:2998-3997")
})

test_that("fractional factors and screens round to integers", {
    out <- .zoomRegion("chr1:100-199", "out", 1.5)
    expect_identical(out, "chr1:76-224")
    out <- .panRegion("chr1:100-199", "right", 1.5)
    expect_identical(out, "chr1:248-347")
})

test_that("zoom and pan return NULL on loci without a window", {
    expect_null(.zoomRegion("chr1", "out", 2))
    expect_null(.panRegion("all", "right", 1))
    expect_null(.zoomRegion("BRCA1", "in", 2))
    expect_null(.zoomRegion(NULL, "out", 2))
    expect_null(.panRegion("chr1:200-100", "left", 1))
    expect_null(.zoomRegion("chr1:100-200", "out", -2))
    expect_null(.panRegion("chr1:100-200", "right", 0))
})

test_that("output carries no thousands separators", {
    out <- .zoomRegion("chr17:43,044,295-43,125,364", "out", 3)
    expect_false(grepl(",", out))
    expect_match(out, "^chr17:[0-9]+-[0-9]+$")
})
