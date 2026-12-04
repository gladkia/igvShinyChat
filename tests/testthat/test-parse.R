test_that("parse accepts the structured-output envelope", {
    x <- list(actions = list(
        list(action = "showGenomicRegion", region = "BRCA1")
    ))
    out <- .parseActions(x)
    expect_identical(out, x$actions)
})

test_that("parse accepts a JSON string with the envelope", {
    txt <- "{\"actions\":[{\"action\":\"zoom\",\"direction\":\"out\",\"factor\":2}]}"
    out <- .parseActions(txt)
    expect_length(out, 1L)
    expect_identical(out[[1L]]$action, "zoom")
    expect_equal(out[[1L]]$factor, 2)
})

test_that("parse repairs markdown fences", {
    txt <- "```json\n{\"actions\":[{\"action\":\"removeUserAddedTracks\"}]}\n```"
    out <- .parseActions(txt)
    expect_identical(out[[1L]]$action, "removeUserAddedTracks")
})

test_that("parse repairs a bare action object", {
    out <- .parseActions(list(action = "showGenomicRegion", region = "chr1"))
    expect_length(out, 1L)
    expect_identical(out[[1L]]$region, "chr1")
    txt <- "{\"action\":\"pan\",\"direction\":\"left\",\"screens\":1}"
    out <- .parseActions(txt)
    expect_identical(out[[1L]]$action, "pan")
})

test_that("parse repairs a bare array of actions", {
    txt <- "[{\"action\":\"clarify\",\"message\":\"which one?\"}]"
    out <- .parseActions(txt)
    expect_identical(out[[1L]]$action, "clarify")
    out <- .parseActions(list(list(action = "unsupported", message = "no")))
    expect_identical(out[[1L]]$action, "unsupported")
})

test_that("parse repairs a single action given as actions scalar", {
    x <- list(actions = list(action = "removeUserAddedTracks"))
    out <- .parseActions(x)
    expect_identical(out[[1L]]$action, "removeUserAddedTracks")
})

test_that("parse salvages JSON embedded in prose", {
    txt <- "Sure! {\"actions\":[{\"action\":\"showGenomicRegion\",\"region\":\"TP53\"}]} Hope that helps."
    out <- .parseActions(txt)
    expect_identical(out[[1L]]$region, "TP53")
})

test_that("parse falls back to clarify on garbage, never errors", {
    fallback <- list(list(action = "clarify",
        message = "I could not understand that, could you rephrase?"))
    expect_identical(.parseActions("not json at all"), fallback)
    expect_identical(.parseActions(""), fallback)
    expect_identical(.parseActions(NULL), fallback)
    expect_identical(.parseActions(42), fallback)
    expect_identical(.parseActions(list(foo = "bar")), fallback)
    expect_identical(.parseActions(list(actions = list())), fallback)
    expect_identical(.parseActions("{\"actions\": 3}"), fallback)
    expect_identical(.parseActions(character(0L)), fallback)
    expect_identical(.parseActions(c("a", "b")), fallback)
})

test_that("parse drops entries without a usable action name", {
    x <- list(actions = list(
        list(action = "zoom", direction = "in", factor = 2),
        list(region = "chr2"),
        list(action = 7)
    ))
    out <- .parseActions(x)
    expect_length(out, 1L)
    expect_identical(out[[1L]]$action, "zoom")
})
