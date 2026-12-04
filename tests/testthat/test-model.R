test_that("structured output is preferred; plain chat is the fallback", {
    calls <- list()
    good <- list(
        chat_structured = function(..., type = NULL, echo = "none", convert = TRUE) {
            calls <<- c(calls, "structured")
            list(actions = list(list(action = "showGenomicRegion", region = "BRCA1")))
        },
        chat = function(..., echo = "none") {
            calls <<- c(calls, "plain")
            stop("must not be reached")
        }
    )
    out <- .modelActions(good, "go to BRCA1")
    expect_identical(out[[1L]]$region, "BRCA1")
    expect_identical(unlist(calls), "structured")
    # Provider rejects structured output -> plain chat text is parsed.
    calls <- list()
    fallback <- list(
        chat_structured = function(..., type = NULL, echo = "none", convert = TRUE) {
            calls <<- c(calls, "structured")
            stop("provider does not support structured output")
        },
        chat = function(..., echo = "none") {
            calls <<- c(calls, "plain")
            "```json\n{\"actions\":[{\"action\":\"zoom\",\"direction\":\"in\",\"factor\":2}]}\n```"
        }
    )
    out <- .modelActions(fallback, "zoom in 2x")
    expect_identical(out[[1L]]$action, "zoom")
    expect_identical(unlist(calls), c("structured", "plain"))
    # Both paths fail -> the provider's error reaches the caller (the server shows it),
    # not a misleading "could not understand" clarify.
    broken <- list(
        chat_structured = function(...) stop("no structured"),
        chat = function(...) stop("Can't find env var `OPENAI_API_KEY`.")
    )
    expect_error(.modelActions(broken, "anything"), "OPENAI_API_KEY")
})

test_that("the system prompt carries the v2 rules and no setTrackOption", {
    prompt <- .systemPrompt()
    expect_match(prompt, "zoom", fixed = TRUE)
    expect_match(prompt, "pan", fixed = TRUE)
    expect_match(prompt, "never recompute coordinates", fixed = TRUE)
    expect_match(prompt, "showGenomicRegion, not zoom", fixed = TRUE)
    expect_false(grepl("\"action\":\"setTrackOption\"", prompt, fixed = TRUE))
})

test_that("the actions type describes the envelope", {
    type <- .actionsType()
    expect_true(inherits(type, "ellmer::TypeObject"))
    expect_true("actions" %in% names(type@properties))
})

test_that("user message embeds state and prompt", {
    state <- list(genome = "hg38", locus = "chr1:1-100")
    msg <- .userMessage(state, "go to BRCA1")
    expect_match(msg, "User request: go to BRCA1", fixed = TRUE)
    expect_match(msg, "hg38", fixed = TRUE)
})
