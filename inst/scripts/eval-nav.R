#!/usr/bin/env Rscript
# eval-nav.R — run the 18 navigation cases through a REAL ellmer chat object
# and score both the actions the package would apply and what applying them
# would do (igvShiny calls mocked).
#
# Usage (real model, e.g. a local OpenAI-compatible server):
#   LLM_BASE_URL=http://127.0.0.1:8081/v1 LLM_MODEL=my-model \
#     Rscript inst/scripts/eval-nav.R
#   (LLM_API_KEY optional; no key is stored anywhere.)
#
# Usage (no model, exercises the same pipeline with the golden fake chat):
#   Rscript inst/scripts/eval-nav.R --fake
#
# Scoring per case: PASS = the applied action list matches the golden after
# the same pipeline (zoom/pan compared as the region R computes) AND applying
# it produces no failure note; PARTIAL = right action kinds with wrong values,
# clarify vs unsupported, or an applied "cannot be loaded" note; FAIL otherwise.
# Every non-PASS case prints the got and wanted actions as one-line JSON.

suppressPackageStartupMessages({
    library(jsonlite)
})
if (requireNamespace("igvShinyChat", quietly = TRUE)) {
    library(igvShinyChat)
} else if (requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
    # source-tree fallback: run from the package root without installing
    pkgload::load_all(".", quiet = TRUE)
} else {
    stop("Install igvShinyChat, or run this script from the package source root.")
}

# Locate fixtures: installed package first, source tree second.
fixtureDir <- system.file("scripts", "fixtures", package = "igvShinyChat")
if (!nzchar(fixtureDir)) {
    fixtureDir <- file.path("tests", "testthat", "fixtures")
}
scriptDir <- system.file("scripts", package = "igvShinyChat")
if (!nzchar(scriptDir)) {
    scriptDir <- file.path("inst", "scripts")
}

cases <- lapply(readLines(file.path(fixtureDir, "cases.jsonl")),
    function(ln) jsonlite::fromJSON(ln, simplifyVector = FALSE))
states <- jsonlite::fromJSON(file.path(fixtureDir, "states.json"), simplifyVector = FALSE)

# The pipeline internals are not exported; reach them the way the tests do.
ns <- asNamespace("igvShinyChat")
parseActions <- get(".parseActions", ns)
validateActions <- get(".validateActions", ns)
planActions <- get(".planActions", ns)
applyActions <- get(".applyActions", ns)
modelActions <- get(".modelActions", ns)
userMessage <- get(".userMessage", ns)
systemPrompt <- get(".systemPrompt", ns)

# Compare action lists field by field; clarify/unsupported messages are free
# text, so only the kind is compared for those. clarify and unsupported are
# NOT interchangeable: asking a question and refusing are different answers.
sameAction <- function(got, want) {
    if (!identical(got$action, want$action)) {
        return(FALSE)
    }
    if (got$action %in% c("clarify", "unsupported")) {
        return(TRUE)
    }
    identical(got, want)
}

scoreCase <- function(got, want, applyNote = "") {
    verdict <- "FAIL"
    if (length(got) == length(want) &&
        all(vapply(seq_along(got), function(i) sameAction(got[[i]], want[[i]]), logical(1L)))) {
        verdict <- "PASS"
    } else {
        gotKinds <- vapply(got, function(a) a$action, character(1L))
        wantKinds <- vapply(want, function(a) a$action, character(1L))
        if (identical(gotKinds, wantKinds)) {
            verdict <- "PARTIAL"
        } else if (length(gotKinds) == 1L && length(wantKinds) == 1L &&
            all(c(gotKinds, wantKinds) %in% c("clarify", "unsupported"))) {
            # both are refusals, but asking vs refusing is a wrong detail
            verdict <- "PARTIAL"
        }
    }
    # An applied result the user cannot use caps the score at PARTIAL.
    if (grepl("cannot be loaded", applyNote, fixed = TRUE) && identical(verdict, "PASS")) {
        verdict <- "PARTIAL"
    }
    verdict
}

oneLine <- function(actions) {
    as.character(jsonlite::toJSON(list(actions = actions), auto_unbox = TRUE))
}

# A mock session: igvShiny's loaders only need sendCustomMessage; record what
# would reach the widget instead of sending it.
mockSession <- function() {
    session <- shiny::MockShinySession$new()
    log <- new.env(parent = emptyenv())
    log$messages <- list()
    session$sendCustomMessage <- function(type, message) {
        log$messages <- c(log$messages, list(list(type = type, message = message)))
    }
    session$igvLog <- function() log$messages
    session
}

# Apply a planned action list with igvShiny calls mocked; return the note the
# chat would show and the igvShiny calls that would be made.
applyMocked <- function(actions, state, tracks) {
    session <- mockSession()
    note <- applyActions(actions, session, "igv", state, tracks, NULL)
    list(note = note, calls = session$igvLog())
}

# The action list a golden answer produces after the same pipeline.
goldenApplied <- function(case, state) {
    golden <- if (!is.null(case$golden_v2)) case$golden_v2 else case$golden
    actions <- validateActions(parseActions(golden), state, case$prompt)
    planActions(actions, state)
}

# Available tracks of a fixture state as the data frame igvChatServer takes.
stateTracks <- function(state) {
    avail <- state$available_tracks
    if (length(avail) == 0L) {
        return(NULL)
    }
    data.frame(
        name = vapply(avail, function(tr) tr$name, character(1L)),
        type = vapply(avail, function(tr) tr$type, character(1L)),
        url = vapply(avail, function(tr) tr$url, character(1L)),
        stringsAsFactors = FALSE
    )
}

# ---- chat setup (only when run as a script, not when sourced by tests) ----
if (sys.nframe() == 0L) {
    args <- commandArgs(trailingOnly = TRUE)
    fake <- "--fake" %in% args
    if (fake) {
        source(file.path(scriptDir, "fake-chat.R"))
        chat <- goldenChatFromCases(cases)
        cat("eval-nav: FAKE chat (golden answers; pipeline exercise, not a model test)\n")
    } else {
        baseUrl <- Sys.getenv("LLM_BASE_URL")
        model <- Sys.getenv("LLM_MODEL")
        if (!nzchar(baseUrl) || !nzchar(model)) {
            stop("Set LLM_BASE_URL and LLM_MODEL (and optionally LLM_API_KEY), or use --fake.")
        }
        apiKey <- Sys.getenv("LLM_API_KEY")
        chat <- ellmer::chat_openai_compatible(
            base_url = baseUrl, model = model,
            params = ellmer::params(temperature = 0),
            credentials = if (nzchar(apiKey)) function() apiKey else NULL
        )
        cat(sprintf("eval-nav: real chat at %s (%s), temperature 0\n", baseUrl, model))
    }

    totals <- c(PASS = 0L, PARTIAL = 0L, FAIL = 0L)
    for (case in cases) {
        # a fresh conversation per case: cases are independent, and history from an earlier
        # case (e.g. a track loaded in N09) must not leak into the next one
        session <- chat$clone()
        session$set_system_prompt(systemPrompt())
        state <- states[[case$state]]
        tracks <- stateTracks(state)
        want <- goldenApplied(case, state)
        got <- tryCatch({
            raw <- modelActions(session, userMessage(state, case$prompt))
            planActions(validateActions(raw, state, case$prompt), state)
        }, error = function(e) {
            message(sprintf("%s: error: %s", case$id, conditionMessage(e)))
            list()
        })
        applied <- tryCatch(applyMocked(got, state, tracks),
            error = function(e) list(note = conditionMessage(e), calls = list()))
        verdict <- scoreCase(got, want, applied$note)
        totals[[verdict]] <- totals[[verdict]] + 1L
        cat(sprintf("%-28s %s\n", case$id, verdict))
        if (!identical(verdict, "PASS")) {
            cat(sprintf("  got:  %s\n", oneLine(got)))
            cat(sprintf("  want: %s\n", oneLine(want)))
        }
        cat(sprintf("  apply: %s (%d igvShiny call(s))\n",
            gsub("\n", " | ", applied$note, fixed = TRUE), length(applied$calls)))
    }
    cat(sprintf("TOTAL: %d PASS / %d PARTIAL / %d FAIL (of %d)\n",
        totals[["PASS"]], totals[["PARTIAL"]], totals[["FAIL"]], length(cases)))
}