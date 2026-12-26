# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Apply validated actions to an igvShiny browser
#'
#' Plans the calls with .planActions (zoom and pan arithmetic in R), then
#' calls the exported igvShiny functions. Track loads go through igvShiny's
#' URL loaders, keyed by track type; types without one become unsupported.
#' Returns the text the chat panel shows: the clarify or unsupported
#' messages, or a short confirmation of what was done.
#'
#' @param actions List of validated action lists.
#' @param session The Shiny session.
#' @param igvId The igvShiny widget's outputId (HTML element id).
#' @param state Browser state list; its \code{locus} is the window zoom and
#'   pan operate on.
#' @param tracks Data frame of available tracks (name, type, url), or NULL.
#' @param loaded Reactive value holding the list of tracks this chat loaded;
#'   updated in place after load and remove actions.
#' @param onLoad Function called with the name of each track whose load was
#'   sent to the browser, or NULL. igv.js loads it later and may fail.
#' @return Character scalar, the message to show in the chat.
#' @noRd
.applyActions <- function(actions, session, igvId, state, tracks = NULL, loaded = NULL,
    onLoad = NULL) {
    planned <- .planActions(actions, state)
    notes <- character(0L)
    loadedTracks <- state[["loaded_tracks"]]
    if (is.null(loadedTracks)) {
        loadedTracks <- list()
    }
    for (a in planned) {
        res <- .applyOne(a, session, igvId, tracks, loadedTracks, state)
        loadedTracks <- res[["loaded"]]
        if (!is.null(onLoad) && !is.null(res[["loading"]])) {
            onLoad(res[["loading"]])
        }
        notes <- c(notes, res[["note"]])
    }
    if (!is.null(loaded)) {
        loaded(loadedTracks)
    }
    paste(notes, collapse = "\n")
}

#' Apply one planned action
#'
#' @param a A planned action list (zoom/pan already resolved).
#' @param session The Shiny session.
#' @param igvId Widget outputId.
#' @param tracks Available-tracks data frame or NULL.
#' @param loadedTracks List of tracks loaded by this chat so far.
#' @param state Browser state list, used to build help replies.
#' @return List with the updated loaded list, the note to show and the name
#'   of the track being loaded (NULL when none).
#' @noRd
.applyOne <- function(a, session, igvId, tracks, loadedTracks, state) {
    name <- a[["action"]]
    note <- NULL
    loading <- NULL
    if (identical(name, "showGenomicRegion")) {
        igvShiny::showGenomicRegion(session, igvId, a[["region"]])
        note <- sprintf("Showing %s.", a[["region"]])
    } else if (identical(name, "loadTrack")) {
        res <- .loadTrackAction(a, session, igvId, tracks)
        note <- res[["note"]]
        if (isTRUE(res[["ok"]])) {
            loadedTracks <- .addLoaded(loadedTracks, res[["track"]])
            loading <- a[["name"]]
        }
    } else if (identical(name, "removeTracksByName")) {
        nms <- a[["trackNames"]]
        igvShiny::removeTracksByName(session, igvId, nms)
        loadedTracks <- Filter(function(tr) !(tr[["name"]] %in% nms), loadedTracks)
        note <- sprintf("Removed %s.", toString(nms))
    } else if (identical(name, "removeUserAddedTracks")) {
        igvShiny::removeUserAddedTracks(session, igvId)
        loadedTracks <- list()
        note <- "Removed all tracks added in this chat."
    } else if (identical(name, "help")) {
        helpState <- state
        helpState[["loaded_tracks"]] <- loadedTracks
        note <- .helpReply(a[["topic"]], helpState)
    } else if (identical(name, "clarify") || identical(name, "unsupported")) {
        note <- a[["message"]]
    }
    list(loaded = loadedTracks, note = note, loading = loading)
}

#' Load one track through the right igvShiny URL loader
#'
#' @param a A validated loadTrack action.
#' @param session The Shiny session.
#' @param igvId Widget outputId.
#' @param tracks Available-tracks data frame or NULL.
#' @return List with ok (logical), track (list with name, type and loading,
#'   which stays TRUE until the browser confirms the track) and note.
#' @noRd
.loadTrackAction <- function(a, session, igvId, tracks) {
    name <- a[["name"]]
    url <- a[["url"]]
    type <- NULL
    if (!is.null(tracks) && name %in% tracks[["name"]]) {
        row <- which(tracks[["name"]] == name)[[1L]]
        type <- as.character(tracks[["type"]][[row]])
        if (is.null(url)) {
            url <- as.character(tracks[["url"]][[row]])
        }
    }
    if (is.null(type)) {
        type <- .typeFromUrl(url)
    }
    ok <- tryCatch({
        .dispatchLoad(type, session, igvId, name, url)
        TRUE
    }, error = function(e) FALSE)
    if (isTRUE(ok)) {
        return(list(ok = TRUE, track = list(name = name, type = type, loading = TRUE),
            note = sprintf("Loading %s...", name)))
    }
    list(ok = FALSE, track = NULL,
        note = sprintf("Tracks of type \"%s\" cannot be loaded from a URL in igvShiny.", type))
}

#' Dispatch a track load to the igvShiny URL loader for its type
#'
#' Types without a URL-based exported loader (annotation, ...)
#' raise an error, which the caller turns into an unsupported message.
#'
#' @param type Track type string.
#' @param session The Shiny session.
#' @param igvId Widget outputId.
#' @param name Track name.
#' @param url Track URL.
#' @return Invisible NULL; throws for unsupported types.
#' @noRd
.dispatchLoad <- function(type, session, igvId, name, url) {
    if (identical(type, "alignment")) {
        igvShiny::loadBamTrackFromURL(session, igvId, trackName = name,
            bamURL = url, indexURL = .indexUrl(url, ".bai"))
    } else if (identical(type, "cram")) {
        igvShiny::loadCramTrackFromURL(session, igvId, trackName = name,
            cramURL = url, indexURL = .indexUrl(url, ".crai"))
    } else if (identical(type, "bedgraph")) {
        igvShiny::loadBedGraphTrackFromURL(session, igvId, trackName = name, url = url)
    } else if (identical(type, "gff3")) {
        # Only a compressed file has an index; a plain one is read whole. The
        # loader has no defaults for the colour, display and window arguments.
        gz <- grepl("\\.gz$", .urlPath(url))
        igvShiny::loadGFF3TrackFromURL(session, igvId, trackName = name,
            gff3URL = url, indexURL = if (gz) .indexUrl(url, ".tbi") else "",
            colorTable = list(), colorByAttribute = "", displayMode = "EXPANDED",
            visibilityWindow = if (gz) 1000000 else -1)
    } else if (identical(type, "junction")) {
        igvShiny::loadSpliceJunctionTrackFromURL(session, igvId, trackName = name, url = url)
    } else if (identical(type, "variant")) {
        cfg <- list(name = name, url = url, type = "variant", format = "vcf")
        # A .vcf.gz behind a query string is read whole: a presigned signature
        # covers one object, so its .tbi would be refused and nothing would load.
        if (grepl("\\.gz$", url)) {
            cfg[["indexURL"]] <- .indexUrl(url, ".tbi")
        } else {
            cfg[["indexed"]] <- FALSE
        }
        igvShiny::loadTrack(session, igvId, cfg)
    } else {
        stop(sprintf("no URL loader for track type \"%s\"", type))
    }
    invisible(NULL)
}

#' The part of a URL before any query string or fragment
#'
#' @param url Character scalar.
#' @return Character scalar.
#' @noRd
.urlPath <- function(url) {
    sub("[?#].*$", "", url)
}

#' URL of an index file stored next to the data file
#'
#' When the path names the data file, the extension goes on the path and the
#' query string (e.g. an access token) is carried over unchanged. Otherwise
#' (\code{download?file=a.bam}) the extension goes at the end of the URL.
#'
#' @param url Data file URL.
#' @param ext Index extension, e.g. ".bai".
#' @return Character scalar.
#' @noRd
.indexUrl <- function(url, ext) {
    path <- .urlPath(url)
    if (!grepl("\\.(bam|cram|b?gz)$", path, ignore.case = TRUE)) {
        return(paste0(url, ext))
    }
    paste0(path, ext, substring(url, nchar(path) + 1L))
}

#' Guess a track type from a user-supplied URL's extension
#'
#' @param url Character scalar or NULL.
#' @return Type string, or "unknown".
#' @noRd
.typeFromUrl <- function(url) {
    if (!.isString(url)) {
        return("unknown")
    }
    path <- sub("\\.gz$", "", tolower(sub("[?#].*$", "", url)))
    ext <- tools::file_ext(path)
    types <- c(bam = "alignment", cram = "cram", bedgraph = "bedgraph",
        bg = "bedgraph", bw = "bedgraph", bigwig = "bedgraph",
        gff3 = "gff3", gff = "gff3", junction = "junction", vcf = "variant")
    if (ext %in% names(types)) unname(types[[ext]]) else "unknown"
}

#' Add a track to the loaded list, replacing any same-named entry
#'
#' @param loaded List of track lists.
#' @param track A track list with name and type.
#' @return Updated list.
#' @noRd
.addLoaded <- function(loaded, track) {
    loaded <- Filter(function(tr) !identical(tr[["name"]], track[["name"]]), loaded)
    c(loaded, list(track))
}
