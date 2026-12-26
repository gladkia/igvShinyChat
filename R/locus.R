# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Read the current locus from igvShiny's region input event
#'
#' igvShiny's htmlwidgets JS emits the locus on
#' \code{"currentGenomicRegion." + elementID} (the widget's full HTML id)
#' and, inside a module, additionally on \code{widgetNs +
#' "currentGenomicRegion." + elementID-without-widgetNs}. Both events land
#' in the root session's input; a module-scoped input would prefix names
#' with the reading module's own ns, which is not the widget's ns, so read
#' from the root session.
#'
#' The widget's ns is not known here, but it is a prefix of igvId ending in
#' "-": try the plain name, then every split of igvId into prefix + bare id
#' as the module-scoped name.
#'
#' @param input The session's input reactive values (kept for interface
#'   symmetry; the root session's input is what is read).
#' @param igvId The widget outputId as used in this session (namespaced when
#'   inside a module, i.e. what was passed to igvShiny's loaders).
#' @param session The Shiny session.
#' @return Character scalar locus, or NULL when no event has arrived yet.
#' @noRd
.currentLocus <- function(input, igvId, session) {
    root <- session$rootScope()
    for (nm in .locusInputNames(igvId)) {
        value <- root$input[[nm]]
        if (.isString(value)) {
            return(value)
        }
    }
    NULL
}

#' The input names the widget's locus event can arrive on
#'
#' Same candidates .currentLocus reads: the plain
#' \code{"currentGenomicRegion." + igvId} name first, then every split of
#' igvId into widget-ns prefix + bare id. The server observes these names
#' to run pending actions when igv.js reports the new window.
#'
#' @param igvId The widget outputId as used in this session.
#' @return Character vector of candidate input names.
#' @noRd
.locusInputNames <- function(igvId) {
    names <- paste0("currentGenomicRegion.", igvId)
    parts <- strsplit(igvId, "-", fixed = TRUE)[[1L]]
    if (length(parts) > 1L) {
        for (k in seq_len(length(parts) - 1L)) {
            prefix <- paste0(paste(parts[seq_len(k)], collapse = "-"), "-")
            bare <- paste(parts[seq.int(k + 1L, length(parts))], collapse = "-")
            names <- c(names, paste0(prefix, "currentGenomicRegion.", bare))
        }
    }
    names
}
