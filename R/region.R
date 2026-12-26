# Assisted-by: Qwen (Alibaba), Claude Code (Anthropic)

#' Zoom a genomic region around its center
#'
#' Arithmetic on a "chr:start-end" locus (thousands separators allowed).
#' Zooming out multiplies the window width by \code{factor}, zooming in
#' divides it; the center is kept and the start is clamped at 1. The model
#' never computes coordinates: this function does.
#'
#' @param locus Character scalar, "chr:start-end".
#' @param direction "in" or "out".
#' @param factor Positive number, e.g. 2 for 2x.
#' @return Character scalar "chr:start-end" with integer, separator-free
#'   coordinates, or NULL when the locus cannot be parsed.
#' @noRd
.zoomRegion <- function(locus, direction, factor) {
    parts <- .parseLocus(locus)
    if (is.null(parts) || !.isPositiveNumber(factor)) {
        return(NULL)
    }
    width <- parts[["end"]] - parts[["start"]]
    newWidth <- if (identical(direction, "in")) width / factor else width * factor
    newWidth <- max(1, round(newWidth))
    # Half-open arithmetic (end - start), then +1 on output: this keeps the
    # center and matches igv.js's own window convention and the prototype's
    # golden regions (e.g. 155,000,000-155,010,000 zoom out 2x ->
    # 154,995,000-155,015,000).
    center <- (parts[["start"]] + parts[["end"]]) / 2
    start <- max(1, round(center - newWidth / 2))
    end <- start + newWidth
    .formatLocus(parts[["chr"]], start, end)
}

#' Pan a genomic region by whole screens
#'
#' Shifts the window left or right by \code{screens} times its own width,
#' clamping the start at 1.
#'
#' @param locus Character scalar, "chr:start-end".
#' @param direction "left" or "right".
#' @param screens Positive number of screen widths.
#' @return Character scalar "chr:start-end", or NULL when the locus cannot
#'   be parsed.
#' @noRd
.panRegion <- function(locus, direction, screens) {
    parts <- .parseLocus(locus)
    if (is.null(parts) || !.isPositiveNumber(screens)) {
        return(NULL)
    }
    width <- parts[["end"]] - parts[["start"]]
    shift <- round(width * screens)
    if (identical(direction, "left")) {
        shift <- -shift
    }
    start <- max(1, parts[["start"]] + shift)
    end <- start + width
    .formatLocus(parts[["chr"]], start, end)
}

#' Parse a "chr:start-end" locus
#'
#' Accepts thousands separators in the coordinates. Whole-chromosome loci
#' ("chr1", "all") carry no window and return NULL: zoom and pan need one.
#'
#' @param locus Character scalar.
#' @return List with chr, start, end (numeric), or NULL.
#' @noRd
.parseLocus <- function(locus) {
    if (!.isString(locus)) {
        return(NULL)
    }
    m <- regmatches(locus, regexec("^([^:]+):([0-9,]+)-([0-9,]+)$", locus))[[1L]]
    if (length(m) != 3L + 1L) {
        return(NULL)
    }
    start <- as.numeric(gsub(",", "", m[[3L]]))
    end <- as.numeric(gsub(",", "", m[[4L]]))
    if (is.na(start) || is.na(end) || start < 1 || end < start) {
        return(NULL)
    }
    list(chr = m[[2L]], start = start, end = end)
}

#' Format a locus without thousands separators
#'
#' @param chr Chromosome name.
#' @param start Numeric start (>= 1).
#' @param end Numeric end.
#' @return Character scalar "chr:start-end" with integer coordinates.
#' @noRd
.formatLocus <- function(chr, start, end) {
    sprintf("%s:%.0f-%.0f", chr, start, end)
}
