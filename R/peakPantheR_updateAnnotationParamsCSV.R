## Update ROI / uROI / FIR on an existing peakPantheRAnnotation from a CSV,
## preserving cached @dataPoints / @TIC / @acquisitionTime and previous results.
#' @title Update fit parameters from CSV on an existing annotation
#'
#' @description Overlay ROI (and optionally uROI and FIR) bounds on an existing
#' \code{peakPantheRAnnotation} object from a CSV of fit parameters, e.g. a
#' file previously produced by \code{outputAnnotationParamsCSV} and edited
#' manually or via the GUI. Unlike \code{peakPantheR_loadAnnotationParamsCSV},
#' which initialises a fresh object, this function mutates the supplied
#' annotation in place and preserves cache-bearing slots (\code{@dataPoints},
#' \code{@TIC}, \code{@acquisitionTime}) and previous results
#' (\code{@peakTables}, \code{@peakFit}). The returned object can be passed
#' directly to \code{peakPantheR_parallelAnnotation} to refit against updated
#' bounds. Raw spectra are not read again for the compounds whose \code{@ROI}
#' is unchanged and whose \code{@uROI} stays inside it; a compound whose
#' \code{@ROI} bounds changed is read again from disk at that annotation.
#'
#' The CSV format follows \code{peakPantheR_loadAnnotationParamsCSV}: either
#' the basic layout (\code{cpdID, cpdName, rtMin, rt, rtMax, mzMin, mz, mzMax}),
#' or the advanced layout (\code{ROI_*, uROI_*, FIR_*} columns) which updates
#' all three bound slots and \code{uROIExist}.
#'
#' A basic CSV updates the integration window (\code{@uROI}) and the fallback
#' integration window (\code{@FIR}) in lockstep, leaving the extraction
#' envelope (\code{@ROI}) untouched. This matches the cache-oriented model
#' where \code{@ROI} is the stable cache key and \code{@uROI} is the
#' user-mutable integration target. Pass \code{target = "ROI"} to restore the
#' previous behaviour (basic CSV writes to \code{@ROI}); this emits a
#' deprecation message and will be removed in a future release.
#'
#' The CSV must describe the same compounds, in the same order, as the input
#' annotation (\code{cpdID} match). Use
#' \code{peakPantheR_loadAnnotationParamsCSV}
#' followed by \code{resetAnnotation} for structural changes.
#'
#' @param annotation (peakPantheRAnnotation) An existing annotation object.
#' @param CSVParamPath (str) Path to a CSV file of fit parameters.
#' @param target (str) For basic-layout CSVs, which slot(s) to update. Either
#' \code{"uROI"} (default; updates \code{@uROI} and \code{@FIR}) or
#' \code{"ROI"} (legacy, with a deprecation message; updates \code{@ROI}.
#' \code{@uROI} and \code{@FIR} follow if they were the same as \code{@ROI},
#' otherwise they are limited to the new \code{@ROI}). Ignored for
#' advanced-layout CSVs, which always update all three.
#' @param verbose (bool) If TRUE message progress.
#'
#' @return (peakPantheRAnnotation) The input object with updated bound slots.
#' Cache-bearing slots (\code{@dataPoints}, \code{@TIC},
#' \code{@acquisitionTime}) and previous results are left untouched.
#'
#' @examples
#' if(requireNamespace('faahKO')){
#' ## Initialise a peakPantheRAnnotation object with 1 sample and 2 compounds
#' library(faahKO)
#' spectraPaths <- system.file('cdf/KO/ko15.CDF', package = 'faahKO')
#' targetFeatTable <- data.frame(
#'     cpdID = c('ID-1', 'ID-2'), cpdName = c('Cpd 1', 'Cpd 2'),
#'     rtMin = c(3310, 3280), rt = c(3344.888, 3385.577),
#'     rtMax = c(3390, 3440), mzMin = c(522.194778, 496.195038),
#'     mz = c(522.2, 496.2), mzMax = c(522.205222, 496.204962),
#'     stringsAsFactors = FALSE)
#' annotation <- peakPantheRAnnotation(spectraPaths = spectraPaths,
#'                                     targetFeatTable = targetFeatTable)
#'
#' ## Save new integration windows to a CSV
#' newParams <- targetFeatTable
#' newParams$rtMin <- c(3320, 3300)
#' CSVPath <- tempfile(fileext = '.csv')
#' write.csv(newParams, file = CSVPath, row.names = FALSE)
#'
#' ## Update uROI and FIR, ROI is unchanged
#' annotation <- peakPantheR_updateAnnotationParamsCSV(annotation, CSVPath,
#'                                                     verbose = FALSE)
#' uROI(annotation)
#' }
#' @export
peakPantheR_updateAnnotationParamsCSV <- function(annotation, CSVParamPath,
                                                    target = c("uROI", "ROI"),
                                                    verbose = TRUE) {
    target <- match.arg(target)
    if (!is(annotation, "peakPantheRAnnotation")) {
        stop('"annotation" must be a peakPantheRAnnotation object')
    }
    if (!file.exists(CSVParamPath)) {
        stop('specified "CSVParamPath" does not exist')
    }

    tmp_csv <- read.csv(CSVParamPath, header = TRUE, sep = ",", quote = "\"",
                        stringsAsFactors = FALSE)

    if ("rtMin" %in% colnames(tmp_csv)) {
        params   <- prepare_basic_target_parameters(tmp_csv)
        advanced <- FALSE
    } else {
        params   <- prepare_advanced_target_parameters(tmp_csv,
                                                        verbose = verbose)
        advanced <- TRUE
    }

    # Compound compatibility: count and cpdID order
    if (nrow(params$targetFeatTable) != nbCompounds(annotation)) {
        stop('CSV compound count (', nrow(params$targetFeatTable),
                ') does not match annotation (', nbCompounds(annotation), ')')
    }
    if (!identical(as.character(params$targetFeatTable$cpdID),
                    as.character(cpdID(annotation)))) {
        stop('CSV "cpdID" values do not match annotation (order-sensitive). ',
                'Use peakPantheR_loadAnnotationParamsCSV + resetAnnotation ',
                'for structural changes.')
    }

    # Overlay bounds. Cache-bearing slots are left untouched.
    if (advanced) {
        annotation@ROI <- params$targetFeatTable[, c("rtMin", "rt", "rtMax",
                                                        "mzMin", "mz", "mzMax")]
        annotation@uROI      <- params$uROI
        annotation@FIR       <- params$FIR
        annotation@uROIExist <- params$uROIExist
        annotation@useUROI   <- params$uROIExist
    } else if (target == "ROI") {
        message('Note: target = "ROI" is deprecated for basic-layout CSVs. ',
                'Future releases will update @uROI / @FIR by default; ',
                'pass target = "uROI" explicitly to adopt the new behaviour ',
                'or switch to an advanced-layout CSV.')
        annotation <- updateCSV_setROI(annotation,
            params$targetFeatTable[, c("rtMin", "rt", "rtMax", "mzMin", "mz",
                                        "mzMax")])
    } else {
        new_bounds <- params$targetFeatTable[, c("rtMin", "rt", "rtMax",
                                                    "mzMin", "mz", "mzMax")]
        annotation@uROI      <- new_bounds
        annotation@FIR       <- new_bounds[, c("rtMin", "rtMax",
                                                "mzMin", "mzMax")]
        annotation@uROIExist <- TRUE
        annotation@useUROI   <- TRUE
    }

    methods::validObject(annotation)

    if (verbose) {
        slots_msg <- if (advanced) 'ROI/uROI/FIR' else
            if (target == "ROI") 'ROI' else 'uROI/FIR'
        message('Annotation ', slots_msg, ' updated from CSV for ',
                nbCompounds(annotation), ' compounds')
    }
    annotation
}


# Set a new ROI. uROI / FIR equal to the previous ROI of the compound (default)
# follow it; customised ones are limited to the new ROI, otherwise the wider
# uROI would replace the new ROI at the next annotation
updateCSV_setROI <- function(annotation, newROI) {
    isROI <- function(window) {
        rowSums(window[, cache_boundsCols] !=
            annotation@ROI[, cache_boundsCols]) %in% 0
    }
    uROICols <- c("rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax")
    sameUROI <- isROI(annotation@uROI)
    sameFIR <- isROI(annotation@FIR)
    annotation@ROI <- newROI
    annotation@uROI <- limitWindowToROI(annotation@uROI, newROI)
    annotation@FIR <- limitWindowToROI(annotation@FIR, newROI)
    annotation@uROI[sameUROI, uROICols] <- newROI[sameUROI, uROICols]
    annotation@FIR[sameFIR, cache_boundsCols] <- newROI[sameFIR,
                                                        cache_boundsCols]
    return(annotation)
}
