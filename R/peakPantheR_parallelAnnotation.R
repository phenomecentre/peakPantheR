#' @title Search, integrate and report targeted features in a multiple spectra
#'
#' @description Integrate all target features in all files defined in the
#' initialised input object and store results. The use of updated ROI and the
#' integration of FIR are controled by the input object slots \code{useUROI} and
#' \code{useFIR}. Files are processed in parallel using
#' \link{peakPantheR_singleFileSearch}; \code{nCores} controls the number of
#' cores used for parallelisation, with \code{nCores=1} corresponding to serial
#' processing. If the processing of a file fails (file does not exist or error
#' during execution) the sample is removed from the outputed object.
#'
#' When the object is already annotated, the EIC data stored in
#' \code{@dataPoints} is reused and the raw files are not read: a compound is
#' served from this cache when its data was extracted at its current
#' \code{@ROI} bounds, otherwise only its window is read from the raw file
#' (which must then be accessible). \code{@uROI} and \code{@FIR} can be
#' modified between runs without triggering a read as long as they stay
#' inside \code{@ROI}. If \code{useUROI} is TRUE and a \code{uROI} is not
#' contained in its \code{ROI}, the \code{ROI} of that compound is set to its
#' \code{uROI} in the returned object and the window is read again. If the
#' \code{ROI} was itself narrowed since the last annotation, it is kept and
#' the \code{uROI} is limited to it. A \code{FIR} extending beyond
#' \code{ROI} is read from the raw file for the compounds that need filling.
#' For a file served from the cache the previous
#' \code{@TIC} and \code{@acquisitionTime} are kept.
#'
#' @param object (peakPantheRAnnotation) Initialised peakPantheRAnnotation
#' object defining the samples to process and compounds to target. The slots
#' \code{useUROI} and \code{useFIR} controls if uROI must be used and FIR
#' integrated if a feature is not found
#' @param BPPARAM (BiocParallel::BiocParallelParam) Settings for parallel 
#' processing. Must be a BiocParallelParam object
#' @param nCores (int) Number of cores to use for parallelisation. Default 1 for
#' no parallelisation.
#' @param getAcquTime (bool) If TRUE will extract sample acquisition date-time
#' from the mzML metadata (the additional file access will impact run time).
#' Not extracted for a file served from cached \code{@dataPoints}: the
#' previous value is kept
#' @param centroided (bool) use TRUE if the data is centroided, used by
#' \code{\link[MSnbase]{readMSData}} when reading the raw data files
#' @param curveModel (str) specify the peak-shape model to fit,
#' by default \code{skewedGaussian}.
#' Accepted values are \code{skewedGaussian} and \code{emgGaussian}
#' @param verbose (bool) If TRUE message calculation progress, time taken,
#' number of features found (total and matched to targets) and failures
#' @param compounds (character or NULL) Optional. When supplied, restrict
#' processing to the subset of compounds whose \code{cpdID} matches one of
#' these values. Requires \code{@isAnnotated = TRUE}, since unselected
#' compound rows retain their prior per-sample \code{@peakTables},
#' \code{@peakFit} and \code{@dataPoints}. The returned annotation has the
#' same \code{nbCompounds} as the input; only rows matching \code{compounds}
#' are refit. Unknown cpdIDs raise an error; duplicates in \code{compounds}
#' are silently deduplicated. A sample that fails is kept with its previous
#' results and listed in \code{failures}.
#' @param ... Passes arguments to \code{findTargetFeatures} to alter
#' peak-picking parameters
#'
#' @return a list: \code{list()$result} \emph{(peakPantheRAnnotation)} fully
#' annotated object, \code{list()$failures} \emph{(list)} list of failed samples
#' and error message
#'
#' @examples
#' if(requireNamespace('faahKO')){
#' ## Load data
#' library(faahKO)
#' 
#' # 3 files
#' input_spectraPaths <- c(system.file('cdf/KO/ko15.CDF', package = 'faahKO'),
#'                         system.file('cdf/KO/ko16.CDF', package = 'faahKO'),
#'                         system.file('cdf/KO/ko18.CDF', package = 'faahKO'))
#' 
#' # 4 features
#' input_ROI     <- data.frame(matrix(vector(), 4, 8,
#'                     dimnames=list(c(), c('cpdID', 'cpdName', 'rtMin', 'rt',
#'                                         'rtMax', 'mzMin', 'mz', 'mzMax'))),
#'                     stringsAsFactors=FALSE)
#' input_ROI[1,] <- c('ID-1', 'Cpd 1', 3310., 3344.888, 3390., 522.194778,
#'                     522.2, 522.205222)
#' input_ROI[2,] <- c('ID-2', 'Cpd 2', 3280., 3385.577, 3440., 496.195038,
#'                     496.2, 496.204962)
#' input_ROI[3,] <- c('ID-3', 'Cpd 3', 3420., 3454.435, 3495., 464.195358,
#'                     464.2, 464.204642)
#' input_ROI[4,] <- c('ID-4', 'Cpd 4', 3670., 3701.697, 3745., 536.194638,
#'                     536.2, 536.205362)
#' input_ROI[,c(3:8)] <- vapply(input_ROI[,c(3:8)], as.numeric,
#'                             FUN.VALUE=numeric(4))
#' 
#' # Initialise object
#' initAnnotation <- peakPantheRAnnotation(spectraPaths=input_spectraPaths,
#'                                         targetFeatTable=input_ROI)
#' # to use updated ROI:
#' # uROIExist=TRUE, useUROI=TRUE, uROI=input_uROI
#' # to use FallBack Integration Regions:
#' # useFIR=TRUE, FIR=input_FIR
#' 
#' # Run serially
#' result_parallelAnnotation <- peakPantheR_parallelAnnotation(initAnnotation,
#'                                                         nCores=1,
#'                                                         getAcquTime=FALSE,
#'                                                         verbose=TRUE)
#' # Processing 4 compounds in 3 samples:
#' #  uROI:\tFALSE
#' #  FIR:\tFALSE
#' # ----- ko15 -----
#' # Polarity can not be extracted from netCDF files, please set manually the
#' #  polarity with the 'polarity' method.
#' # Reading data from 4 windows
#' # Data read in: 0.24 secs
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #1
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #3
#' # Found 4/4 features in 0.06 secs
#' # Peak statistics done in: 0.02 secs
#' # Feature search done in: 0.76 secs
#' # ----- ko16 -----
#' # Polarity can not be extracted from netCDF files, please set manually the
#' #  polarity with the 'polarity' method.
#' # Reading data from 4 windows
#' # Data read in: 0.24 secs
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #1
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #2
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #3
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #4
#' # Found 4/4 features in 0.08 secs
#' # Peak statistics done in: 0 secs
#' # Feature search done in: 0.71 secs
#' # ----- ko18 -----
#' # Polarity can not be extracted from netCDF files, please set manually the
#' #  polarity with the 'polarity' method.
#' # Reading data from 4 windows
#' # Data read in: 0.25 secs
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #1
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #2
#' # Warning: rtMin/rtMax outside of ROI; datapoints cannot be used for
#' #  mzMin/mzMax calculation, approximate mz and returning ROI$mzMin and
#' #  ROI$mzMax for ROI #4
#' # Found 4/4 features in 0.06 secs
#' # Peak statistics done in: 0 secs
#' # Feature search done in: 0.71 secs
#' # ----------------
#' # Parallel annotation done in: 2.18 secs
#' 
#' # No failures
#' result_parallelAnnotation$failures
#'
#' result_parallelAnnotation$annotation
#' # An object of class peakPantheRAnnotation
#' #  4 compounds in 3 samples. 
#' #    updated ROI do not exist (uROI)
#' #    does not use updated ROI (uROI)
#' #    does not use fallback integration regions (FIR)
#' #    is annotated
#' }
#'
#' @family peakPantheR
#' @family parallelAnnotation
#'
#' @import mzR
#' @import BiocParallel
#'
#' @export
peakPantheR_parallelAnnotation <- function(object, BPPARAM=NULL, nCores = 1,
    getAcquTime = TRUE, centroided = TRUE,
    curveModel='skewedGaussian', verbose=TRUE, compounds = NULL, ...){

    # Dispatch to the compound-subset path when `compounds` narrows the set.
    # Requires @isAnnotated=TRUE: unselected rows keep their prior contents
    # and would otherwise be undefined.
    if (!is.null(compounds)) {
        if (!isAnnotated(object)) {
            stop("Check input, 'compounds' requires @isAnnotated = TRUE; ",
                "run a full annotation before refitting a compound subset")
        }
        j <- resolve_compound_selector(compounds, cpdID(object))
        if (length(j) < nbCompounds(object)) {
            return(parallelAnnotation_compoundSubset(object, j,
                BPPARAM = BPPARAM, nCores = nCores,
                getAcquTime = getAcquTime, centroided = centroided,
                curveModel = curveModel, verbose = verbose, ...))
        }
        # length(j) == nbCompounds(object): selector covers every compound,
        # fall through to the standard full-width path unchanged.
    }

    # A uROI asked outside of ROI becomes the new ROI (extraction envelope)
    object <- parallelAnnotation_syncROI(object, verbose)

    # Check inputs, Initialise variables and outputs
    initRes    <- parallelAnnotation_init(object, BPPARAM, nCores, verbose)
    file_paths<-initRes$file_paths; targetFeatTable<-initRes$targetFeatTable
    cacheROI <- initRes$cacheROI
    input_FIR  <- initRes$input_FIR; BPPARAMObject <- initRes$BPPARAMObject

    # Per-file cache entries: the single place deciding if a file is served
    # from @dataPoints (validated against cacheROI = @ROI) or read from disk.
    # Each entry also carries the prior @TIC / @acquisitionTime of the file.
    cacheList <- build_parallelAnnotation_cache(object, cacheROI,
        verbose)

    # Manage worker lifecycle at the top level, alongside BPPARAM creation
    started_here <- !BiocParallel::bpisup(BPPARAMObject)
    if (started_here) BiocParallel::bpstart(BPPARAMObject)
    on.exit(if (started_here) BiocParallel::bpstop(BPPARAMObject), add = TRUE)

    stime <- Sys.time()

    # Run singleFileSearch on all files
    # (list, each item is the result of a file, errors are passed into the list)
    allFilesRes <- BiocParallel::bpmapply(
                    FUN=parallelAnnotation_parallelHelper,
                    singleSpectraDataPath=file_paths,
                    cacheEntry=cacheList,
                    MoreArgs=list(targetFeatTable=targetFeatTable,
                        inCacheROI=cacheROI,
                        inGetAcquTime=getAcquTime, inFIR=input_FIR,
                        centr=centroided, curveModel=curveModel,
                        inVerbose=verbose, ...),
                    SIMPLIFY=FALSE, USE.NAMES=FALSE,
                    BPPARAM=BPPARAMObject)

    # Collect, process and reorder results
    res <- parallelAnnotation_process(allFilesRes, object, verbose)
    outObject <- res$outObject; fail_table <- res$fail_table

    ## check validity and exit
    validObject(outObject)
    
    etime <- Sys.time()
    if (verbose) {
        message("----------------")
        message("Parallel annotation done in: ",
            round(as.double(difftime(etime, stime)), 2), " ",
            units(difftime(etime, stime)))
        message("  ", dim(fail_table)[1], " failure(s)")
    }
    
    return(list(annotation = outObject, failures = fail_table))
}


# ------------------------------------------------------------------------------

## Check input file exist, wrap \code{peakPantheR_singleFileSearch} in a
## try cratch, add a failure status
# @param singleSpectraDataPath (str) path to netCDF or mzML raw data
# file (centroided, \strong{only with the channel of interest}).
# @param targetFeatTable a \code{\link{data.frame}} of compounds to
# target as rows. Columns: \code{cpdID} (str), \code{cpdName} (str),
# \code{rtMin} (float in seconds), \code{rt} (float in seconds, or
# \emph{NA}), \code{rtMax} (float in seconds), \code{mzMin} (float),
# \code{mz} (float or \emph{NA}), \code{mzMax} (float).
# @param FIR (data.frame or NULL) If not NULL, integrate Fallback
# Integration Regions (FIR) when a feature is not found. Compounds as
# row are identical to \code{targetFeatTable}, columns are \code{rtMin}
# (float in seconds), \code{rtMax} (float in seconds), \code{mzMin}
# (float), \code{mzMax} (float).
# @param getAcquTime (bool) If TRUE will extract sample acquisition
# date-time from the mzML metadata (the additional file access will
# impact run time) @param verbose (bool) If TRUE message calculation
# progress, time taken and number of features found (total and matched
# to targets)
# @param ... Passes arguments to \code{findTargetFeatures} to alter
# peak-picking parameters @return a list: \code{list()$TIC} \emph{(int)}
# TIC value, \code{list()$peakTable} \emph{(data.frame)} targeted
# features results (see Details), \code{list()$curveFit} \emph{(list)}
# list of \code{peakPantheR_curveFit} or NA for each ROI,
# \code{list()$acquTime} \emph{(POSIXct or NA)} date-time of sample
# acquisition from mzML metadata, \code{list()$ROIsDataPoint}
# \emph{(list)} a list of \code{data.frame} of raw data points for each
# ROI (retention time 'rt', mass 'mz' and intensity 'int' (as column) of
# each raw data points (as row)). \code{list()$failure} \emph{(named str
#  or NULL)} a string detailing the error (named with the
#  singleSpectraDataPath) or NA if the processing is successful.
parallelAnnotation_parallelHelper <- function(singleSpectraDataPath,
targetFeatTable, inCacheROI=NULL, inFIR=NULL, inGetAcquTime=FALSE,
centr=TRUE, curveModel='skewedGaussian', inVerbose=TRUE, cacheEntry=NULL,
...){
    # the cache decision is made once, in build_parallelAnnotation_cache()
    useCache <- !is.null(cacheEntry$dataPoints)
    # Check input path exist or exit with error message (skip if cache hit)
    if (!useCache && !file.exists(singleSpectraDataPath)) {
        if (inVerbose) { message("Err","or file does not exist: ",
                singleSpectraDataPath) }
        # add error status
        failureMsg <- paste("Err","or file does not exist: ",
            singleSpectraDataPath, sep = "")
        names(failureMsg) <- singleSpectraDataPath
        # return basic values and failure message
        return(list(TIC = as.numeric(NA), peakTable = NULL,
        acquTime = as.character(NA), curveFit = NULL,
        ROIsDataPoint = NULL, failure = failureMsg)) }
    # Run singleFileSearch in try catch
    file_name <- tools::file_path_sans_ext(basename(singleSpectraDataPath))
    # progress
    if (inVerbose) { message("----- ", file_name, " -----") }
    # try catch
    # peakPantheR_singleFileSearch() returns NA TIC / acquTime when it does not
    # read the file; parallelAnnotation_wholeFileValues() completes them from
    # the cache entry so the returned values are always the ones to store.
    result <- tryCatch({
        tmpResult <- peakPantheR::peakPantheR_singleFileSearch(
            singleSpectraDataPath, targetFeatTable,
            peakStatistic = TRUE, plotEICsPath = NA,
            getAcquTime = inGetAcquTime, FIR = inFIR, centroided = centr,
            curveModel = curveModel, verbose = inVerbose,
            cacheROI = inCacheROI,
            cachedDataPoints = cacheEntry$dataPoints, ...)
        tmpResult <- parallelAnnotation_wholeFileValues(tmpResult, cacheEntry)
        # stamp the returned data with the window it covers (the envelope)
        tmpResult$ROIsDataPoint <- cache_setExtractionBounds(
            tmpResult$ROIsDataPoint,
            if (is.null(inCacheROI)) targetFeatTable else inCacheROI)
        # add failure status
        failureMsg <- NA
        names(failureMsg) <- singleSpectraDataPath
        tmpResult$failure <- failureMsg
        # last evaluation of Try is returned
        return(tmpResult)
    }, error = function(err) {
        # message error
        if (inVerbose) {
            message("-----")
            message("Err","or processing file: ", file_name)
            message(err$message)
            message("\n-----") }
        # add error status
        failureMsg <- err$message
        names(failureMsg) <- singleSpectraDataPath
        # return basic values and failure message
        return(list(TIC = as.numeric(NA), peakTable = NULL,
        acquTime = as.character(NA), curveFit = NULL,
            ROIsDataPoint = NULL, failure = failureMsg))  })
    return(result)  # return singleFileSearch results with failure status
}


## Resolve BPPARAM: return a valid BiocParallelParam, constructing a default
## if needed
.resolveBPPARAM <- function(BPPARAM, nCores) {
    if (is.null(BPPARAM)) {
        if (nCores > 1) {
            if (.Platform$OS.type == 'windows') {
                BPPARAM <- BiocParallel::SnowParam(workers = nCores)
            } else {
                BPPARAM <- BiocParallel::MulticoreParam(workers = nCores)
            }
        } else {
            BPPARAM <- BiocParallel::SerialParam()
        }
    } else if (!is(BPPARAM, 'BiocParallelParam')) {
        stop("Check input, BPPARAM must be a BiocParallel Param object")
    }
    return(BPPARAM)
}


## Check inputs, Initialise variables and outputs
parallelAnnotation_init <- function(object, BPPARAM, nCores, verbose) {
    # check validity of object
    validObject(object)

    nCores <- as.integer(nCores)
    if (nCores < 1) {
        stop("Check input, nCores must be a positive integer")
    }

    # Handle default BPParams
    BPPARAM <- .resolveBPPARAM(BPPARAM, nCores)

    # Initialise parameters from object. @ROI is always the cache / disk-read
    # envelope (a single concept, not a pair of past-vs-current bounds).
    # @uROI is the fit/integration window when useUROI=TRUE, otherwise fit
    # falls back to @ROI too.
    use_uROI <- useUROI(object)
    use_FIR <- useFIR(object)
    file_paths <- filepath(object)
    cacheROI <- ROI(object)
    if (use_uROI) {
        targetFeatTable <- uROI(object)
    } else {
        targetFeatTable <- ROI(object)
    }
    if (use_FIR) {
        input_FIR <- FIR(object)
    } else {
        input_FIR <- NULL
    }

    # Output parameters
    if (verbose & isAnnotated(object)) {
        message("!! Data was already annotated, results will be overwritten !!")
    }
    if (verbose) {
        message("Processing ", nbCompounds(object), " compounds in ",
            nbSamples(object), " samples:")
        message("  uROI:\t", use_uROI)
        message("  FIR:\t", use_FIR)
    }

    return(list(file_paths=file_paths, targetFeatTable=targetFeatTable,
                cacheROI=cacheROI,
                input_FIR=input_FIR, BPPARAMObject=BPPARAM))
}


## Collect, process and reorder results
parallelAnnotation_process <- function(allFilesRes, object, verbose) {
    # identify annotations that failed
    fail_status <- unlist(lapply(allFilesRes,
        function(x) {x$failure}), use.names = TRUE)
    failures <- !is.na(fail_status)
    names(failures) <- NULL
    fail_table <- data.frame(matrix(c(names(fail_status)[failures],
        fail_status[failures]), ncol = 2, byrow = FALSE,
        dimnames = list(c(), c("file", "error"))), stringsAsFactors = FALSE)
    # message failures
    if ((sum(failures) != 0) & verbose) {
        message("----------------")
        message(sum(failures), " file(s) failed to process:\n",
            paste0(utils::capture.output(fail_table), collapse = "\n")) }
    allFilesRes <- allFilesRes[!failures]
    # reshape the output object to match (remove failed samples)
    outObject <- object[!failures, ]
    # unlist result into final object (if there is a minimum of 1 file left)
    if (sum(!failures) > 0) {
        # acquisitionTime and TIC (prior values of files served from the cache
        # are already in the results, see parallelAnnotation_parallelHelper)
        outObject@acquisitionTime <- vapply(allFilesRes, function(x) {
            as.character(x$acquTime)}, FUN.VALUE = character(1))
        outObject@TIC <- vapply(allFilesRes, function(x) {
            as.numeric(x$TIC)}, FUN.VALUE = numeric(1))
        # peakTables (all columns but cpdID and cpdName)
        outObject@peakTables <- lapply(allFilesRes,
            function(x) {x$peakTable[, !names(x$peakTable) %in%
                c("cpdID", "cpdName")] })
        # dataPoints
        outObject@dataPoints <- lapply(allFilesRes,function(x){x$ROIsDataPoint})
        # peakFit
        outObject@peakFit <- lapply(allFilesRes, function(x) { x$curveFit })
        # isAnnotated
        outObject@isAnnotated <- TRUE
    } else { # All files failed
        if (verbose) { message("No file left in the object!") }
    }
    # reorder results by acquisition date if available
    if (sum(is.na(acquisitionTime(outObject))) == 0) {
        if (verbose) {
            message("Annotation object reordered by sample acquisition date") }
        outObject <- outObject[order(acquisitionTime(outObject)), ]
    } else {
        if (verbose) {
            message('Annotation object cannot be reordered by sample ',
                    'acquisition date') }
    }
    return(list(outObject=outObject, fail_table=fail_table)) }


# -----------------------------------------------------------------------------
# Cache of extracted data (@dataPoints)
#
# Each compound's cached data.frame is stamped with the rt / mz window it was
# extracted at (attribute "extractionBounds"). The cache of a compound is valid
# when that stamp equals the bounds of its @ROI: the position of the data
# points is never inspected, so sparse or empty data does not force a disk
# read, while any change of the @ROI bounds does. Data without a stamp is not
# valid and is read again.

# Names of the bounds making an extraction window
cache_boundsCols <- c("rtMin", "rtMax", "mzMin", "mzMax")


# TRUE if a stamp equals a set of bounds (named numeric, cache_boundsCols)
cache_stampMatches <- function(stamp, extBounds) {
    if (!is.numeric(stamp) || !all(cache_boundsCols %in% names(stamp))) {
        return(FALSE)
    }
    isTRUE(all(stamp[cache_boundsCols] == extBounds[cache_boundsCols]))
}


# Per-compound validity of the cached data of a file (a list of data.frame,
# one per row of `extBounds`) against `extBounds` (the @ROI). Returns a
# logical vector with one value per compound; all FALSE if the list is
# missing or does not hold one entry per compound.
cache_validCompounds <- function(cachedDataPoints, extBounds) {
    nCpd <- nrow(extBounds)
    if (!is.list(cachedDataPoints) || length(cachedDataPoints) != nCpd) {
        return(rep(FALSE, nCpd))
    }
    boundsMat <- as.matrix(extBounds[, cache_boundsCols, drop = FALSE])
    vapply(seq_len(nCpd), function(i) {
        df <- cachedDataPoints[[i]]
        is.data.frame(df) &&
            cache_stampMatches(attr(df, "extractionBounds", exact = TRUE),
                                boundsMat[i, ])
    }, FUN.VALUE = logical(1))
}


# Stamp each compound's data.frame with the window it covers (one row of
# `extBounds` per compound). With onlyUnstamped = TRUE an existing stamp is
# kept.
cache_setExtractionBounds <- function(ROIsDataPoint, extBounds,
                                        onlyUnstamped = FALSE) {
    if (!is.list(ROIsDataPoint) || length(ROIsDataPoint) != nrow(extBounds)) {
        return(ROIsDataPoint)
    }
    boundsMat <- as.matrix(extBounds[, cache_boundsCols, drop = FALSE])
    for (i in seq_along(ROIsDataPoint)) {
        df <- ROIsDataPoint[[i]]
        if (!is.data.frame(df)) { next }
        if (onlyUnstamped &&
            !is.null(attr(df, "extractionBounds", exact = TRUE))) { next }
        attr(ROIsDataPoint[[i]], "extractionBounds") <- boundsMat[i, ]
    }
    return(ROIsDataPoint)
}


# Stamp data assigned to @dataPoints by the user (constructor, `dataPoints<-`)
# with the current ROI: assigning data states that it corresponds to the
# object as it stands. Data already carrying a stamp keeps it; with
# warnStale = TRUE a warning reports stamps that differ from the ROI (these
# windows will be read from disk at the next annotation).
cache_stampAssigned <- function(dataPoints, ROI, warnStale = FALSE) {
    nStale <- 0
    for (s in seq_along(dataPoints)) {
        if (!is.list(dataPoints[[s]])) { next }
        dataPoints[[s]] <- cache_setExtractionBounds(dataPoints[[s]], ROI,
                                                    onlyUnstamped = TRUE)
        if (warnStale && (length(dataPoints[[s]]) == nrow(ROI))) {
            nStale <- nStale +
                sum(!cache_validCompounds(dataPoints[[s]], ROI))
        }
    }
    if (nStale > 0) {
        warning("dataPoints: ", nStale, " compound window(s) were extracted ",
            "at bounds that differ from the current ROI; they will be read ",
            "again from disk at the next annotation")
    }
    return(dataPoints)
}


# ROI bounds the cached data of each compound was extracted at (first sample
# with a stamp), one row per compound; NA when unknown
cache_extractionROI <- function(object) {
    out <- matrix(NA_real_, nrow = nbCompounds(object), ncol = 4,
                    dimnames = list(NULL, cache_boundsCols))
    for (ROIsDataPoint in object@dataPoints) {
        for (i in which(is.na(out[seq_along(ROIsDataPoint), "rtMin"]))) {
            stamp <- attr(ROIsDataPoint[[i]], "extractionBounds", exact = TRUE)
            if (!is.null(stamp)) { out[i, ] <- stamp[cache_boundsCols] }
        }
    }
    return(as.data.frame(out))
}


# Limit each window (uROI or FIR, one row per compound) to its ROI. A window
# with no overlap with its ROI is set to the ROI bounds
limitWindowToROI <- function(window, ROI) {
    for (dim in c("rt", "mz")) {
        minCol <- paste0(dim, "Min"); maxCol <- paste0(dim, "Max")
        newMin <- pmax(window[[minCol]], ROI[[minCol]])
        newMax <- pmin(window[[maxCol]], ROI[[maxCol]])
        apart <- (newMin > newMax) %in% TRUE
        newMin[apart] <- ROI[[minCol]][apart]
        newMax[apart] <- ROI[[maxCol]][apart]
        window[[minCol]] <- newMin
        window[[maxCol]] <- newMax
    }
    return(window)
}


# When uROI is the integration window and is not contained in ROI:
# - if ROI was changed since the data was extracted and uROI was inside the
#   previous ROI, the user narrowed (or moved) ROI: uROI is limited to ROI
# - otherwise the user asked for a uROI outside of ROI: ROI (the extraction
#   envelope) becomes that uROI
# The cached data of these compounds no longer matches ROI and is read again
# from disk.
parallelAnnotation_syncROI <- function(object, verbose) {
    if (!useUROI(object) || (nbCompounds(object) == 0)) { return(object) }
    uROI <- object@uROI
    defined <- rowSums(is.na(uROI[, cache_boundsCols, drop = FALSE])) == 0
    outside <- defined & !.boundsContains(outer = object@ROI, inner = uROI)
    if (!any(outside)) { return(object) }

    previous <- cache_extractionROI(object)
    changed <- rowSums(previous != object@ROI[, cache_boundsCols]) > 0
    narrowed <- outside & (changed %in% TRUE) &
        .boundsContains(outer = previous, inner = uROI)
    if (any(narrowed)) {
        object@uROI[narrowed, ] <- limitWindowToROI(uROI[narrowed, ],
                                                    object@ROI[narrowed, ])
        if (verbose) {
            message("  ROI changed and no longer contains uROI for ",
                sum(narrowed), " compound(s): uROI limited to ROI") }
    }
    extended <- outside & !narrowed
    if (any(extended)) {
        cols <- c("rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax")
        object@ROI[extended, cols] <- uROI[extended, cols]
        if (verbose) {
            message("  uROI is not contained in ROI for ", sum(extended),
                " compound(s): ROI set to uROI, data will be read from disk")
        }
    }
    return(object)
}


# Run parallelAnnotation on a compound-wise subset and merge results back into
# the full-width input `object`. `j` is an integer vector of compound column
# positions (strict subset of seq_len(nbCompounds(object))). Unselected rows
# of @peakTables/@peakFit/@dataPoints are preserved from `object`. Samples
# that fail during the sub-run are kept with all their previous results (the
# other compounds did not need a refit) and are reported in the failures.
parallelAnnotation_compoundSubset <- function(object, j, BPPARAM, nCores,
    getAcquTime, centroided, curveModel, verbose, ...) {
    sub <- object[, j]
    subRes <- peakPantheR_parallelAnnotation(sub, BPPARAM = BPPARAM,
        nCores = nCores, getAcquTime = getAcquTime, centroided = centroided,
        curveModel = curveModel, verbose = verbose, compounds = NULL, ...)
    sub_out <- subRes$annotation
    fail_table <- subRes$failures

    # All samples failed: return original object unchanged
    if (nbSamples(sub_out) == 0L) {
        return(list(annotation = object, failures = fail_table))
    }

    # position of each sample in the sub-run (reordered by acquisition date,
    # NA if the sample failed)
    full_out <- object
    subIdx <- match(filepath(object), filepath(sub_out))

    # Overwrite rows `j` of per-sample peakTables / peakFit / dataPoints. TIC
    # and acquisitionTime are whole-file quantities, taken from the sub-run
    for (s in which(!is.na(subIdx))) {
        k <- subIdx[s]
        full_out@peakTables[[s]][j, ] <- sub_out@peakTables[[k]]
        full_out@peakFit[[s]][j] <- sub_out@peakFit[[k]]
        if (!is.null(full_out@dataPoints[[s]])) {
            full_out@dataPoints[[s]][j] <- sub_out@dataPoints[[k]]
        }
        full_out@TIC[s] <- sub_out@TIC[k]
        full_out@acquisitionTime[s] <- sub_out@acquisitionTime[k]
    }
    # ROI and uROI of the refit compounds (see parallelAnnotation_syncROI)
    full_out@ROI[j, ] <- sub_out@ROI
    full_out@uROI[j, ] <- sub_out@uROI

    # reorder by acquisition date if available, as for a full annotation
    if (!anyNA(acquisitionTime(full_out))) {
        full_out <- full_out[order(acquisitionTime(full_out)), ]
    }

    validObject(full_out)
    return(list(annotation = full_out, failures = fail_table))
}


# Resolve a `compounds` selector (character cpdID values) to integer positions
# within `ids`. Returns NULL when `compounds` is NULL (signals "no filter").
# Errors on: non-character `compounds`, empty character vector, duplicated
# `ids`, or any value in `compounds` not found in `ids`. Duplicated entries
# in `compounds` are silently deduplicated, preserving first-seen order.
resolve_compound_selector <- function(compounds, ids) {
    if (is.null(compounds)) { return(NULL) }
    if (!is.character(compounds)) {
        stop("Check input, 'compounds' must be a character vector of cpdID ",
            "values (or NULL); got ", class(compounds)[1])
    }
    if (length(compounds) == 0L) {
        stop("Check input, 'compounds' must contain at least one cpdID ",
            "when not NULL")
    }
    if (anyDuplicated(ids) > 0L) {
        dup <- unique(ids[duplicated(ids)])
        stop("Check input, cpdID must be unique to select by cpdID; ",
            "duplicated IDs: ", paste(dup, collapse = ", "))
    }
    compounds <- unique(compounds)
    unknown <- setdiff(compounds, ids)
    if (length(unknown) > 0L) {
        stop("Check input, unknown cpdID(s) in 'compounds': ",
            paste(unknown, collapse = ", "))
    }
    match(compounds, ids)
}


# Build the per-file cache entries: the single place deciding whether a file
# is served from the cache or read from disk. Returns a list of length
# nbSamples(object), each element a list with:
#   $dataPoints  cached EIC data to reuse, one entry per compound, with NULL
#                for the compounds whose window must be read from disk; or
#                NULL when no compound can be reused (read the whole file)
#   $TIC         prior @TIC of the file (NA if the object is not annotated)
#   $acquTime    prior @acquisitionTime of the file (NA if not annotated)
# TIC and acquisition time are whole-file values that a cached refit cannot
# recompute; parallelAnnotation_wholeFileValues() uses the prior ones.
#
# The envelope for the cache is always `object@ROI`: a compound is reused when
# the stamp of its cached data equals its @ROI bounds, see
# cache_validCompounds(). Only the windows of the other compounds are read.
build_parallelAnnotation_cache <- function(object, cacheROI, verbose){
    nFiles <- length(filepath(object))
    cacheList <- vector("list", nFiles)
    annotated <- isAnnotated(object)
    anyHit <- FALSE
    for (i in seq_len(nFiles)) {
        entry <- list(dataPoints = NULL, TIC = NA_real_,
                        acquTime = NA_character_)
        if (annotated) {
            entry$TIC <- object@TIC[i]
            entry$acquTime <- object@acquisitionTime[i]
            cachedDataPoints <- if (length(object@dataPoints) >= i) {
                object@dataPoints[[i]] } else { NULL }
            valid <- cache_validCompounds(cachedDataPoints, cacheROI)
            if (any(valid)) {
                cachedDataPoints[!valid] <- list(NULL)
                entry$dataPoints <- cachedDataPoints
                anyHit <- TRUE
            }
            if (verbose && !is.null(cachedDataPoints) && !all(valid)) {
                message("  cached EIC data does not match ROI for ",
                    sum(!valid), "/", length(valid), " window(s), reading ",
                    "from disk: ", basename(filepath(object)[i]))
            }
        }
        cacheList[[i]] <- entry
    }
    if (verbose && anyHit) {
        message("  (reusing cached EIC data where valid)")
    }
    return(cacheList)
}


# Whole-file values (TIC, acquisition time) of a peakPantheR_singleFileSearch()
# result, completed from the cache entry of the file:
#   - TIC: the prior value when the file was served from the cache (not read)
#   - acquTime: the prior value when none was obtained in this run (cache hit,
#     getAcquTime = FALSE, or not available in the file)
parallelAnnotation_wholeFileValues <- function(fileResult, cacheEntry) {
    if (is.null(cacheEntry)) { return(fileResult) }
    if (!is.null(cacheEntry$dataPoints)) {
        fileResult$TIC <- cacheEntry$TIC
    }
    if (is.na(fileResult$acquTime) && !is.null(cacheEntry$acquTime)) {
        fileResult$acquTime <- cacheEntry$acquTime
    }
    return(fileResult)
}
