#' @title Parse acquisition date from a mzML file
#'
#' @description Extract acquisition date (`'startTimeStamp'``) from a mzML file.
#' In case of failure (or the file is not a \code{mzML}) returns NULL
#'
#' @param mzMLPath (str) path to mzML raw data file
#' @param verbose (bool) if TRUE message progress
#'
#' @return POSIXct or NA
#' 
#' @import XML
getAcquisitionDatemzML <- function(mzMLPath, verbose = TRUE) {
    ## Check input
    mzMLPath <- normalizePath(mzMLPath, mustWork = FALSE)
    # not a mzML extension
    if (tolower(stringr::str_sub(basename(mzMLPath), start = -5)) != ".mzml") {
        if (verbose) { message("Check input, mzMLPath must be a .mzML") }
        return(NA)
    }
    stime <- Sys.time()
    
    ## Parse XML
    acqTime <- tryCatch({
        ## try
        chunkSize <- 200
        nLinesRead <- 0
        mzMLFile <- file(mzMLPath, "r")
        on.exit(close(mzMLFile), add = TRUE)
        while (TRUE) {
            # read the file in chunks of lines
            currentLines <- readLines(mzMLFile, n = chunkSize)
            if (length(currentLines) == 0) {
                if (verbose) {
                    message("startTimeStamp tag not found, mzMLPath is not a",
                            " valid mzML file") }
                return(NA)
            }
            # 2nd line of the file must hold the indexedmzML tag
            if (nLinesRead == 0) {
                if (isFALSE(grepl("<indexedmzML", currentLines[2],
                                    fixed=TRUE))) {
                    if (verbose) {
                    message("Check input, mzMLPath is not a valid mzML file")
                    }
                    return(NA)
                }
            }
            regex1 <-  stringr::str_extract(string = currentLines,
                    pattern = "(?<=startTimeStamp=\")(.*?)(?=\")")
            regex1 <- regex1[!is.na(regex1)]
            if (length(regex1) > 0) {
                acqTime <- strptime(regex1[1], format = "%Y-%m-%dT%H:%M:%S")
                ## Output
                etime <- Sys.time()
                if (verbose) {
                    message("Acquisition date parsed in: ",
                            round(as.double(difftime(etime, stime)), 2),
                    " ", units(difftime(etime, stime)))}
                return(acqTime) }
            nLinesRead <- nLinesRead + length(currentLines) }
    }, error = function(cond) {
        ## catch
        if (verbose) {
            message("Check input, failure while parsing mzMLPath")}
        return(NA)
    })
}
