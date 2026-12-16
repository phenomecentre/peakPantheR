## Test helper: remove the extraction window stamp (attribute
## "extractionBounds") carried by each compound's data.frame in @dataPoints,
## to compare the data itself with data built by hand
unstampDataPoints <- function(dataPoints) {
    lapply(dataPoints, function(spl) {
        if (!is.list(spl)) { return(spl) }
        lapply(spl, function(df) {
            attr(df, "extractionBounds") <- NULL
            df
        })
    })
}
