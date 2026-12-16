context('peakPantheRAnnotation_annotationParamsDiagnostic-method()')

## Test the annotation parameters diagnostic

skip_if_not_installed('faahKO',  minimum_version = '1.18.0')
library(faahKO)

## Input data
# spectraPaths
input_spectraPaths  <- c(system.file('cdf/KO/ko15.CDF', package = "faahKO"),
                         system.file('cdf/KO/ko16.CDF', package = "faahKO"),
                         system.file('cdf/KO/ko18.CDF', package = "faahKO"))

# targetFeatTable
input_targetFeatTable     <- data.frame(matrix(vector(), 2, 8, dimnames=list(c(), c("cpdID", "cpdName", "rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax"))), stringsAsFactors=FALSE)
input_targetFeatTable[1,] <- c("ID-1", "Cpd 1", 3310., 3344.888, 3390., 522.194778, 522.2, 522.205222)
input_targetFeatTable[2,] <- c("ID-2", "Cpd 2", 3280., 3385.577, 3440., 496.195038, 496.2, 496.204962)
input_targetFeatTable[,c(3:8)] <- vapply(input_targetFeatTable[,c(3:8)], as.numeric, FUN.VALUE=numeric(2))

# FIR
input_FIR     <- data.frame(matrix(vector(), 2, 4, dimnames=list(c(), c("rtMin", "rtMax", "mzMin", "mzMax"))), stringsAsFactors=FALSE)
input_FIR[1,] <- c(1., 2., 3., 4.)
input_FIR[2,] <- c(5., 6., 7., 8.)

# uROI
input_uROI      <- data.frame(matrix(vector(), 2, 6, dimnames=list(c(), c("rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax"))), stringsAsFactors=FALSE)
input_uROI[1,]  <- c(9., 10., 11., 12., 13., 14.)
input_uROI[2,]  <- c(15., 16., 17., 18., 19., 20.)

# TICs
input_TIC <- c(2410533091, 2524040155, 2332817115)

# cpdMetadata
input_cpdMetadata     <- data.frame(matrix(data=c('a','b',1,2), nrow=2, ncol=2, dimnames=list(c(),c('testcol1','testcol2')), byrow=FALSE), stringsAsFactors=FALSE)

# spectraMetadata
input_spectraMetadata <- data.frame(matrix(data=c('c','d','e',3,4,5), nrow=3, ncol=2, dimnames=list(c(),c('testcol1','testcol2')), byrow=FALSE), stringsAsFactors=FALSE)

# acquisitionTime
input_acquisitionTime <- c(as.character(Sys.time()), as.character(Sys.time()+900), as.character(Sys.time()+1800))

# peakTables
# 1
peakTable1     <- data.frame(matrix(vector(), 2, 16, dimnames=list(c(), c("found", "rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax", "peakArea", "peakAreaRaw", "maxIntMeasured", "maxIntPredicted", "is_filled", "ppm_error", "rt_dev_sec", "tailingFactor", "asymmetryFactor"))),stringsAsFactors=FALSE)
peakTable1[1,] <- c(TRUE, 3309.7589296586070, 3346.8277590361445, 3385.4098874628098, 522.194778, 522.20001220703125, 522.205222, 26133726.6811244078, 26133726, 889280, 901015.80529226747, FALSE, 0.023376160866574614, 1.93975903614455092, 1.0153573486330891, 1.0268238825675249)
peakTable1[2,] <- c(TRUE, 3345.3766648628907, 3386.5288072289159, 3428.2788374983961, 496.20001220703125, 496.20001220703125, 496.20001220703125, 35472141.3330242932, 35472141, 1128960, 1113576.69008227298, FALSE, 0.024601030353423384, 0.95180722891564074, 1.0053782620427065, 1.0093180792278085)
peakTable1[,c(1,12)]       <- sapply(peakTable1[,c(1,12)], as.logical)
peakTable1[,c(2:11,13:16)] <- sapply(peakTable1[,c(2:11,13:16)], as.numeric)
# 2
peakTable2     <- data.frame(matrix(vector(), 2, 16, dimnames=list(c(), c("found", "rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax", "peakArea", "peakAreaRaw", "maxIntMeasured", "maxIntPredicted", "is_filled", "ppm_error", "rt_dev_sec", "tailingFactor", "asymmetryFactor"))),stringsAsFactors=FALSE)
peakTable2[1,] <- c(TRUE, 3326.1063495851854, 3365.102, 3407.2726475892355, 522.194778, 522.20001220703125, 522.205222, 24545301.622835573, 24545301, 761664, 790802.2209998488, FALSE, 0.023376160866574614, 0.2139999999999, 1.0339153786516375, 1.0630802030537212)
peakTable2[2,] <- c(TRUE, 3365.0238566258713, 3405.791, 3453.4049569205681, 496.195038, 496.20001220703125, 496.204962, 37207579.286265120, 37207579, 1099264, 1098720.2929832144, FALSE, 0.024601030353423384, 20.2139999999999, 1.0839602450900523, 1.1717845972583161)
peakTable2[,c(1,12)]       <- sapply(peakTable2[,c(1,12)], as.logical)
peakTable2[,c(2:11,13:16)] <- sapply(peakTable2[,c(2:11,13:16)], as.numeric)
# 3
peakTable3     <- data.frame(matrix(vector(), 2, 16, dimnames=list(c(), c("found", "rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax", "peakArea", "peakAreaRaw", "maxIntMeasured", "maxIntPredicted", "is_filled", "ppm_error", "rt_dev_sec", "tailingFactor", "asymmetryFactor"))),stringsAsFactors=FALSE)
peakTable3[1,] <- c(TRUE, 3333.8625894557053, 3368.233, 3407.4362838927614, 522.194778, 522.20001220703125, 522.205222, 21447174.404490683, 21447174, 758336, 765009.9805796633, FALSE, 0.023376160866574614, 23.345000000000255, 1.0609102044546637, 1.1155310457756928)
peakTable3[2,] <- c(TRUE, 3373.3998828113113, 3413.4952530120481, 3454.4490330927388, 496.195038, 496.20001220703125, 496.204962, 35659353.614476241, 35659353, 1149440, 1145857.7611069249, TRUE, 0.024601030353423384, 27.918253012047899, 1.0081407426394933, 1.0143315197994494)
peakTable3[,c(1,12)]       <- sapply(peakTable3[,c(1,12)], as.logical)
peakTable3[,c(2:11, 13:16)] <- sapply(peakTable3[,c(2:11,13:16)], as.numeric)
input_peakTables <- list(peakTable1, peakTable2, peakTable3)
# peakFit
# 1
cFit1.1         <- list(amplitude=162404.8057918259, center=3341.888, sigma=0.078786133031045896, gamma=0.0018336101984172684, fitStatus=2, curveModel="skewedGaussian")
class(cFit1.1)  <- 'peakPantheR_curveFit'
cFit1.2         <- list(amplitude=199249.10572753669, center=3382.577, sigma=0.074904415304607966, gamma=0.0011471899372353885, fitStatus=2, curveModel="skewedGaussian")
class(cFit1.2)  <- 'peakPantheR_curveFit'
# 2
cFit2.1         <- list(amplitude=124090.83425474487, center=3359.102, sigma=0.071061541060964212, gamma=0.0018336072657203239, fitStatus=2, curveModel="skewedGaussian")
class(cFit2.1)  <- 'peakPantheR_curveFit'
cFit2.2         <- list(amplitude=151407.23415130575, center=3399.791, sigma=0.063753866057052563, gamma=0.001676782834598999, fitStatus=2, curveModel="skewedGaussian")
class(cFit2.2)  <- 'peakPantheR_curveFit'
# 3
cFit3.1         <- list(amplitude=122363.51256736703, center=3362.233, sigma=0.075489598945304492, gamma=0.0025160536725299734, fitStatus=2, curveModel="skewedGaussian")
class(cFit3.1)  <- 'peakPantheR_curveFit'
cFit3.2         <- list(amplitude=204749.86097918145, center=3409.182, sigma=0.075731781812843249, gamma=0.0013318670577834328, fitStatus=2, curveModel="skewedGaussian")
class(cFit3.2)  <- 'peakPantheR_curveFit'
input_peakFit   <- list(list(cFit1.1, cFit1.2), list(cFit2.1, cFit2.2), list(cFit3.1, cFit3.2))

# dataPoint
tmp_raw_data1  	  <- MSnbase::readMSData(input_spectraPaths[1], centroided=TRUE, mode='onDisk')
ROIDataPoints1    <- extractSignalRawData(tmp_raw_data1, rt=input_targetFeatTable[,c('rtMin','rtMax')], mz=input_targetFeatTable[,c('mzMin','mzMax')], verbose=FALSE)
tmp_raw_data2  	  <- MSnbase::readMSData(input_spectraPaths[2], centroided=TRUE, mode='onDisk')
ROIDataPoints2    <- extractSignalRawData(tmp_raw_data2, rt=input_targetFeatTable[,c('rtMin','rtMax')], mz=input_targetFeatTable[,c('mzMin','mzMax')], verbose=FALSE)
tmp_raw_data3  	  <- MSnbase::readMSData(input_spectraPaths[3], centroided=TRUE, mode='onDisk')
ROIDataPoints3    <- extractSignalRawData(tmp_raw_data3, rt=input_targetFeatTable[,c('rtMin','rtMax')], mz=input_targetFeatTable[,c('mzMin','mzMax')], verbose=FALSE)
input_dataPoints  <- list(ROIDataPoints1, ROIDataPoints2, ROIDataPoints3)

# Object, fully filled
filledAnnotation        <- peakPantheRAnnotation(spectraPaths=input_spectraPaths, targetFeatTable=input_targetFeatTable, FIR=input_FIR, uROI=input_uROI, useFIR=TRUE, uROIExist=TRUE, useUROI=TRUE, cpdMetadata=input_cpdMetadata, spectraMetadata=input_spectraMetadata, acquisitionTime=input_acquisitionTime, TIC=input_TIC, peakTables=input_peakTables, dataPoints=input_dataPoints, peakFit=input_peakFit, isAnnotated=TRUE)



test_that('Object not annotated is returned untouched, verbose', {
  # input
  notAnnotated      <- peakPantheRAnnotation(spectraPaths=input_spectraPaths, targetFeatTable=input_targetFeatTable)
  
  # expected
  expected_message  <- c("Warning: the object has not been annotated, return the object untouched\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(notAnnotated, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, notAnnotated)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 1)
  expect_equal(result_diagnostic$messages, expected_message)
})

test_that('uROIExist (min/max found peaks, rt mz kept), useFIR (median found peaks), verbose', {
  # input
  input_annotation  <- filledAnnotation
  
  # expected
  expected_annotation <- filledAnnotation
  # uROI limits recalculated and clamped to ROI, rt and mz kept
  expected_annotation@uROI[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3310., 3390., 522.194778, 522.205222)
  expected_annotation@uROI[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3337.376664862891, 3440., 496.195038, 496.204962)
  # FIR recalculated and clamped to ROI (cpd 2 is filled in sample 3, not used)
  expected_annotation@FIR[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3326.1063495851854, 3390., 522.194778, 522.205222)
  expected_annotation@FIR[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3355.200260744381, 3440., 496.197525103515625, 496.202487103515625)
  expected_message  <- c("uROI will be set as mimimum/maximum of found peaks (+/-5% of ROI in retention time)\n", "FIR will be calculated as the median of found \"rtMin\",\"rtMax\",\"mzMin\",\"mzMax\"\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, expected_annotation)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 2)
  expect_equal(result_diagnostic$messages, expected_message)
})

test_that('no uROIExist (min/max found peaks), useFIR (median found peaks), verbose', {
  # uROIExist set to FALSE, so uROI will be set with min/max found peak (rt +/-5% ROI width), uROI rt mz set to ROI rt mz, uROIExist set to TRUE
  
  # input
  input_annotation            <- filledAnnotation
  input_annotation@uROIExist  <- FALSE
  
  # expected
  expected_annotation         <- filledAnnotation
  expected_annotation@uROI[ ,c('rt','mz')]                        <- filledAnnotation@ROI[,c('rt','mz')]
  # uROI is clamped to ROI (the cache / extraction envelope): cpd 1 rtMin and rtMax, cpd 2 rtMax fall outside and are set to the ROI edge
  expected_annotation@uROI[1,c('rtMin','rtMax','mzMin','mzMax')]  <- c(3310., 3390., 522.194778, 522.205222)
  expected_annotation@uROI[2,c('rtMin','rtMax','mzMin','mzMax')]  <- c(3337.376664862891, 3440., 496.195038, 496.204962)
  # FIR recalculated and clamped to ROI (cpd 2 is filled in sample 3, not used)
  expected_annotation@FIR[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3326.1063495851854, 3390., 522.194778, 522.205222)
  expected_annotation@FIR[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3355.200260744381, 3440., 496.197525103515625, 496.202487103515625)
  expected_message            <- c("uROI will be set as mimimum/maximum of found peaks (+/-5% of ROI in retention time)\n", "FIR will be calculated as the median of found \"rtMin\",\"rtMax\",\"mzMin\",\"mzMax\"\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, expected_annotation)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 2)
  expect_equal(result_diagnostic$messages, expected_message)
})

test_that('uROIExist (min/max found peaks, rt mz kept), no useFIR (median found peaks), verbose', {
  # useFIR set to FALSE, so FIR will be calculated as median
  
  # input
  input_annotation          <- filledAnnotation
  input_annotation@useFIR   <- FALSE
  
  # expected
  expected_annotation         <- filledAnnotation
  # uROI limits recalculated and clamped to ROI, rt and mz kept
  expected_annotation@uROI[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3310., 3390., 522.194778, 522.205222)
  expected_annotation@uROI[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3337.376664862891, 3440., 496.195038, 496.204962)
  # FIR is clamped to ROI (the cache / extraction envelope): both median rtMax fall outside and are set to the ROI rtMax
  expected_annotation@FIR[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3326.1063495851854, 3390., 522.194778, 522.205222)
  expected_annotation@FIR[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3355.200260744381, 3440., 496.197525103515625, 496.202487103515625)
  expected_annotation@useFIR  <- FALSE
  expected_message            <- c("uROI will be set as mimimum/maximum of found peaks (+/-5% of ROI in retention time)\n", "FIR will be calculated as the median of found \"rtMin\",\"rtMax\",\"mzMin\",\"mzMax\"\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, expected_annotation)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 2)
  expect_equal(result_diagnostic$messages, expected_message)
})

test_that('no peaks found for cpd 2, uROIExist (replacement from ROI), no useFIR (median and replacement from uROI), verbose and no verbose', {
  # useFIR set to FALSE, so FIR will be calculated as median, no peaks for cpd 2 so use uROI that are reset to ROI limits
  # add NAs to cpd 1 to check na.rm=TRUE
  
  # input
  input_annotation          <- filledAnnotation
  input_annotation@useFIR   <- FALSE
  # uROI of cpd 2 inside ROI (uROI is the replacement when no peaks are found)
  input_annotation@uROI[2,c('rtMin','rt','rtMax','mzMin','mz','mzMax')] <- c(3290., 3385.577, 3430., 496.196, 496.2, 496.204)
  # no data found for cpd 2
  input_annotation@peakTables[[1]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  input_annotation@peakTables[[2]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  input_annotation@peakTables[[3]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  # NA for cpd 1, change FIR
  input_annotation@peakTables[[2]][1,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  
  # expected
  expected_annotation             <- filledAnnotation
  expected_annotation@peakTables  <- input_annotation@peakTables
  expected_annotation@uROI        <- input_annotation@uROI
  # uROI limits recalculated and clamped to ROI, rt and mz kept
  expected_annotation@uROI[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3310., 3390., 522.194778, 522.205222)
  expected_annotation@uROI[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3280., 3440., 496.195038, 496.204962)
  # FIR is clamped to ROI (the cache / extraction envelope): cpd 1 median rtMax falls outside and is set to the ROI rtMax
  expected_annotation@FIR[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3321.8107595571564, 3390., 522.194778, 522.205222)
  expected_annotation@FIR[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3280., 3440., 496.195038, 496.204962)
  expected_annotation@useFIR      <- FALSE
  expected_message                <- c("uROI will be set as mimimum/maximum of found peaks (+/-5% of ROI in retention time)\n", "uROI min rtMin which are NA are replaced with ROI rtMin\n", "uROI max rtMax which are NA are replaced with ROI rtMax\n", "uROI min mzMin which are NA are replaced ROI mzMin\n", "uROI max mzMax which are NA are replaced ROI mzMax\n", "FIR will be calculated as the median of found \"rtMin\",\"rtMax\",\"mzMin\",\"mzMax\"\n", "FIR median rtMin which are NA are replaced with uROI rtMin\n", "FIR median rtMax which are NA are replaced with uROI rtMax\n", "FIR median mzMin which are NA are replaced uROI mzMin\n", "FIR median mzMax which are NA are replaced uROI mzMax\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, expected_annotation)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 10)
  expect_equal(result_diagnostic$messages, expected_message)
  
  
  ## No verbose
  result_diagnostic2 <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=FALSE))
  expect_equal(length(result_diagnostic2$messages), 0)
})

test_that('no peaks found for cpd 2, no uROIExist (min/max and replacement from ROI), useFIR (median found peaks) verbose and no verbose', {
  # uROIExist set to FALSE, so uROI will be calculated as min/max of peaks found, no peaks for cpd 2 so use ROI
  # add NAs to cpd 1 to check na.rm=TRUE
  
  # input
  input_annotation              <- filledAnnotation
  input_annotation@uROIExist    <- FALSE
  # no data found for cpd 2
  input_annotation@peakTables[[1]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  input_annotation@peakTables[[2]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  input_annotation@peakTables[[3]][2,c('rtMin', 'rtMax', 'mzMin', 'mzMax')] <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA), as.numeric(NA))
  # NA for cpd 1, change FIR
  input_annotation@peakTables[[1]][1,c('rtMin', 'mzMin', 'mzMax')]  <- c(as.numeric(NA), as.numeric(NA), as.numeric(NA))
  input_annotation@peakTables[[3]][1,c('rtMax')]                    <- c(as.numeric(NA))
  
  # expected
  expected_annotation             <- filledAnnotation
  expected_annotation@peakTables  <- input_annotation@peakTables
  # uROI is clamped to ROI (the cache / extraction envelope): cpd 1 rtMax falls outside and is set to the ROI rtMax
  expected_annotation@uROI[1,c('rtMin','rt','rtMax','mzMin','mz','mzMax')] <- c(3322.10635, 3344.888, 3390., 522.194778, 522.2, 522.205222)
  expected_annotation@uROI[2,c('rtMin','rt','rtMax','mzMin','mz','mzMax')] <- c(3280., 3385.577, 3440., 496.195038, 496.2, 496.204962)
  expected_annotation@uROIExist   <- TRUE
  # FIR recalculated and clamped to ROI (cpd 2 is filled in sample 3, not used)
  expected_annotation@FIR[1,c('rtMin','rtMax','mzMin','mzMax')] <- c(3329.98446952044535, 3390., 522.194778, 522.205222)
  expected_annotation@FIR[2,c('rtMin','rtMax','mzMin','mzMax')] <- c(3280., 3440., 496.195038, 496.204962)
  expected_message                <- c("uROI will be set as mimimum/maximum of found peaks (+/-5% of ROI in retention time)\n", "uROI min rtMin which are NA are replaced with ROI rtMin\n", "uROI max rtMax which are NA are replaced with ROI rtMax\n", "uROI min mzMin which are NA are replaced ROI mzMin\n", "uROI max mzMax which are NA are replaced ROI mzMax\n", "FIR will be calculated as the median of found \"rtMin\",\"rtMax\",\"mzMin\",\"mzMax\"\n", "FIR median rtMin which are NA are replaced with uROI rtMin\n", "FIR median rtMax which are NA are replaced with uROI rtMax\n", "FIR median mzMin which are NA are replaced uROI mzMin\n", "FIR median mzMax which are NA are replaced uROI mzMax\n")
  
  # results
  result_diagnostic <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=TRUE))
  
  # check results
  expect_equal(result_diagnostic$result, expected_annotation)
  
  # check messages
  expect_equal(length(result_diagnostic$messages), 10)
  expect_equal(result_diagnostic$messages, expected_message)
  
  
  ## No verbose
  result_diagnostic2 <- evaluate_promise(annotationParamsDiagnostic(input_annotation, verbose=FALSE))
  expect_equal(length(result_diagnostic2$messages), 0)
})
