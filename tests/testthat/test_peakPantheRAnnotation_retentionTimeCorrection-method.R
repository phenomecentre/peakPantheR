context('peakPantheRAnnotation_retentionTimeCorrection')

## Test the output of retention time correction

skip_if_not_installed('faahKO',  minimum_version = '1.18.0')
library(faahKO)

on.exit( tryCatch({ file.remove('./Rplots.pdf') }, error=function(e){ invisible() }, warning=function(w){ invisible() }) )
on.exit( tryCatch({ file.remove('./test_ggsave.png') }, error=function(e){ invisible() }, warning=function(w){ invisible() }) )

## Input data
# spectraPaths
input_spectraPaths  <- c(system.file('cdf/KO/ko15.CDF', package = "faahKO"),
                         system.file('cdf/KO/ko16.CDF', package = "faahKO"),
                         system.file('cdf/KO/ko18.CDF', package = "faahKO"))

# targetFeatTable
input_targetFeatTable     <- data.frame(matrix(vector(), 2, 8, dimnames=list(c(), c("cpdID", "cpdName", "rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax"))), stringsAsFactors=FALSE)
input_targetFeatTable[1,] <- c("ID-1", "Cpd 1", 3310., 3344.888, 3390., 522.194778, 522.2, 522.205222)
input_targetFeatTable[2,] <- c("ID-2", "Cpd 2", 3280., 3385.577, 3440., 496.195038, 496.2, 496.204962)
input_targetFeatTable[,c(3:8)] <- sapply(input_targetFeatTable[,c(3:8)], as.numeric)

# FIR
input_FIR     <- data.frame(matrix(vector(), 2, 4, dimnames=list(c(), c("rtMin", "rtMax", "mzMin", "mzMax"))), stringsAsFactors=FALSE)
input_FIR[1,] <- c(1., 2., 3., 4.)
input_FIR[2,] <- c(5., 6., 7., 8.)

# uROI
input_uROI      <- data.frame(matrix(vector(), 2, 6, dimnames=list(c(), c("rtMin", "rt", "rtMax", "mzMin", "mz", "mzMax"))), stringsAsFactors=FALSE)
input_uROI[1,]  <- c(3330., 3340., 3350., 12., 13., 14.)
input_uROI[2,]  <- c(3370., 3380., 3390., 18., 19., 20.)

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
filledAnnotation  <- peakPantheRAnnotation(spectraPaths=input_spectraPaths, targetFeatTable=input_targetFeatTable, FIR=input_FIR, uROI=input_uROI, useFIR=TRUE, uROIExist=TRUE, useUROI=TRUE, cpdMetadata=input_cpdMetadata, spectraMetadata=input_spectraMetadata, acquisitionTime=input_acquisitionTime, TIC=input_TIC, peakTables=input_peakTables, dataPoints=input_dataPoints, peakFit=input_peakFit, isAnnotated=TRUE)

# Make the measured rt consistent with rt_dev_sec for the expected rt in use
# (rt = expected rt + rt_dev_sec), as in an object annotated at that rt
alignMeasuredRt <- function(annotation, expectedRt) {
  for (i in seq_along(annotation@peakTables)) {
    annotation@peakTables[[i]]$rt <- expectedRt + annotation@peakTables[[i]]$rt_dev_sec
  }
  return(annotation)
}
filledAnnotation  <- alignMeasuredRt(filledAnnotation, input_uROI$rt)


test_that('rt correction on uROI, no plot', {
  # Test if object is modified correctly using uROI (original RT based on useUROI)

  # input
  annotation <- filledAnnotation

  # expected ROI/uROI
  # correctedRt = uROI$rt + mean(rt_dev_sec) (ID-1 drift = 8.499586),
  # so uROI$rt moves toward the observed peak (was `- drift` before — that
  # pushed the red target line away from real peaks).
  expected_uROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI[1,] <- list(rtMin=3340.999586, rt=3348.499586, rtMax=3355.999586, mzMin=12, mz=13, mzMax=14)
  expected_uROI[2,] <- list(rtMin=3380.999586, rt=3388.499586, rtMax=3395.999586, mzMin=18, mz=19, mzMax=20)
  expected_FIR     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR[1,] <- list(rtMin=3340.999586, rtMax=3355.999586, mzMin=3, mzMax=4)
  expected_FIR[2,] <- list(rtMin=3380.999586, rtMax=3395.999586, mzMin=7, mzMax=8)

  # run RT correction
  resultCorrected <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=c('ID-1'), method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=FALSE))

  # check results (output, warnings and messages)
  expect_equal(resultCorrected$result$annotation@uROI, expected_uROI, tolerance=1e-5)
  expect_equal(resultCorrected$result$annotation@FIR,  expected_FIR, tolerance=1e-5)

  # check no plot (only 'annotation' in return)
  expect_equal(length(resultCorrected$result), 1)
})

test_that('rt correction on ROI, no plot', {
  # Test if object is modified correctly using ROI (original RT based on useUROI)

  # input
  annotation         <- alignMeasuredRt(filledAnnotation, input_targetFeatTable$rt)
  annotation@useUROI <- FALSE

  # expected ROI/uROI
  # ROI$rt (3344.888 / 3385.577) + drift (8.499586)
  expected_uROI_useROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI_useROI[1,] <- list(rtMin=3345.887586, rt=3353.387586, rtMax=3360.887586, mzMin=12, mz=13, mzMax=14)
  expected_uROI_useROI[2,] <- list(rtMin=3386.576586, rt=3394.076586, rtMax=3401.576586, mzMin=18, mz=19, mzMax=20)
  expected_FIR_useROI     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR_useROI[1,] <- list(rtMin=3345.887586, rtMax=3360.887586, mzMin=3, mzMax=4)
  expected_FIR_useROI[2,] <- list(rtMin=3386.576586, rtMax=3401.576586, mzMin=7, mzMax=8)

  # run RT correction
  resultCorrected_useROI <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=c('ID-1'), method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=FALSE))

  # check results (output, warnings and messages)
  expect_equal(resultCorrected_useROI$result$annotation@uROI, expected_uROI_useROI, tolerance=1e-5)
  expect_equal(resultCorrected_useROI$result$annotation@FIR,  expected_FIR_useROI, tolerance=1e-5)

  # check no plot (only 'annotation' in return)
  expect_equal(length(resultCorrected_useROI$result), 1)
})

test_that('rt correction plot (uROI)', {
  # test plot is correctly generated

  # input
  annotation <- filledAnnotation

  # expected ROI/uROI (uROI$rt + drift, same as 'rt correction on uROI' test)
  expected_uROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI[1,] <- list(rtMin=3340.999586, rt=3348.499586, rtMax=3355.999586, mzMin=12, mz=13, mzMax=14)
  expected_uROI[2,] <- list(rtMin=3380.999586, rt=3388.499586, rtMax=3395.999586, mzMin=18, mz=19, mzMax=20)
  expected_FIR     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR[1,] <- list(rtMin=3340.999586, rtMax=3355.999586, mzMin=3, mzMax=4)
  expected_FIR[2,] <- list(rtMin=3380.999586, rtMax=3395.999586, mzMin=7, mzMax=8)
  # expected plot properties
  expected_plotFrame <- data.frame(cpdID=character(), cpdName=character(), rt=double(), rt_dev_sec=double(), isReference=character(), correctedRt=double(), predictedRtDrift=double(), stringsAsFactors=FALSE)
  expected_plotFrame[1, ] <- list(cpdID='ID-1', cpdName='Cpd 1', rt=3340, rt_dev_sec=8.499586, isReference='Reference set', correctedRt=3348.499586, predictedRtDrift=8.499586)
  expected_plotFrame[2, ] <- list(cpdID='ID-2', cpdName='Cpd 2', rt=3380, rt_dev_sec=16.361353, isReference='External set', correctedRt=3388.499586, predictedRtDrift=8.499586)

  # run RT correction
  resultCorrected <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=c('ID-1'), method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=TRUE))

  # check both a plot and an annotation are returned
  expect_equal(length(resultCorrected$result), 2)

  # check annotation in results 
  expect_equal(resultCorrected$result$annotation@uROI, expected_uROI, tolerance=1e-5)
  expect_equal(resultCorrected$result$annotation@FIR,  expected_FIR, tolerance=1e-5)

  # check plot
  expect_true(ggplot2::is_ggplot(resultCorrected$result$plot))
  # check plot data
  test_plot_data <- ggplot2::layer_data(resultCorrected$result$plot, 1) 
  expect_equal(test_plot_data$x, expected_plotFrame$rt, tolerance = 1e-6)
  expect_equal(test_plot_data$y, expected_plotFrame$rt_dev_sec, tolerance = 1e-6)
  # check plot structure
  expect_equal(length(resultCorrected$result$plot$layers), 2)
  expect_equal(resultCorrected$result$plot$labels$x, 'Retention time')
  expect_equal(resultCorrected$result$plot$labels$y, 'Retention time deviation')
  expect_is(resultCorrected$result$plot$layers[[1]]$geom, 'GeomPoint')
  expect_is(resultCorrected$result$plot$layers[[2]]$geom, 'GeomLine')
  expect_error(ggplot2::ggsave('./test_ggsave.png', resultCorrected$result$plot), NA)
})

test_that('rt correction no rtCorrectionReferences', {
  # Test if all cpds are as rtCorrectionReferences if set to NULL, not interested in the values themselves

  # input
  annotation <- filledAnnotation[,1]

  # expected ROI/uROI (drift = +8.499586 added to uROI$rt)
  expected_uROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI[1,] <- list(rtMin=3340.999586, rt=3348.499586, rtMax=3355.999586, mzMin=12, mz=13, mzMax=14)
  expected_FIR     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR[1,] <- list(rtMin=3340.999586, rtMax=3355.999586, mzMin=3, mzMax=4)

  # run RT correction
  resultCorrected <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=NULL, method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=FALSE))

  # check results (output, warnings and messages)
  expect_equal(resultCorrected$result$annotation@uROI, expected_uROI, tolerance=1e-5)
  expect_equal(resultCorrected$result$annotation@FIR,  expected_FIR, tolerance=1e-5)

  # check no plot (only 'annotation' in return)
  expect_equal(length(resultCorrected$result), 1)
})

test_that('rt correction referenceTable has NA and targetFeatTable has NA', {
  # Test if compound is excluded due to compound not found in referenceTable

  # input
  annotation <- filledAnnotation
  annotation@peakTables[[1]]$rt_dev_sec[1] <- NA
  annotation@peakTables[[2]]$rt_dev_sec[1] <- NA
  annotation@peakTables[[3]]$rt_dev_sec[1] <- NA

  # expected ROI/uROI: ID-1 excluded (NA), only ID-2 used as reference.
  # Drift = mean(peakTable$rt_dev_sec[ID-2]) = 16.361353.
  # cpd1 preserved (uROI row unchanged, FIR unchanged); cpd2: uROI$rt = 3380 + 16.361353.
  expected_uROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI[1,] <- list(rtMin=3330., rt=3340., rtMax=3350., mzMin=12, mz=13, mzMax=14)
  expected_uROI[2,] <- list(rtMin=3388.861353, rt=3396.361353, rtMax=3403.861353, mzMin=18, mz=19, mzMax=20)
  expected_FIR     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR[1,] <- list(rtMin=1., rtMax=2., mzMin=3, mzMax=4)
  expected_FIR[2,] <- list(rtMin=3388.861353, rtMax=3403.861353, mzMin=7, mzMax=8)

  # expected warnings
  expected_warn <- c('The following references could not be integrated previously and will be excluded: ID-1',
                     'The following compounds could not be integrated previously and will be not be corrected: ID-1')

  # run RT correction
  resultCorrected <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=c('ID-1','ID-2'), method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=FALSE))

  # check results (output, warnings and messages)
  expect_equal(resultCorrected$result$annotation@uROI, expected_uROI, tolerance=1e-5)
  expect_equal(resultCorrected$result$annotation@FIR,  expected_FIR, tolerance=1e-5)
  # check warning
  expect_equal(resultCorrected$warnings,  expected_warn)

  # check no plot (only 'annotation' in return)
  expect_equal(length(resultCorrected$result), 1)
})

test_that('rt correction clamps to ROI, no overlap with ROI is not applied', {
  # corrected windows are clamped to ROI (the cache / extraction envelope);
  # a corrected window fully outside ROI is not applied (warning)

  # input: cpd 1 corrected window crosses ROI rtMax (3390), cpd 2 corrected
  # window starts after ROI rtMax (3440)
  annotation <- filledAnnotation
  annotation@uROI[1, c('rtMin', 'rt', 'rtMax')] <- c(3375., 3385., 3390.)
  annotation@uROI[2, c('rtMin', 'rt', 'rtMax')] <- c(3430., 3440., 3440.)
  annotation <- alignMeasuredRt(annotation, annotation@uROI$rt)

  # expected ROI/uROI (drift = +8.499586)
  # cpd 1: 3385.999586 - 3400.999586 clamped to 3390; cpd 2 unchanged
  expected_uROI     <- data.frame(rtMin=double(), rt=double(), rtMax=double(), mzMin=double(), mz=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_uROI[1,] <- list(rtMin=3385.999586, rt=3393.499586, rtMax=3390., mzMin=12, mz=13, mzMax=14)
  expected_uROI[2,] <- list(rtMin=3430., rt=3440., rtMax=3440., mzMin=18, mz=19, mzMax=20)
  expected_FIR     <- data.frame(rtMin=double(), rtMax=double(), mzMin=double(), mzMax=double(), stringsAsFactors=FALSE)
  expected_FIR[1,] <- list(rtMin=3385.999586, rtMax=3390., mzMin=3, mzMax=4)
  expected_FIR[2,] <- list(rtMin=5., rtMax=6., mzMin=7, mzMax=8)

  # expected warning
  expected_warn <- 'The corrected retention time window does not overlap the ROI and will not be applied for the following compounds: ID-2'

  # run RT correction
  resultCorrected <- evaluate_promise(retentionTimeCorrection(annotation, rtCorrectionReference=c('ID-1'), method='constant', params=list(polynomialOrder=1), robust=TRUE, diagnostic=TRUE))

  # check results (output, warnings and messages)
  expect_equal(resultCorrected$result$annotation@uROI, expected_uROI, tolerance=1e-5)
  expect_equal(resultCorrected$result$annotation@FIR,  expected_FIR, tolerance=1e-5)
  expect_equal(resultCorrected$warnings, expected_warn)
  # windows stay within ROI
  expect_true(all(resultCorrected$result$annotation@uROI$rtMin >= annotation@ROI$rtMin))
  expect_true(all(resultCorrected$result$annotation@uROI$rtMax <= annotation@ROI$rtMax))
  # the diagnostic plot still reports all corrected compounds
  expect_equal(nrow(ggplot2::layer_data(resultCorrected$result$plot, 1)), 2)
})

test_that('rt correction raises errors', {
  # not annotated
  wrong1             <- filledAnnotation
  wrong1@isAnnotated <- FALSE
  msg1               <- 'The retention time correction functionality requires an annotated peakPantheRAnnotation object (annotationObject@isAnnotated = TRUE)'
  expect_error(retentionTimeCorrection(wrong1, rtCorrectionReference=c('ID-1')), msg1, fixed=TRUE)

  # not a valid cpdID
  wrong2             <- filledAnnotation
  msg2               <- 'All compound IDs in rtCorrectionReferences must be present on the annotationObject'
  expect_error(retentionTimeCorrection(wrong2, rtCorrectionReference=c('not a', 'correct cpdID')), msg2, fixed=TRUE)

  # not numeric rtWindowWidth
  wrong3             <- filledAnnotation
  msg3               <- 'rtWindowWidth must be a positive number'
  expect_error(retentionTimeCorrection(wrong3, rtCorrectionReference=c('ID-1'), rtWindowWidth='not a number'), msg3, fixed=TRUE)
  # negative rtWindowWidth
  wrong4             <- filledAnnotation
  msg4               <- 'rtWindowWidth must be a positive number'
  expect_error(retentionTimeCorrection(wrong3, rtCorrectionReference=c('ID-1'), rtWindowWidth=-5), msg4, fixed=TRUE)
})
