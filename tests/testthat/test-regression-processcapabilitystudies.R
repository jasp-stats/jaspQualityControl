# capability-diagnostic-domain ----
local({
test_that("A diagnostic distribution does not suppress a valid logistic capability fit", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "logistic"
  options$nullDistribution <- "weibull"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- -2
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 2
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$processCapabilityPlot <- FALSE
  data <- data.frame(x = c(-3, -1, 0, 1, 2, 3))
  results <- runAnalysis("processCapabilityStudies", data, options, view = FALSE)
  tables <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
  expect_equal(tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]][["data"]][[1]]$ppk, 0.203)
  expect_match(results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]][["error"]][["errorMessage"]], "negative")
})

test_that("A diagnostic distribution does not suppress a valid logistic capability report", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "logistic"
  options$nullDistribution <- "weibull"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- -2
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 2
  options$report <- TRUE
  data <- data.frame(x = c(-3, -1, 0, 1, 2, 3))
  results <- runAnalysis("processCapabilityStudies", data, options, view = FALSE)
  expect_identical(results[["status"]], "complete")
  report <- results[["results"]][["report"]]
  expect_null(report[["error"]])
  expect_true(inherits(results[["state"]][["figures"]][[report[["data"]]]][["obj"]], "jaspMatrixPlot"))
})
})

# capability-report-specs ----
local({
reportSummaryTable <- function(data, options) {
  results <- runAnalysis("processCapabilityStudies", data, options, view = FALSE)
  plotName <- results[["results"]][["report"]][["data"]]
  if (is.null(plotName))
    return(NULL)
  report <- results[["state"]][["figures"]][[plotName]][["obj"]]
  tables <- unlist(lapply(report$subplots, function(plot) {
    lapply(plot$layers, function(layer) if ("tb" %in% names(layer$data)) layer$data$tb else NULL)
  }), recursive = FALSE)
  tables <- unlist(tables, recursive = FALSE)
  summaries <- Filter(function(table) is.data.frame(table) && "Target" %in% names(table), tables)
  if (length(summaries) > 0)
    summaries[[1]]
}

test_that("The non-normal report distinguishes an unset target from zero", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "logistic"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- -2
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 2
  options$report <- TRUE
  options$reportProcessStability <- FALSE
  options$reportProbabilityPlot <- FALSE
  options$reportProcessCapabilityPlot <- FALSE
  options$reportMetaData <- FALSE
  data <- data.frame(x = c(-3, -1, 0, 1, 2, 3))
  summaryTarget <- function(options) reportSummaryTable(data, options)$Target[[1]]
  expect_identical(summaryTarget(options), "*")
  options$target <- TRUE
  options$targetValue <- 0
  expect_equal(summaryTarget(options), 0)
})

test_that("The normal report shows unset specification limits and target as asterisks", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$lowerSpecificationLimit <- FALSE
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 5
  options$report <- TRUE
  options$reportProcessStability <- FALSE
  options$reportProbabilityPlot <- FALSE
  options$reportProcessCapabilityPlot <- FALSE
  options$reportMetaData <- FALSE
  data <- data.frame(x = c(-3, -1, 0, 1, 2, 3))
  summary <- reportSummaryTable(data, options)
  expect_identical(summary[[1]][[1]], "*")
  expect_identical(summary$Target[[1]], "*")
  expect_equal(summary[[3]][[1]], 5)
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0
  options$target <- TRUE
  options$targetValue <- 0
  summary <- reportSummaryTable(data, options)
  expect_equal(summary[[1]][[1]], 0)
  expect_equal(summary$Target[[1]], 0)
})

test_that("The normal capability report preserves small process summary estimates", {
  oldDecimals <- get(".numDecimals", envir = globalenv(), inherits = FALSE)
  withr::defer(assign(".numDecimals", oldDecimals, envir = globalenv()))
  assign(".numDecimals", 3, envir = globalenv())

  measurements <- c(0.00016058, 0.00020555, 0.00020832, 0.00016342, 0.00026613,
                    0.00021752, 0.00014323, 0.00022483, 0.00018467, 0.00020527)
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Measurement"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 1
  options$controlChartType <- "xmr"
  options$controlChartSdEstimationMethodMeanMovingRangeLength <- 2
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0.0001
  options$target <- TRUE
  options$targetValue <- 0.0002
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 0.0004
  options$report <- TRUE
  options$reportProcessCapabilityTables <- TRUE
  options$reportProcessStability <- FALSE
  options$reportProcessCapabilityPlot <- FALSE
  options$reportProbabilityPlot <- FALSE
  options$reportMetaData <- FALSE

  summary <- reportSummaryTable(data.frame(Measurement = measurements), options)
  expect_equal(summary[["Mean"]] - mean(measurements), 0, tolerance = 5e-8)
  expect_equal(summary[["SD (total)"]] - sd(measurements), 0, tolerance = 5e-8)
  expect_equal(summary[["SD (within)"]] - mean(abs(diff(measurements))) / 1.128, 0, tolerance = 5e-8)
})
})

# capability-stage-fit ----
local({
test_that("A failed staged fit retains valid estimates and observed counts", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$stagesLongFormat <- "stage"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "gamma"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 1
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 9
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$probabilityPlot <- FALSE
  options$processCapabilityPlot <- FALSE
  data <- data.frame(x = c(1, 2, 4, 6, 8, 10, rep(4, 6)), stage = rep(c("A", "B"), each = 6))
  results <- runAnalysis("processCapabilityStudies", data, options, view = FALSE)
  tables <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
  capability <- tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]][["data"]]
  performance <- tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]][["data"]]
  expect_true(is.finite(capability[[1]]$ppk))
  expect_identical(capability[[2]]$ppk, "")
  expect_equal(as.numeric(performance[[3]]$observed2), 0)
  notes <- tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]][["footnotes"]]
  expect_true(any(grepl("stage B", vapply(notes, function(note) note$text, character(1)))))
})

test_that("The report identifies every stage with a failed fit", {
  options <- analysisOptions("processCapabilityStudies")
  options$nonNormalDistribution <- "gamma"
  data <- data.frame(x = c(1, 2, 4, 6, 8, 10, rep(4, 6), rep(5, 6)),
                     stage = rep(c("A", "B", "C"), each = 6))
  message <- jaspQualityControl:::.qcNonNormalFitError(options, data, "x", "stage")
  expect_match(message, "Stage B:")
  expect_match(message, "Stage C:")
})

test_that("The summary footnote names the distribution when the last stage cannot be fitted", {
  options <- analysisOptions("processCapabilityStudies")
  options$probabilityPlotRankMethod <- "bernard"
  options$measurementLongFormat <- "x"
  options$stagesLongFormat <- "stage"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "weibull"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 1
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 9
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$probabilityPlot <- FALSE
  options$processCapabilityPlot <- FALSE
  data <- data.frame(x = c(1, 2, 4, 6, 8, 10, rep(4, 6)), stage = rep(c("A", "B"), each = 6))
  results <- runAnalysis("processCapabilityStudies", data, options, view = FALSE)
  tables <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
  notes <- unlist(lapply(tables, function(table) vapply(table[["footnotes"]], function(note) note$text, character(1))))
  expect_true(any(grepl("stage B", notes)))
  expect_true(any(grepl("Calculations based on Weibull distribution.", notes, fixed = TRUE)))
})
})

# processCapabilityMovingRanges ----
local({
context("[Quality Control] Process Capability Moving Range Errors")

.pcMovingRangeData <- data.frame(
  First  = c(1.1, NA, 3.2, NA, 5.3, NA, 2.4, NA, 4.2),
  Second = c(2.1, NA, 4.2, NA, 6.3, NA, 3.5, NA, 5.7)
)

.pcMovingRangeOptions <- function() {
  options <- analysisOptions("processCapabilityStudies")
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- c("First", "Second")
  options$controlChartType <- "xBarMR"
  options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "rBar"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 10
  options
}

.pcNormalResults <- function(results) {
  results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]]
}

.pcPlotLabels <- function(plot) {
  if (!is.null(plot$subplots))
    return(unlist(lapply(plot$subplots, .pcPlotLabels)))
  if (!ggplot2::is_ggplot(plot))
    return(NULL)
  unlist(lapply(seq_along(plot$layers), function(i) as.character(ggplot2::layer_data(plot, i)[["label"]])))
}

options <- .pcMovingRangeOptions()
results <- runAnalysis("processCapabilityStudies", .pcMovingRangeData, options)
options$controlChart <- FALSE
withoutChart <- runAnalysis("processCapabilityStudies", .pcMovingRangeData, options)

test_that("Missing moving ranges do not discard process capability results", {
  expect_identical(results[["status"]], "complete")
  actual <- .pcNormalResults(results)
  expected <- .pcNormalResults(withoutChart)
  for (name in c("processSummaryTable", "capabilityTableWithin", "capabilityTableOverall", "capabilityTablePerformance")) {
    key <- paste0("capabilityAnalysis_normalCapabilityAnalysis_", name)
    expect_identical(actual[[key]][["status"]], "complete")
    expect_equal(actual[[key]][["data"]], expected[[key]][["data"]])
  }
  # outside the report, the X-bar chart is drawn alone and the moving range error is noted below it
  chart <- results[["results"]][["xBar"]][["collection"]]
  expect_identical(chart[["xBar_plot"]][["status"]], "complete")
  expect_true(ggplot2::is_ggplot(results[["state"]][["figures"]][[chart[["xBar_plot"]][["data"]]]][["obj"]]))
  expect_match(chart[["xBar_plotNote"]][["text"]], "Moving range chart not shown. Cannot estimate the standard deviation from moving ranges of length 2: the data have fewer than 2 consecutive non-missing observations.", fixed = TRUE)
})

options <- .pcMovingRangeOptions()
options$report <- TRUE
results <- runAnalysis("processCapabilityStudies", .pcMovingRangeData, options)

test_that("Process capability report retains tables and the moving-range error", {
  expect_identical(results[["status"]], "complete")
  report <- results[["results"]][["report"]]
  expect_identical(report[["status"]], "complete")
  labels <- .pcPlotLabels(results[["state"]][["figures"]][[report[["data"]]]][["obj"]])
  expect_true(any(grepl("the data have fewer than 2 consecutive", labels, fixed = TRUE)))
  expect_true(any(grepl("Process capability", labels, fixed = TRUE)))
})

options <- .pcMovingRangeOptions()
options$dataFormat <- "longFormat"
options$measurementLongFormat <- "First"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 1
options$controlChartType <- "xmr"
results <- runAnalysis("processCapabilityStudies", .pcMovingRangeData, options)

test_that("Unavailable within SD leaves overall capability estimates available", {
  expect_identical(results[["status"]], "complete")
  normal <- .pcNormalResults(results)
  summary <- normal[["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  expect_true(any(grepl("within std. dev. could not be calculated", unlist(summary[["footnotes"]]), fixed = TRUE)))
  overall <- normal[["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  expect_identical(overall[["status"]], "complete")
  expect_false(is.null(overall[["data"]]))
  within <- normal[["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  expect_true(all(unlist(within[["data"]]) == "*"))
  expect_true(is.na(jaspQualityControl:::.qcCapabilityMovingRangeSd(.pcMovingRangeData["First"], 2)))
})

test_that("X-mR chart without a complete moving range shows the error on the plot", {
  chart <- results[["results"]][["xmr"]][["collection"]]
  expect_identical(chart[["xmr_plot"]][["status"]], "error")
  expect_match(chart[["xmr_plot"]][["error"]][["errorMessage"]], "Cannot estimate the standard deviation from moving ranges of length 2: the data have fewer than 2 consecutive non-missing observations.", fixed = TRUE)
})

# moving ranges of length 2 but not of length 3: both charts use the set length, so both show the error
options <- .pcMovingRangeOptions()
options$dataFormat <- "longFormat"
options$measurementLongFormat <- "First"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 1
options$controlChartType <- "xmr"
options$xmrChartMovingRangeLength <- 3
results <- runAnalysis("processCapabilityStudies", data.frame(First = c(1.1, 2.3, NA, 3.2, 4.1, NA, 5.3, 2.4, NA, 4.2)), options)

test_that("X-mR chart with a moving range length without a complete moving range shows the error on the plot", {
  chart <- results[["results"]][["xmr"]][["collection"]]
  expect_identical(results[["status"]], "complete")
  expect_identical(chart[["xmr_plot"]][["status"]], "error")
  expect_match(chart[["xmr_plot"]][["error"]][["errorMessage"]], "Cannot estimate the standard deviation from moving ranges of length 3: the data have fewer than 3 consecutive non-missing observations.", fixed = TRUE)
})

# jasp-issues#4673: rows without observations carry the previous limits of the X-bar chart instead of getting infinite limits
options <- .pcMovingRangeOptions()
options$controlChartType <- "xBarR"
results <- runAnalysis("processCapabilityStudies",
                       data.frame(First = c(1.1, NA, 3.2, NA, 5.3, NA), Second = c(2.1, NA, 4.2, NA, 6.3, NA)), options)

test_that("X-bar chart: rows without observations keep finite limits", {
  chart    <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]]
  plotObj  <- results[["state"]][["figures"]][[chart[["data"]]]][["obj"]]
  xBarPlot <- plotObj$subplots[[1]]
  isStep   <- vapply(xBarPlot$layers, function(layer) inherits(layer$geom, "GeomStep"), logical(1))
  limits   <- lapply(which(isStep), function(i) ggplot2::layer_data(xBarPlot, i)[["y"]])
  expect_identical(chart[["status"]], "complete")
  expect_true(all(is.finite(unlist(limits))))
  expect_true(all(c("CL = 3.7", "LCL = 1.819", "UCL = 5.581") %in% .pcPlotLabels(xBarPlot)))
  expect_false(any(grepl("Inf", .pcPlotLabels(plotObj))))
})
})

# processCapabilityStudies-boxCoxNonPositive ----
local({
context("[Quality Control] Process Capability Study - Box-Cox with values <= -shift")

boxCoxNonPositiveResults <- function(transformation, zero, shift = 0) {
  dataset <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")
  if (zero)
    dataset[["Diameter"]][1] <- 0
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 2
  options$upperSpecificationLimitValue <- 12
  options$dataTransformation <- transformation
  options$dataTransformationLambda <- 0.5
  options$dataTransformationShift <- shift
  set.seed(1)
  runAnalysis("processCapabilityStudies", dataset, options, view = FALSE)
}

normalTable <- function(results, name) {
  results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][[paste0("capabilityAnalysis_normalCapabilityAnalysis_", name)]][["data"]]
}

boxCoxNonPositiveError <- "The Box-Cox transformation requires measurement + shift > 0, but 1 measurement is smaller than or equal to -shift (0). Increase the shift or use the Yeo-Johnson or Johnson transformation."

test_that("Box-Cox with a zero measurement stops instead of dropping it", {
  results <- boxCoxNonPositiveResults("boxCox", zero = TRUE)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], boxCoxNonPositiveError)
})

test_that("Box-Cox (auto) with a zero measurement stops instead of dropping it", {
  results <- boxCoxNonPositiveResults("boxCoxAuto", zero = TRUE)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], boxCoxNonPositiveError)
})

test_that("Box-Cox with a zero measurement and a positive shift uses all measurements", {
  results <- boxCoxNonPositiveResults("boxCox", zero = TRUE, shift = 1)
  expect_identical(results[["status"]], "complete")
  expect_equal(normalTable(results, "processSummaryTable")[[1]][["n"]], 100)
  observed <- vapply(normalTable(results, "capabilityTablePerformance"), function(row) as.numeric(row[["observed1"]]), numeric(1))
  expect_equal(observed, c(10000, 10000, 20000))
})

test_that("Box-Cox with positive measurements is unchanged", {
  results <- boxCoxNonPositiveResults("boxCox", zero = FALSE)
  expect_identical(results[["status"]], "complete")
  expect_equal(normalTable(results, "processSummaryTable")[[1]][["n"]], 100)
  jaspTools::expect_equal_tables(normalTable(results, "capabilityTableOverall"),
                                 list(0.972, 0.783, 0.677, 0.89, 1.16, 0.857, 0.783, 1.084))
})
})

# processCapabilityStudies-historicalThresholdError ----
local({
context("[Quality Control] Process Capability Study - historical threshold at or above the smallest observation")

# jasp-stats/jasp-issues#4691: the Process summary showed the raw try-error text ("Error : ...\n") and blamed the
# distribution, while a historical threshold at or above the smallest observation gives a likelihood of zero.

thresholdErrorResults <- function(distribution, threshold, shape = NULL) {
  diameter <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")[["Diameter"]]
  diameter[which.min(diameter)] <- 0 # row 8, smallest observation 0
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$controlChartType <- "xBarR"
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 2
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 12
  options$historicalThreshold <- TRUE
  options$historicalThresholdValue <- threshold
  if (!is.null(shape)) {
    options$historicalShape <- TRUE
    options$historicalShapeValue <- shape
  }
  set.seed(1)
  runAnalysis("processCapabilityStudies", data.frame(Diameter = diameter), options, view = FALSE)
}

thresholdErrorSummary <- function(results) {
  results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
}

expectThresholdError <- function(results, threshold) {
  expect_equal(results[["status"]], "complete")
  message <- thresholdErrorSummary(results)[["error"]][["errorMessage"]]
  expect_type(message, "character")
  expect_false(startsWith(message, "Error"))
  expect_false(endsWith(message, "\n"))
  expect_match(message, sprintf("historical threshold (%s) must be smaller than the smallest observation (0)", threshold), fixed = TRUE)
  expect_no_match(message, "far away from the selected distribution", fixed = TRUE)
  message
}

test_that("3-parameter Weibull: historical threshold at the smallest observation names the threshold", {
  message <- expectThresholdError(thresholdErrorResults("3ParameterWeibull", 0), 0)
  expect_match(message, "historical shape of 1", fixed = TRUE)
})

test_that("3-parameter Weibull: historical threshold above the smallest observation names the threshold", {
  message <- expectThresholdError(thresholdErrorResults("3ParameterWeibull", 1), 1)
  expect_no_match(message, "historical shape of 1", fixed = TRUE)
})

test_that("3-parameter log-normal: historical threshold at the smallest observation names the threshold", {
  expectThresholdError(thresholdErrorResults("3ParameterLognormal", 0), 0)
})

test_that("3-parameter Weibull: historical threshold at the smallest observation with historical shape 1 fits a shifted exponential", {
  results <- thresholdErrorResults("3ParameterWeibull", 0, shape = 1)
  summaryTable <- thresholdErrorSummary(results)
  expect_null(summaryTable[["error"]])
  row <- summaryTable[["data"]][[1]]
  expect_equal(row[["beta"]], 1)
  expect_equal(row[["threshold"]], 0)
  # the MLE of the scale of an exponential shifted by 0 is the sample mean (both shown with 3 decimals)
  expect_equal(row[["theta"]], row[["mean"]], tolerance = 1e-3)
})
})

# processCapabilityStudies-nonNormalNegative ----
local({
context("[Quality Control] Process Capability Study - non-normal distributions with negative data")

nonNormalNegativeResults <- function(distribution, offset) {
  dataset <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")
  dataset[["Diameter"]] <- dataset[["Diameter"]] - offset
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$nullDistribution <- distribution
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$target <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0 - offset
  options$targetValue <- 6 - offset
  options$upperSpecificationLimitValue <- 12 - offset
  set.seed(1)
  runAnalysis("processCapabilityStudies", dataset, options, view = FALSE)[["results"]][["capabilityAnalysis"]][["collection"]]
}

nonNormalTable <- function(collection, name) {
  collection[["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][[paste0("capabilityAnalysis_nonNormalCapabilityAnalysis_", name)]][["data"]]
}

test_that("Logistic capability analysis accepts negative data and is shift equivariant", {
  original <- nonNormalNegativeResults("logistic", 0)
  shifted  <- nonNormalNegativeResults("logistic", 10) # most measurements below zero
  expect_null(shifted[["capabilityAnalysis_p"]])

  # the logistic distribution is a location-scale family: shifting data and limits leaves capability unchanged
  expect_equal(nonNormalTable(shifted, "overallCapabilityNonNormal"),
               nonNormalTable(original, "overallCapabilityNonNormal"), tolerance = 1e-3)
  ppm <- function(collection) as.numeric(vapply(nonNormalTable(collection, "PerformanceNonNormal"), `[[`, "", "expOverall1"))
  expect_equal(ppm(shifted), ppm(original), tolerance = 1e-3)

  summaryShifted  <- nonNormalTable(shifted, "summaryTableNonNormal")[[1]]
  summaryOriginal <- nonNormalTable(original, "summaryTableNonNormal")[[1]]
  expect_equal(summaryShifted[["beta"]], summaryOriginal[["beta"]] - 10, tolerance = 1e-3)
  expect_equal(summaryShifted[["theta"]], summaryOriginal[["theta"]], tolerance = 1e-3)
})

test_that("Positive distributions still reject negative data", {
  shifted <- nonNormalNegativeResults("lognormal", 10)
  expect_identical(shifted[["capabilityAnalysis_p"]][["error"]][["errorMessage"]],
                   "Dataset contains negative numbers. Not compatible with the selected distribution.")
})
})

# processCapabilityStudies-partialStages ----
local({
context("[Quality Control] Process capability with partially populated stages")

for (emptyStage in c(FALSE, TRUE)) {
  test_that(paste("Stage validity uses individual measurements; empty stage:", emptyStage), {
    dataset <- data.frame(
      measurement = 10 + sin(seq_len(40)) + seq_len(40) / 50,
      stage = rep(c("A", "B"), each = 20)
    )
    # Every subgroup retains four measurements, but none is a complete row after reshaping.
    dataset$stage[seq(5, 40, 5)] <- NA
    if (emptyStage)
      dataset$measurement[21:40] <- NA_real_

    options <- analysisOptions("processCapabilityStudies")
    options$measurementLongFormat <- "measurement"
    options$stagesLongFormat <- "stage"
    options$subgroupSizeType <- "manual"
    options$manualSubgroupSizeValue <- 5
    options$lowerSpecificationLimit <- TRUE
    options$lowerSpecificationLimitValue <- 7
    options$upperSpecificationLimit <- TRUE
    options$upperSpecificationLimitValue <- 14
    options$controlChart <- FALSE
    options$processCapabilityTable <- FALSE
    options$processCapabilityPlot <- TRUE
    options$histogram <- TRUE
    options$probabilityPlot <- TRUE
    results <- runAnalysis("processCapabilityStudies", dataset, options)

    capability <- results$results$capabilityAnalysis$collection$capabilityAnalysis_normalCapabilityAnalysis$collection
    probability <- results$results$probabilityContainer$collection
    plots <- list(
      capability$capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot,
      results$results$histogram,
      probability[[if (emptyStage) "probabilityContainer_plot" else "probabilityContainer_ProbabilityPlot"]]
    )
    for (plot in plots) {
      expect_false(is.null(plot))
      if (emptyStage) {
        expect_match(plot[["error"]][["errorMessage"]], "At least one of the stages contains no valid measurements", fixed = TRUE)
      } else {
        expect_null(plot[["error"]])
        expect_true(nzchar(plot$data))
        expect_false(is.null(results$state$figures[[plot$data]]$obj))
      }
    }
  })
}
})

# processCapabilityStudies-probabilityPlotRanks ----
local({
context("[Quality Control] Probability plot rank methods")

# y as given and as drawn: points outside the axis limits become NA when the plot is built
pointLayerY <- function(plot) {
  k <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(k, 1)
  list(y = plot$layers[[k]]$data$y, drawnY = ggplot2::layer_data(plot, k)$y)
}

probabilityPlot <- function(x, distribution, rankMethod) {
  options <- jaspTools::analysisOptions("processCapabilityStudies")
  options[["nullDistribution"]]          <- distribution
  options[["probabilityPlotRankMethod"]] <- rankMethod
  jaspQualityControl:::.qcProbabilityPlotObject(options, data.frame(x = x), "x", "")[[1]]
}

test_that("Kaplan-Meier rank puts the largest observation at 90% of the distance between the prior p and 1", {
  expect_equal(jaspQualityControl:::.qcPpKm(c(5, 1, 3, 2, 4)), c(0.2, 0.4, 0.6, 0.8, 0.98)) # (n - 0.1) / n
  expect_equal(jaspQualityControl:::.qcPpKm(c(1, 2, 2, 3)), c(0.25, 0.625, 0.625, 0.9625))  # prior p is an average rank
  expect_equal(jaspQualityControl:::.qcPpKm(c(1, 2, 3, 3)), c(0.25, 0.5, 0.875, 0.875))     # tied maximum stays below 1
  expect_equal(jaspQualityControl:::.qcPpKm(c(4, 4, 4)), c(2, 2, 2) / 3)                    # all equal: unchanged
  expect_equal(jaspQualityControl:::.qcPpKm(c(2, 1)), c(0.5, 0.95))
  expect_equal(jaspQualityControl:::.qcPpKm(7), 0.9)                                        # no prior p: 0
})

for (distribution in c("normal", "lognormal", "weibull")) {
  test_that(paste("Kaplan-Meier probability plot draws every observation, the largest at a finite position:", distribution), {
    points <- pointLayerY(probabilityPlot(qnorm(ppoints(125), mean = 100, sd = 5), distribution, "kaplanMeier"))
    pMax   <- (125 - 0.1) / 125 # beyond the 99.9% tick
    expect_equal(max(points$y), if (distribution == "weibull") log(-log(1 - pMax)) else qnorm(pMax))
    expect_equal(points$drawnY, points$y)
  })
}

test_that("Probability plot of a large sample draws the points beyond the 0.1% and 99.9% ticks", {
  points <- pointLayerY(probabilityPlot(qnorm(ppoints(1200), mean = 100, sd = 5), "normal", "bernard"))
  expect_lt(min(points$y), qnorm(0.001))
  expect_gt(max(points$y), qnorm(0.999))
  expect_equal(points$drawnY, points$y)
})
})

# processCapabilityStudies-probabilityPlotStages ----
local({
context("[Quality Control] Probability plot per stage")

# Each stage's panel must equal the panel drawn from that stage's data alone.
# Previously, every stage showed the fit line and confidence bands of the last stage.
set.seed(1)
stagedData <- data.frame(
  x     = c(rnorm(20, 10, 1), rnorm(25, 14, 3), rnorm(15, 12, 0.5)),
  stage = rep(c("A", "B", "C"), c(20, 25, 15))
)
baseOptions <- jaspTools::analysisOptions("processCapabilityStudies")

lineLayerData <- function(plot) {
  isLine <- vapply(plot$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1))
  lapply(which(isLine), function(k) ggplot2::layer_data(plot, k)[c("x", "y")])
}

for (distribution in c("normal", "lognormal", "weibull")) {
  test_that(paste("Probability plot fit line and confidence bands are estimated per stage:", distribution), {
    options <- baseOptions
    options[["nullDistribution"]] <- distribution
    stagedPlots <- jaspQualityControl:::.qcProbabilityPlotObject(options, stagedData, "x", "stage")
    expect_length(stagedPlots, 3)
    for (i in seq_along(stagedPlots)) {
      stage       <- unique(stagedData[["stage"]])[i]
      stageData   <- stagedData[stagedData[["stage"]] == stage, "x", drop = FALSE]
      singlePlot  <- jaspQualityControl:::.qcProbabilityPlotObject(options, stageData, "x", "")[[1]]
      stagedLines <- lineLayerData(stagedPlots[[i]])
      expect_length(stagedLines, 3) # fit line, lower and upper confidence band
      expect_equal(stagedLines, lineLayerData(singlePlot), info = paste("stage", stage))
    }
  })
}
})

# processCapabilityStudies-recurringStagePlots ----
local({
context("[Quality Control] Recurring stage plot regressions")

set.seed(592)
plotStageData <- data.frame(
  y = rnorm(60, 10, 1),
  stage = rep(c("A", "B", "A"), each = 20),
  timestamp = c(paste0("t", 1:40), rep(NA_character_, 20))
)

test_that("Stage validation uses available measurements, independent of timestamps", {
  hasEmptyStage <- jaspQualityControl:::.qcAnyStageWithoutMeasurements
  expect_false(hasEmptyStage(plotStageData, "stage", "y"))
  partial <- plotStageData
  partial$y2 <- partial$y
  partial$y2[41:60] <- NA_real_
  expect_false(hasEmptyStage(partial, "stage", c("y", "y2")))
  partial$y[41:60] <- NA_real_
  expect_true(hasEmptyStage(partial, "stage", c("y", "y2")))
})

plotStageOptions <- jaspTools::analysisOptions("processCapabilityStudies")
plotStageOptions$dataFormat <- "wideFormat"
plotStageOptions$measurementsWideFormat <- "y"
plotStageOptions$stagesWideFormat <- "stage"
plotStageOptions$axisLabels <- "timestamp"
plotStageOptions$controlChart <- FALSE
plotStageOptions$lowerSpecificationLimit <- TRUE
plotStageOptions$lowerSpecificationLimitValue <- 7
plotStageOptions$upperSpecificationLimit <- TRUE
plotStageOptions$upperSpecificationLimitValue <- 13
plotStageOptions$processCapabilityTableCi <- FALSE
plotStageOptions$histogram <- TRUE
plotStageOptions$probabilityPlot <- TRUE
plotStageOptions$processCapabilityPlot <- TRUE
plotStageResults <- jaspTools::runAnalysis("processCapabilityStudies", plotStageData, plotStageOptions, view = FALSE)

plotStageOutputs <- list(
  histogram = plotStageResults$results$histogram,
  probability = plotStageResults$results$probabilityContainer$collection$probabilityContainer_ProbabilityPlot,
  capability = plotStageResults$results$capabilityAnalysis$collection$capabilityAnalysis_normalCapabilityAnalysis$collection$capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot
)

test_that("Missing timestamps do not suppress recurring-stage plots", {
  expect_identical(plotStageResults$status, "complete")
  for (output in plotStageOutputs) {
    expect_false(is.null(output))
    expect_null(output[["error"]]) # not output$error: it partial-matches the field errorType ("validationError" of non-editable matrix plots)
    expect_true(nzchar(output$data))
  }
})

test_that("Odd-stage histogram and probability plots convert to interactive plots", {
  for (name in c("histogram", "probability")) {
    plot <- plotStageResults$state$figures[[plotStageOutputs[[name]]$data]]$obj
    converted <- jaspGraphs::convertGgplotToPlotly(plot)
    expect_false(inherits(converted, "try-error"), info = name)
    expect_true(nzchar(converted), info = name)
  }
})
})

# processCapabilityStudies-reportFitError ----
local({
context("[Quality Control] Process Capability Study - report when the non-normal fit fails")

# jasp-stats/jasp-issues#4689: with "Show Report" on, a non-normal distribution that cannot be fitted ended the whole
# analysis. The report now shows the error in the panels that need the fit, and keeps its other elements.

.reportFitErrorData <- function() {
  data <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")
  data[["Diameter"]][which.min(data[["Diameter"]])] <- 0 # row 8
  data
}

# 3-parameter Weibull with a historical threshold equal to the smallest observation: the fit fails. The GUI sets the
# null distribution of the probability plot to the non-normal distribution; "normal" keeps the probability plot drawable.
.reportFitErrorResults <- function(report, stages = "", nullDistribution = "normal") {
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$stagesLongFormat <- stages
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 2
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 12
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "3ParameterWeibull"
  options$historicalThreshold <- TRUE
  options$historicalThresholdValue <- 0
  options$nullDistribution <- nullDistribution
  options$report <- report
  set.seed(1)
  runAnalysis("processCapabilityStudies", .reportFitErrorData(), options, view = FALSE)
}

# text of every text layer of the report panels, one character vector per panel
.reportFitErrorPanelTexts <- function(results) {
  report <- results[["state"]][["figures"]][[results[["results"]][["report"]][["data"]]]][["obj"]]
  lapply(report$subplots, function(panel) {
    if (!ggplot2::is_ggplot(panel))
      return(character(0))
    textLayers <- which(vapply(panel$layers, function(l) inherits(l$geom, "GeomText"), logical(1)))
    unlist(lapply(textLayers, function(i) as.character(ggplot2::layer_data(panel, i)[["label"]])))
  })
}

.reportFitErrorPanelIndex <- function(panelTexts, title) which(vapply(panelTexts, function(x) length(x) > 1 && x[1] == title, logical(1)))

.reportFitErrorIsControlChart <- function(panel) ggplot2::is_ggplot(panel) && any(vapply(panel$layers, function(l) inherits(l$geom, "GeomStep"), logical(1)))

test_that("Without the report, the failed fit shows as an error in the process summary table", {
  results <- .reportFitErrorResults(report = FALSE)
  expect_false(identical(results[["status"]], "fatalError"))
  summaryTable <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  expect_identical(summaryTable[["status"]], "error")
  expect_true(nchar(summaryTable[["error"]][["errorMessage"]]) > 0)
})

for (stages in c("", "Stage")) {
  test_that(sprintf("Report keeps its elements and shows the fit error (stages: '%s')", stages), {
    results <- .reportFitErrorResults(report = TRUE, stages = stages)
    expect_false(identical(results[["status"]], "fatalError"))
    expect_false(identical(results[["results"]][["report"]][["status"]], "error"))

    report <- results[["state"]][["figures"]][[results[["results"]][["report"]][["data"]]]][["obj"]]
    expect_true(inherits(report, "jaspGraphsPlot"))
    # the X-bar and R chart of the report are still drawn
    expect_equal(sum(vapply(report$subplots, .reportFitErrorIsControlChart, logical(1))), 2)

    panelTexts <- .reportFitErrorPanelTexts(results)
    if (stages == "") {
      # one error panel for the capability plot and one in place of the capability tables
      capabilityPanel <- .reportFitErrorPanelIndex(panelTexts, "Capability of the process")
      tablesPanel <- .reportFitErrorPanelIndex(panelTexts, "Process capability tables")
    } else {
      # only stage 1 (with the zero) cannot be fitted: an error panel for its capability plot, stage 2 keeps its plot,
      # and the tables are shown with a panel that names the stage whose estimates are unavailable
      capabilityPanel <- which(vapply(panelTexts, function(x) length(x) > 1 && x[1] == "1" &&
                                        grepl("could not be estimated", paste(x, collapse = " ")), logical(1)))
      tablesPanel <- .reportFitErrorPanelIndex(panelTexts, "Some process capability estimates are unavailable")
      expect_false(any(vapply(panelTexts, function(x) x[1] %in% "2" && grepl("could not be estimated", paste(x, collapse = " ")), logical(1))))
      expect_true(any(vapply(panelTexts, function(x) "Process performance (total)" %in% x, logical(1))))
      expect_match(paste(panelTexts[[tablesPanel]], collapse = " "), "Stage 1:")
    }
    expect_length(capabilityPanel, 1)
    expect_length(tablesPanel, 1)
    expect_true(length(panelTexts[[capabilityPanel]]) > 1) # title plus the error message
    expect_true(length(panelTexts[[tablesPanel]]) > 1)
    # the probability plot (normal null distribution) does not need the failed fit and is still drawn
    expect_length(.reportFitErrorPanelIndex(panelTexts, "Probability plot"), 0)
  })
}

test_that("Report shows a failed probability plot fit as an error panel", {
  # the zero cannot be fitted by a Weibull null distribution either
  results <- .reportFitErrorResults(report = TRUE, nullDistribution = "weibull")
  expect_false(identical(results[["status"]], "fatalError"))
  panelTexts <- .reportFitErrorPanelTexts(results)
  probabilityPanel <- .reportFitErrorPanelIndex(panelTexts, "Probability plot")
  expect_length(probabilityPanel, 1)
  expect_true(length(panelTexts[[probabilityPanel]]) > 1)
})

test_that("Report explains why the three-parameter Weibull probability plot is unavailable", {
  results <- .reportFitErrorResults(report = TRUE, nullDistribution = "3ParameterWeibull")
  expect_false(identical(results[["status"]], "fatalError"))
  panelTexts <- .reportFitErrorPanelTexts(results)
  expect_length(.reportFitErrorPanelIndex(panelTexts, "Capability of the process"), 1)
  expect_length(.reportFitErrorPanelIndex(panelTexts, "Process capability tables"), 1)
  probabilityPanel <- .reportFitErrorPanelIndex(panelTexts, "Probability plot")
  expect_length(probabilityPanel, 1)
  expect_match(paste(panelTexts[[probabilityPanel]][-1], collapse = " "),
               "Probability plot and table for 3ParameterWeibull distribution are not implemented in Quality Control module.",
               fixed = TRUE)
})
})

# processCapabilityStudies-specLimitDecimals ----
local({
context("[Quality Control] Process Capability Study - non-normal indices use the exact specification limits")

# Specification limits with more decimals than shown (default 3): the summary table shows them rounded,
# but Pp/PpL/PpU/Ppk and the observed/expected ppm must use the limits as entered.
lsl <- 0.0144
usl <- 0.0274

runNonNormal <- function(method) {
  # the expectations below assume 3 displayed decimals (setup-numDecimals.R sets 2 for the suite)
  oldDecimals <- get0(".numDecimals", envir = globalenv(), inherits = FALSE)
  assign(".numDecimals", 3, envir = globalenv())
  on.exit(if (is.null(oldDecimals)) rm(".numDecimals", envir = globalenv()) else assign(".numDecimals", oldDecimals, envir = globalenv()))

  set.seed(1)
  # two observations between the rounded (0.014, 0.027) and the exact limits
  dataset <- data.frame(Diameter = c(exp(rnorm(30, log(0.02), 0.2)), 0.0142, 0.0272))
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 4
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- "lognormal"
  options$nonNormalMethod <- method
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- lsl
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- usl
  set.seed(1)
  results <- runAnalysis("processCapabilityStudies", dataset, options, view = FALSE)
  tables <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
  list(data = dataset[["Diameter"]],
       summary = tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]][["data"]][[1]],
       capability = tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]][["data"]][[1]],
       ppm = tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]][["data"]])
}

test_that("Percentile method: indices and ppm use the exact specification limits", {
  res <- runNonNormal("percentile")
  meanlog <- res$summary[["beta"]]
  sdlog <- res$summary[["theta"]]
  # the summary table shows the limits as entered (jasp-issues #4700)
  expect_equal(c(res$summary[["lsl"]], res$summary[["usl"]]), c(lsl, usl))

  q <- function(p) qlnorm(p, meanlog, sdlog)
  ppl <- (q(0.5) - lsl) / (q(0.5) - q(0.00135))
  ppu <- (usl - q(0.5)) / (q(0.99865) - q(0.5))
  expect_equal(c(res$capability[["pp"]], res$capability[["ppl"]], res$capability[["ppu"]], res$capability[["ppk"]]),
               round(c((usl - lsl) / (q(0.99865) - q(0.00135)), ppl, ppu, min(ppl, ppu)), 3))

  expect_equal(as.numeric(res$ppm[[1]][["observed1"]]), round(1e6 * mean(res$data < lsl), 3))
  expect_equal(as.numeric(res$ppm[[2]][["observed1"]]), round(1e6 * mean(res$data > usl), 3))
  expect_equal(as.numeric(res$ppm[[1]][["expOverall1"]]), round(1e6 * plnorm(lsl, meanlog, sdlog), 3))
  expect_equal(as.numeric(res$ppm[[2]][["expOverall1"]]), round(1e6 * plnorm(usl, meanlog, sdlog, lower.tail = FALSE), 3))
})

test_that("Non-conformance method: indices use the exact specification limits", {
  res <- runNonNormal("nonConformance")
  meanlog <- res$summary[["beta"]]
  sdlog <- res$summary[["theta"]]
  zLSL <- qnorm(plnorm(lsl, meanlog, sdlog))
  zUSL <- qnorm(plnorm(usl, meanlog, sdlog))
  expect_equal(c(res$capability[["pp"]], res$capability[["ppl"]], res$capability[["ppu"]], res$capability[["ppk"]]),
               round(c((zUSL - zLSL) / 6, -zLSL / 3, zUSL / 3, min(-zLSL / 3, zUSL / 3)), 3))
})
})

# processCapabilityStudies-specLimitLabels ----
local({
context("[Quality Control] Process Capability Study - specification limit labels of the capability histogram")

# Data in small units: rounding the limits to the set decimals (3, or 2 in the test suite) gave labels like "LSL = 0"
# (jasp-issues #4681). The labels are read from the layers of the histogram, without a snapshot.
smallData <- data.frame(Measurement = c(0.00016058, 0.00020555, 0.00020832, 0.00016342, 0.00026613, 0.00021752, 0.00014323, 0.00022483, 0.00018467, 0.00020527))

.histogramLabels <- function(axisModification, boundary = FALSE, data = smallData, limits = c(0.0001, 0.0002, 0.0004)) {
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Measurement"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 1
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- limits[1]
  options$lowerSpecificationLimitBoundary <- boundary
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- limits[3]
  options$upperSpecificationLimitBoundary <- boundary
  options$target <- TRUE
  options$targetValue <- limits[2]
  options$processCapabilityPlotSpecificationLimits <- TRUE
  options$processCapabilityPlotXAxisModification <- axisModification
  plot <- jaspQualityControl:::.qcProcessCapabilityPlotObject(options, data, "Measurement", "", distribution = "normal")[[1]]
  unlist(lapply(plot$layers, function(l) if (is.data.frame(l$data) && "label" %in% names(l$data)) as.character(l$data$label)))
}

test_that("SL1 Capability histogram labels small specification limits, default x axis", {
  labels <- .histogramLabels("none")
  expect_true(all(c("Target = 0.0002", "LSL = 0.0001", "USL = 0.0004") %in% labels))
})

test_that("SL2 Capability histogram labels small specification limits, compressed and thinned x axis", {
  for (axisModification in c("compress", "thin")) {
    labels <- .histogramLabels(axisModification)
    expect_true(all(c("Target = 0.0002", "LSL = 0.0001", "USL = 0.0004") %in% labels), info = axisModification)
  }
})

test_that("SL3 Capability histogram labels small boundaries", {
  for (axisModification in c("none", "compress")) {
    labels <- .histogramLabels(axisModification, boundary = TRUE)
    expect_true(all(c("LB = 0.0001", "UB = 0.0004") %in% labels), info = axisModification)
  }
})

test_that("SL4 Capability histogram labels of large specification limits keep their decimals", {
  # %g wrote 6 significant digits: "LSL = 100000" for 100000.5
  largeData <- data.frame(Measurement = 100000 + smallData$Measurement * 10000)
  for (axisModification in c("none", "compress")) {
    labels <- .histogramLabels(axisModification, data = largeData, limits = c(99999.5, 100002.25, 100004.75))
    expect_true(all(c("Target = 100002.25", "LSL = 99999.5", "USL = 100004.75") %in% labels), info = axisModification)
  }
})
})

# processCapabilityStudies-specLimitTable ----
local({
context("[Quality Control] Process Capability Study - small specification limits in the summary tables and axis labels")

# Data in small units (jasp-issues #4700): the process summary tables rounded LSL, Target and USL to the set decimals
# (2 in the test suite, 3 in JASP), so that they read 0; the x-axis labels of the probability plot and of the
# capability histogram with a compressed x-axis read 0 as well. Values and labels are read from the results and the
# plot objects, without snapshots.
smallData <- data.frame(Measurement = c(0.00016058, 0.00020555, 0.00020832, 0.00016342, 0.00026613,
                                        0.00021752, 0.00014323, 0.00022483, 0.00018467, 0.00020527))
smallLimits <- c(lsl = 0.0001, target = 0.0002, usl = 0.0004)

.smallLimitOptions <- function(limits = smallLimits) {
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Measurement"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 1
  options$controlChartType <- "xmr"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- limits[["lsl"]]
  options$target <- TRUE
  options$targetValue <- limits[["target"]]
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- limits[["usl"]]
  options
}

.xAxisLabels <- function(plot) {
  labels <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$get_labels()
  labels[!is.na(labels) & labels != ""]
}

test_that("ST1 Process summary table shows small specification limits as entered", {
  options <- .smallLimitOptions()
  results <- runAnalysis("processCapabilityStudies", smallData, options, view = FALSE)
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  row <- table[["data"]][[1]]
  expect_equal(c(lsl = row[["lsl"]], target = row[["target"]], usl = row[["usl"]]), smallLimits)
  expect_equal(row[["mean"]], mean(smallData$Measurement))
  fieldTypes <- vapply(table[["schema"]][["fields"]], function(f) f[["type"]], character(1))
  names(fieldTypes) <- vapply(table[["schema"]][["fields"]], function(f) f[["name"]], character(1))
  expect_equal(unname(fieldTypes[c("lsl", "target", "usl")]), rep("number", 3))
})

test_that("ST2 Non-normal process summary table shows small specification limits as entered", {
  for (distribution in c("weibull", "lognormal")) {
    options <- .smallLimitOptions()
    options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
    options$nonNormalDistribution <- distribution
    results <- runAnalysis("processCapabilityStudies", smallData, options, view = FALSE)
    table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
    row <- table[["data"]][[1]]
    expect_equal(c(lsl = row[["lsl"]], target = row[["target"]], usl = row[["usl"]]), smallLimits, info = distribution)
    fieldTypes <- vapply(table[["schema"]][["fields"]], function(f) f[["type"]], character(1))
    names(fieldTypes) <- vapply(table[["schema"]][["fields"]], function(f) f[["name"]], character(1))
    expect_equal(unname(fieldTypes[c("lsl", "target", "usl")]), rep("number", 3), info = distribution)
  }
})

test_that("ST3 Probability plot x-axis labels of small values are distinct and not 0", {
  for (distribution in c("normal", "lognormal", "weibull")) {
    options <- .smallLimitOptions()
    options$nullDistribution <- distribution
    plot <- jaspQualityControl:::.qcProbabilityPlotObject(options, smallData, "Measurement", "")[[1]]
    labels <- .xAxisLabels(plot)
    values <- as.numeric(labels)
    expect_gte(length(labels), 3, label = distribution)
    expect_false(anyDuplicated(labels) > 0, info = distribution)
    expect_true(all(values > 0), info = distribution)
    xScale <- plot$scales$get_scales("x")
    ticks <- if (distribution == "normal") xScale$breaks else exp(xScale$breaks)
    expect_equal(values, signif(ticks, 3), tolerance = 1e-10, info = distribution)
  }
})

test_that("Probability plots distinguish nearby measurements at different scales", {
  for (scale in c(1, 0.01)) {
    data <- data.frame(Measurement = scale * seq(0.00020001, by = 0.00000001, length.out = 10))
    for (distribution in c("normal", "lognormal", "weibull")) {
      options <- .smallLimitOptions()
      options$nullDistribution <- distribution
      plot <- jaspQualityControl:::.qcProbabilityPlotObject(options, data, "Measurement", "")[[1]]
      labels <- .xAxisLabels(plot)
      expect_gte(length(labels), 3, label = distribution)
      expect_identical(anyDuplicated(labels), 0L, info = distribution)

      expect_true(any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomRangeFrame"), logical(1))),
                  info = distribution)
      xScale <- plot$scales$get_scales("x")
      x <- if (distribution == "normal") data$Measurement else log(data$Measurement)
      if (distribution == "normal") {
        expect_equal(xScale$breaks, jaspGraphs::getPrettyAxisBreaks(x, n = 3), info = distribution)
        expect_equal(xScale$limits, range(xScale$breaks), info = distribution)
      } else { # log scale: round ticks on the measurement scale, the axis spans the data and the ticks
        expect_true(xScale$limits[1] <= min(x) && xScale$limits[2] >= max(x), info = distribution)
        expect_true(all(xScale$breaks >= xScale$limits[1] & xScale$breaks <= xScale$limits[2]), info = distribution)
      }
      expect_true(all(nzchar(xScale$labels)), info = distribution)
      values <- if (distribution == "normal") xScale$breaks else exp(xScale$breaks)
      expect_lt(max(abs(as.numeric(xScale$labels) - values)), min(diff(values)) / 2, label = distribution)

      yScale <- plot$scales$get_scales("y")
      transform <- if (distribution == "weibull") function(p) log(-log1p(-p)) else qnorm
      percentTicks <- c(0.1, 1, 5, seq(10, 90, 10), 95, 99, 99.9)
      expect_identical(yScale$labels, percentTicks, info = distribution)
      expect_equal(yScale$breaks, transform(percentTicks / 100), info = distribution)
    }
  }
})

test_that("Probability tick labels distinguish adjacent doubles without inventing differences for ties", {
  labels <- jaspQualityControl:::.qcProbabilityTickLabels(c(1, 1, 1 + .Machine$double.eps), 3)
  expect_identical(labels[1:2], c("1", "1"))
  expect_identical(as.numeric(labels[3]), 1 + .Machine$double.eps)
  expect_false(labels[3] == labels[1])
})

test_that("ST4 Capability histogram with compressed x-axis labels small values", {
  # small limits: no gap is large enough to compress; wide limits: both sides are compressed; tiny units: 100 times smaller
  cases <- list(small = list(data = smallData, limits = smallLimits),
                wide  = list(data = smallData, limits = c(lsl = 0.00001, target = 0.0002, usl = 0.0009)),
                tiny  = list(data = smallData / 100, limits = smallLimits / 100))
  for (case in names(cases)) {
    options <- .smallLimitOptions(cases[[case]]$limits)
    options$processCapabilityPlotSpecificationLimits <- TRUE
    options$processCapabilityPlotXAxisModification <- "compress"
    plot <- jaspQualityControl:::.qcProcessCapabilityPlotObject(options, cases[[case]]$data, "Measurement", "", distribution = "normal")[[1]]
    labels <- .xAxisLabels(plot)
    values <- as.numeric(labels)
    expect_gte(length(labels), 3, label = case)
    expect_false(anyDuplicated(labels) > 0, info = case)
    expect_true(all(values > 0), info = case)
    expect_true(all(values >= cases[[case]]$limits[["lsl"]] & values <= cases[[case]]$limits[["usl"]]), info = case)
  }
})
})

# processCapabilityStudies-stageNonconformance ----
local({
context("[Quality Control] Stage-specific observed nonconformance")

# Both stages have one value below 1 and one above 3; values on the limits conform.
smallStage <- c(0.5, 1, 3, seq(1.4, 2.4, length.out = 6), 3.5)
largeStage <- c(0.5, 1, 3, seq(1.3, 2.6, length.out = 16), 3.5)
stageData <- data.frame(measurement = c(smallStage, largeStage), stage = rep(c("A", "B"), c(10, 20)))
stageCases <- list(
  forward = stageData,
  reversed = stageData[c(11:30, 1:10), ],
  # stages are periods of equal consecutive values, so the missing measurements stay inside their stage
  missing = rbind(stageData[1:10, ], data.frame(measurement = c(NA_real_, NA_real_), stage = "A"),
                  stageData[11:30, ], data.frame(measurement = NA_real_, stage = "B")),
  single = stageData[stageData$stage == "A", ],
  equal = data.frame(measurement = rep(smallStage, 2), stage = rep(c("A", "B"), each = 10))
)

for (capabilityType in c("normalCapabilityAnalysis", "nonNormalCapabilityAnalysis")) {
  for (caseName in names(stageCases)) {
    test_that(paste(capabilityType, "uses each stage's valid measurement count:", caseName), {
      options <- jaspTools::analysisOptions("processCapabilityStudies")
      options[["testSet"]] <- "jaspDefault"
      options[["dataFormat"]] <- "wideFormat"
      options[["measurementsWideFormat"]] <- "measurement"
      options[["stagesWideFormat"]] <- if (caseName == "single") "" else "stage"
      options[["capabilityStudyType"]] <- capabilityType
      options[["nonNormalDistribution"]] <- "weibull"
      options[["lowerSpecificationLimit"]] <- TRUE
      options[["upperSpecificationLimit"]] <- TRUE
      options[["lowerSpecificationLimitValue"]] <- 1
      options[["upperSpecificationLimitValue"]] <- 3
      options[["historicalStdDev"]] <- TRUE
      options[["historicalStdDevValue"]] <- 1
      options[["processCapabilityTableCi"]] <- FALSE
      options[["processCapabilityTable"]] <- TRUE
      options[["processCapabilityPlot"]] <- FALSE
      options[["controlChart"]] <- FALSE
      options[["histogram"]] <- FALSE
      options[["probabilityPlot"]] <- FALSE

      set.seed(1)
      results <- jaspTools::runAnalysis("processCapabilityStudies", stageCases[[caseName]], options, view = FALSE)
      expect_identical(results[["status"]], "complete")
      containerName <- paste0("capabilityAnalysis_", capabilityType)
      tableName <- if (capabilityType == "normalCapabilityAnalysis") {
        "capabilityTablePerformance"
      } else {
        "PerformanceNonNormal"
      }
      capability <- results[["results"]][["capabilityAnalysis"]][["collection"]][[containerName]][["collection"]]
      table <- capability[[paste0(containerName, "_", tableName)]][["data"]]
      expect_length(table, 3)

      if (caseName == "single") {
        expected <- list(observed1 = c(100000, 100000, 200000))
      } else {
        # columns are named by stage number (1 = baseline)
        expected <- list(observed1 = c(100000, 100000, 200000), observed2 = c(50000, 50000, 100000),
                         observedComparison2 = c(-50000, -50000, -100000))
        if (caseName == "equal")
          expected <- list(observed1 = expected[["observed1"]], observed2 = expected[["observed1"]], observedComparison2 = c(0, 0, 0))
        if (caseName == "reversed")
          expected <- list(observed1 = c(50000, 50000, 100000), observed2 = c(100000, 100000, 200000),
                           observedComparison2 = c(50000, 50000, 100000))
      }
      for (column in names(expected))
        expect_equal(vapply(table, function(row) as.numeric(row[[column]]), numeric(1)), expected[[column]])
    })
  }
}
})

# processCapabilityStudies-xmrReport ----
local({
context("[Quality Control] Process capability X-mR chart in the report")

.xmrData <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")

.xmrOptions <- function(report, movingRangeLength = 2) {
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$measurementLongFormat <- "Diameter"
  options$stagesLongFormat <- "Stage"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 1
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$controlChartType <- "xmr"
  options$xmrChartSpecificationLimits <- TRUE
  options$xmrChartMovingRangeLength <- movingRangeLength
  options$controlChartSdEstimationMethodGroupSizeEqualOne <- "meanMovingRange"
  options$lowerSpecificationLimit <- TRUE
  options$target <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0
  options$targetValue <- 6
  options$upperSpecificationLimitValue <- 12
  options$report <- report
  options
}

# the individuals panel and the moving range panel of the X-mR chart, from the plot of the control chart or of the report
.xmrPanels <- function(results, report) {
  plot <- if (report) results[["results"]][["report"]][["data"]] else results[["results"]][["xmr"]][["collection"]][["xmr_plot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plot]][["obj"]]
  isControlChart <- function(panel) ggplot2::is_ggplot(panel) && any(vapply(panel$layers, function(l) inherits(l$geom, "GeomStep"), logical(1)))
  panels <- Filter(isControlChart, plot$subplots)
  stopifnot(length(panels) == 2)
  return(list(individuals = panels[[1]], movingRange = panels[[2]]))
}

.xmrLayerData <- function(panel, geom) {
  layers <- which(vapply(panel$layers, function(l) inherits(l$geom, geom), logical(1)))
  return(lapply(layers, function(i) ggplot2::layer_data(panel, i)))
}

# center line, upper and lower control limit (one value per stage), in the order of the step layers
.xmrLimits <- function(panel) {
  limits <- lapply(.xmrLayerData(panel, "GeomStep"), function(d) unique(d[["y"]][!is.na(d[["y"]])]))
  return(setNames(limits, c("center", "upper", "lower")))
}

.xmrLabels <- function(panel) unlist(lapply(.xmrLayerData(panel, "GeomLabel"), function(d) as.character(d[["label"]])))

.xmrFlaggedPoints <- function(panel) {
  points <- .xmrLayerData(panel, "GeomJaspPoint")[[1]]
  return(points[["x"]][points[["fill"]] == "red"])
}

# independent calculation: the sigma from the mean range of moving windows of the given length, divided by d2
# (the tolerance in the tests covers the rounding of the tabled d2 constants)
.xmrExpectedLimits <- function(movingRangeLength, nSigmas = 3) {
  d2 <- c("2" = 1.1283792, "3" = 1.6925688, "4" = 2.0587504)[[as.character(movingRangeLength)]]
  limits <- lapply(split(.xmrData[["Diameter"]], .xmrData[["Stage"]]), function(x) {
    windows <- embed(x, movingRangeLength)
    sigma <- mean(apply(windows, 1, function(w) max(w) - min(w))) / d2
    c(center = mean(x), upper = mean(x) + nSigmas * sigma, lower = mean(x) - nSigmas * sigma)
  })
  return(do.call(rbind, limits))
}

normalChart <- runAnalysis("processCapabilityStudies", .xmrData, .xmrOptions(report = FALSE), view = FALSE)
reportChart <- runAnalysis("processCapabilityStudies", .xmrData, .xmrOptions(report = TRUE), view = FALSE)
normalPanels <- .xmrPanels(normalChart, report = FALSE)
reportPanels <- .xmrPanels(reportChart, report = TRUE)

test_that("Report X-mR chart has the limits of each stage", {
  limits <- .xmrLimits(reportPanels$individuals)
  expect_equal(round(limits$upper, 3), c(13.118, 12.452))
  expect_equal(round(limits$lower, 3), c(1.047, 1.705))
  expect_equal(limits, .xmrLimits(normalPanels$individuals))
  expect_equal(.xmrLimits(reportPanels$movingRange), .xmrLimits(normalPanels$movingRange))
  expected <- .xmrExpectedLimits(2)
  expect_equal(unname(limits$center), unname(expected[, "center"]), tolerance = 5e-3)
  expect_equal(unname(limits$upper), unname(expected[, "upper"]), tolerance = 5e-3)
  expect_equal(unname(limits$lower), unname(expected[, "lower"]), tolerance = 5e-3)
})

test_that("Report X-mR chart shows the specification limits", {
  expect_true(all(c("LSL = 0", "Tar. = 6", "USL = 12") %in% .xmrLabels(reportPanels$individuals)))
  expect_equal(.xmrLabels(reportPanels$individuals), .xmrLabels(normalPanels$individuals))
})

test_that("Report X-mR chart flags the same points as the control chart", {
  expect_true(all(c(84, 85) %in% .xmrFlaggedPoints(reportPanels$movingRange)))
  expect_equal(.xmrFlaggedPoints(reportPanels$movingRange), .xmrFlaggedPoints(normalPanels$movingRange))
  expect_equal(.xmrFlaggedPoints(reportPanels$individuals), .xmrFlaggedPoints(normalPanels$individuals))
})

test_that("Moving range length applies to the individuals chart limits in the control chart and the report", {
  for (report in c(FALSE, TRUE)) {
    results <- runAnalysis("processCapabilityStudies", .xmrData, .xmrOptions(report = report, movingRangeLength = 3), view = FALSE)
    limits <- .xmrLimits(.xmrPanels(results, report)$individuals)
    expected <- .xmrExpectedLimits(3)
    expect_equal(unname(limits$center), unname(expected[, "center"]), tolerance = 5e-3)
    expect_equal(unname(limits$upper), unname(expected[, "upper"]), tolerance = 5e-3)
    expect_equal(unname(limits$lower), unname(expected[, "lower"]), tolerance = 5e-3)
    # not the limits of moving ranges of length 2
    expect_false(isTRUE(all.equal(unname(limits$upper), unname(.xmrExpectedLimits(2)[, "upper"]), tolerance = 5e-3)))
  }
})
})

# processCapabilityStudies-zeroValueCharts ----
local({
context("[Quality Control] Process Capability Study - control charts of non-normal studies with zero values")

# Regression from jasp-stats/jasp-issues#4690: a replacement zero changed the second subgroup mean from 7.08 to 7.44.

.zeroChartData <- function() {
  diameter <- read.csv(testthat::test_path("datasets", "processCapabilityStudy", "processCapabilityAnalysisLongFormatDebug.csv"))[["Diameter"]]
  diameter[which.min(diameter)] <- 0 # row 8, in subgroup 2
  data.frame(Diameter = diameter)
}

.zeroChartOptions <- function(distribution, controlChartType = "xBarR", subgroupSize = 5, report = FALSE) {
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- subgroupSize
  options$controlChartType <- controlChartType
  options$controlChartSdEstimationMethodGroupSizeEqualOne <- "meanMovingRange"
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0.4
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 12
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$report <- report
  options
}

.zeroChartRun <- function(...) {
  set.seed(1)
  runAnalysis("processCapabilityStudies", .zeroChartData(), .zeroChartOptions(...), view = FALSE)
}

# the points of the upper and lower control chart (control charts are the panels with step lines for the limits)
.zeroChartPoints <- function(results, element) {
  plot <- if (element == "report") results[["results"]][["report"]][["data"]] else results[["results"]][[element]][["collection"]][[paste0(element, "_plot")]][["data"]]
  plot <- results[["state"]][["figures"]][[plot]][["obj"]]
  hasLayer <- function(panel, geom) any(vapply(panel$layers, function(l) inherits(l$geom, geom), logical(1)))
  panels <- Filter(function(panel) ggplot2::is_ggplot(panel) && hasLayer(panel, "GeomStep"), plot$subplots)
  stopifnot(length(panels) == 2)
  lapply(panels, function(panel) {
    pointLayer <- which(vapply(panel$layers, function(l) inherits(l$geom, "GeomJaspPoint"), logical(1)))[1]
    ggplot2::layer_data(panel, pointLayer)[["y"]]
  })
}

# independent calculation from the data as entered: means and ranges of consecutive subgroups of 5
.zeroChartSubgroups <- function() {
  subgroups <- split(.zeroChartData()[["Diameter"]], ceiling(seq_len(100) / 5))
  list(means = unname(vapply(subgroups, mean, numeric(1))), ranges = unname(vapply(subgroups, function(x) diff(range(x)), numeric(1))))
}

test_that("Weibull X-bar & R chart shows the recorded subgroup means and ranges", {
  results <- .zeroChartRun("weibull")
  expected <- .zeroChartSubgroups()
  expect_equal(expected$means[2], 7.08)
  points <- .zeroChartPoints(results, "xBar")
  expect_equal(points[[1]], expected$means)
  expect_equal(points[[2]], expected$ranges)
})

test_that("X-bar & R chart is the same for logistic and Weibull capability", {
  weibull  <- .zeroChartPoints(.zeroChartRun("weibull"), "xBar")
  logistic <- .zeroChartRun("logistic")
  expect_null(logistic[["results"]][["zeroWarning"]])
  expect_equal(.zeroChartPoints(logistic, "xBar"), weibull)
  expect_equal(weibull[[1]][2], 7.08)
})

test_that("Weibull X-bar & R chart in the report shows the data as entered", {
  points <- .zeroChartPoints(.zeroChartRun("weibull", report = TRUE), "report")
  expected <- .zeroChartSubgroups()
  expect_equal(points[[1]], expected$means)
  expect_equal(points[[2]], expected$ranges)
})

test_that("Weibull X-mR chart (also in the report) shows the data as entered", {
  diameter <- .zeroChartData()[["Diameter"]]
  for (report in c(FALSE, TRUE)) {
    points <- .zeroChartPoints(.zeroChartRun("weibull", controlChartType = "xmr", subgroupSize = 1, report = report),
                               if (report) "report" else "xmr")
    expect_equal(points[[1]], diameter, label = paste("individuals, report =", report))
    expect_equal(points[[1]][8], 0)
    expect_equal(points[[2]][-1], abs(diff(diameter)), label = paste("moving ranges, report =", report))
  }
})

test_that("An explicitly selected Box-Cox transformation can yield a valid Weibull fit", {
  options <- .zeroChartOptions("weibull")
  options$processCapabilityTable <- TRUE
  options$dataTransformation <- "boxCox"
  options$dataTransformationShift <- 2
  options$dataTransformationLambda <- 0
  set.seed(1)
  results <- runAnalysis("processCapabilityStudies", .zeroChartData(), options, view = FALSE)
  expect_equal(results[["status"]], "complete")
  tables <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
  summary <- tables[["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  expect_null(summary$error)
  expect_gt(summary$data[[1]]$beta, 0)
})
})

# processCapabilityStudies-zeroValues ----
local({
context("[Quality Control] Process Capability Study - non-normal distributions with zero values")

# jasp-stats/INTERNAL-jasp#3417: zeros were replaced by half the smallest positive value for every non-normal distribution.

zeroValuesData <- function() {
  diameter <- read.csv("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv")[["Diameter"]]
  list(
    deviations = round(diameter - 7),                     # gauge resolution: 21 zeros, both signs
    nonNegative = Filter(function(x) x >= 0, round(diameter - 4)), # 6 zeros, smallest positive value 1
    oneZero = replace(diameter, which.min(diameter), 0)   # positive data with a single zero
  )
}

zeroValuesResults <- function(distribution, data, lowerLimit, upperLimit, nullDistribution = distribution, historicalThreshold = NULL) {
  options <- analysisOptions("processCapabilityStudies")
  options$measurementLongFormat <- "Diameter"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$nullDistribution <- nullDistribution
  if (!is.null(historicalThreshold)) {
    options$historicalThreshold <- TRUE
    options$historicalThresholdValue <- historicalThreshold
  }
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- lowerLimit
  options$upperSpecificationLimitValue <- upperLimit
  set.seed(1)
  runAnalysis("processCapabilityStudies", data.frame(Diameter = data), options, view = FALSE)[["results"]]
}

zeroValuesTable <- function(results, name) {
  results[["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][[paste0("capabilityAnalysis_nonNormalCapabilityAnalysis_", name)]][["data"]]
}

zeroValuesSummary <- function(results) zeroValuesTable(results, "summaryTableNonNormal")[[1]]
zeroValuesIndices <- function(results) zeroValuesTable(results, "overallCapabilityNonNormal")[[1]]
zeroValuesPpm <- function(results, column) as.numeric(vapply(zeroValuesTable(results, "PerformanceNonNormal"), `[[`, "", column))

# Location(-scale) families: shifting data and limits must leave the capability unchanged, with zeros or without
expectShiftEquivariant <- function(distribution, data, lowerLimit, upperLimit, shift = 10, thresholdTolerance = 1e-3) {
  asEntered <- zeroValuesResults(distribution, data, lowerLimit, upperLimit)
  shifted   <- zeroValuesResults(distribution, data + shift, lowerLimit + shift, upperLimit + shift)

  expect_null(asEntered[["zeroWarning"]])
  # the indices are rounded to 3 decimals, so an optimizer difference can flip the last digit
  expect_equal(zeroValuesIndices(asEntered), zeroValuesIndices(shifted), tolerance = 2e-3)
  expect_equal(zeroValuesPpm(asEntered, "expOverall1"), zeroValuesPpm(shifted, "expOverall1"), tolerance = 1e-3)
  expect_equal(zeroValuesSummary(asEntered)[["mean"]], mean(data))
  expect_equal(zeroValuesSummary(asEntered)[["mean"]], zeroValuesSummary(shifted)[["mean"]] - shift)
  asEntered
}

test_that("Logistic capability analysis keeps zeros and is shift equivariant", {
  data <- zeroValuesData()$deviations
  results <- expectShiftEquivariant("logistic", data, -5, 5)
  expect_equal(zeroValuesSummary(results)[["sd"]], sd(data))
  expect_equal(zeroValuesSummary(results)[["n"]], 100)
})

test_that("3-parameter Weibull capability analysis keeps a zero and is shift equivariant", {
  data <- zeroValuesData()$oneZero
  results <- expectShiftEquivariant("3ParameterWeibull", data, 2, 12)
  shifted <- zeroValuesResults("3ParameterWeibull", data + 10, 12, 22)
  expect_equal(zeroValuesSummary(results)[["threshold"]], zeroValuesSummary(shifted)[["threshold"]] - 10, tolerance = 1e-3)
})

test_that("3-parameter log-normal capability analysis keeps zeros and is shift equivariant", {
  expectShiftEquivariant("3ParameterLognormal", zeroValuesData()$nonNegative, 0.4, 8)
})

test_that("Exponential capability analysis keeps zeros: the scale is the sample mean", {
  data <- zeroValuesData()$nonNegative
  results <- zeroValuesResults("exponential", data, 0.4, 8)
  expect_null(results[["zeroWarning"]])
  expect_equal(zeroValuesSummary(results)[["theta"]], mean(data), tolerance = 1e-6)
  expect_equal(zeroValuesSummary(results)[["mean"]], mean(data))
})

test_that("Changing the capability distribution preserves the normal diagnostic for recorded zeros", {
  x <- c(0, 3, 3, 3, 4, 4, 6, 10, 10)
  for (distribution in c("exponential", "weibull")) {
    results <- zeroValuesResults(distribution, x, 1, 9, nullDistribution = "normal")
    probability <- results[["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]][["data"]][[1]]
    expect_equal(probability$n, 9)
    expect_equal(probability$mean, mean(x))
    expect_equal(probability$sd, sd(x))
    expect_equal(probability$ad, 0.594, tolerance = 0.001)
    expect_equal(probability$p, 0.085, tolerance = 0.001)
    if (distribution == "weibull") {
      capability <- results[["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
      message <- capability[["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]][["error"]][["errorMessage"]]
      expect_match(message, "greater than zero")
      expect_match(message, "transformation that yields positive measurements")
      expect_match(message, "For capability estimates, consider the 3-parameter Weibull")
      expect_null(capability[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]])
    } else {
      expect_equal(zeroValuesSummary(results)$theta, mean(x), tolerance = 1e-6)
    }
  }
})

test_that("Positive-only distributions reject a recorded zero before estimating or using fixed parameters", {
  for (distribution in c("weibull", "lognormal", "gamma", "loglogistic")) {
    expect_error(jaspQualityControl:::.distributionParameters(c(0, 1, 2), distribution), "greater than zero")
  }
  expect_error(jaspQualityControl:::.distributionParameters(c(0, 1, 2), "weibull",
                                                            fix.arg = list(shape = 2, scale = 1)), "greater than zero")
})

test_that("A probability plot distribution that needs positive data shows an error instead of stopping the analysis", {
  # the capability distribution (logistic) is fitted to the zeros as entered, the log-normal of the probability plot cannot be
  results <- zeroValuesResults("logistic", zeroValuesData()$nonNegative, 0.4, 8, nullDistribution = "lognormal")
  expect_null(results[["errorMessage"]])
  expect_equal(zeroValuesSummary(results)[["n"]], 99)
  probabilityTable <- results[["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  message <- probabilityTable[["error"]][["errorMessage"]]
  expect_match(message, "transformation that yields positive measurements")
  expect_false(grepl("3-parameter Weibull", message, fixed = TRUE))
})

test_that("3-parameter Weibull with a historical threshold at the smallest observation gives an error, not parameters of another fit", {
  results <- zeroValuesResults("3ParameterWeibull", zeroValuesData()$oneZero, 2, 12, historicalThreshold = 0)
  summaryTable <- results[["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  expect_match(summaryTable[["error"]][["errorMessage"]], "could not be estimated")
})
})

# processCapabilityWithinCi ----
local({
context("[Quality Control] Process Capability Within CI Degrees of Freedom")

# Degrees of freedom of the within std. dev. ----

test_that("Within std. dev. degrees of freedom follow the estimation method", {
  withinDf <- jaspQualityControl:::.qcCapabilityWithinSdDf

  # 4 subgroups of size 2: sum(n_i - 1) = 4
  equalSizes <- data.frame(a = c(1, 2, 3, 4), b = c(2, 4, 5, 7))
  expect_equal(withinDf(equalSizes, "pooled"), 4)
  expect_equal(withinDf(equalSizes, "r"),      0.9 * 4)
  expect_equal(withinDf(equalSizes, "s"),      0.88 * 4)

  # sizes 3, 1, 3, 2: the subgroup of size 1 does not contribute, mean size of the others is 8/3
  unequalSizes <- data.frame(a = c(1, 2, 3, 4), b = c(2, NA, 4, 5), c = c(3, NA, 6, NA))
  expect_equal(withinDf(unequalSizes, "pooled"), 5)
  expect_equal(withinDf(unequalSizes, "r"),      0.9 * 5)
  expect_equal(withinDf(unequalSizes, "s"),      0.88 * 5)

  # moving ranges: number of complete moving ranges
  individuals <- data.frame(x = c(1, 2, NA, 4, 5, 6))
  expect_equal(withinDf(individuals, "movingRange", 2), 3)
  expect_equal(withinDf(individuals, "movingRange", 3), 1)
  expect_equal(withinDf(data.frame(x = 1:10), "movingRange", 2), 9)
  expect_equal(withinDf(data.frame(x = 1:10), "movingRange", 4), 7)

  # no degrees of freedom
  expect_true(is.na(withinDf(data.frame(a = c(1, NA), b = c(NA, 2)), "pooled")))
  expect_true(is.na(withinDf(data.frame(x = c(1, NA, 2)), "movingRange", 2)))
})

test_that("S-bar degrees of freedom factor matches the reference table", {
  sBarFactor <- jaspQualityControl:::.qcSBarDfFactor
  expect_equal(sapply(c(2, 3, 4, 5, 6, 7, 8, 9, 10, 17, 18, 64, 65, 100), sBarFactor),
               c(0.88, 0.92, 0.94, 0.95, 0.96, 0.96, 0.97, 0.97, 0.98, 0.98, 0.99, 0.99, 1, 1))
  # non-integer mean subgroup size uses the next smaller size
  expect_equal(sBarFactor(4.9), 0.94)
})

# Confidence intervals in the process capability (within) table ----

.pcWithinCiData <- data.frame(
  X1 = c(9.348, 10.235, 10.078, 9.038, 9.929, 11.445, 10.452, 10.041, 9.578, 7.947, 11.131, 8.539, 10.74, 11.909, 8.556, 10.702, 9.738, 8.428, 8.485, 8.398),
  X2 = c(9.469, 8.538, 10.688, 12.1, 8.713, 10.788, 10.769, 10.332, 8.992, 9.881, 9.72, 10.563, 9.628, 10.977, 9.625, 11.053, 8.951, 8.74, 13.241, 9.583)
)

.pcWithinCiOptions <- function(sdMethod) {
  options <- analysisOptions("processCapabilityStudies")
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- c("X1", "X2")
  options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- sdMethod
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 6.5
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 13
  options$processCapabilityTableCi <- TRUE
  options$processCapabilityTableCiLevel <- 0.9
  options
}

.pcWithinTable <- function(results) {
  results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
}

# the interval follows from Cp, Cpk, the number of observations N (20 subgroups of size 2 by default) and the
# degrees of freedom of the method
.pcExpectedWithinCi <- function(row, df, level = 0.9, N = 40) {
  alpha <- 1 - level
  halfWidth <- qnorm(1 - alpha / 2) * sqrt(1 / (9 * N) + row[["cpk"]]^2 / (2 * df))
  c(cplci = row[["cp"]] * sqrt(qchisq(alpha / 2, df) / df), cpuci = row[["cp"]] * sqrt(qchisq(1 - alpha / 2, df) / df),
    cpklci = row[["cpk"]] - halfWidth, cpkuci = row[["cpk"]] + halfWidth)
}

for (sdMethod in c("rBar", "sBar", "pooled")) {
  results <- runAnalysis("processCapabilityStudies", .pcWithinCiData, .pcWithinCiOptions(sdMethod))
  test_that(paste0("Within Cp/Cpk confidence intervals use the degrees of freedom of the ", sdMethod, " method"), {
    row <- .pcWithinTable(results)[["data"]][[1]]
    df  <- switch(sdMethod, rBar = 0.9 * 20 * (2 - 1), sBar = 0.88 * 20 * (2 - 1), pooled = 20)
    expected <- .pcExpectedWithinCi(row, df)
    # Cp and Cpk in the table are rounded to 3 decimals
    expect_equal(unlist(row[names(expected)]), expected, tolerance = 2e-3)
  })
}

# individuals (subgroup size 1) use the moving range estimate, whatever method is set for subgroups larger than 1
options <- .pcWithinCiOptions("pooled")
options$dataFormat <- "longFormat"
options$measurementsWideFormat <- list()
options$measurementLongFormat <- "X1"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 1
options$controlChartType <- "xmr"
options$controlChartSdEstimationMethodGroupSize <- "equalOne"
options$controlChartSdEstimationMethodMeanMovingRangeLength <- 3
individualsData <- .pcWithinCiData["X1"]
individualsData$X1[c(5, 12)] <- NA
results <- runAnalysis("processCapabilityStudies", individualsData, options)

test_that("Within Cp/Cpk confidence intervals of individuals use the number of complete moving ranges", {
  row <- .pcWithinTable(results)[["data"]][[1]]
  # 18 moving ranges of length 3 in 20 observations, 6 of them contain one of the 2 missing values
  expected <- .pcExpectedWithinCi(row, df = 12, N = 18)
  expect_equal(unlist(row[names(expected)]), expected, tolerance = 2e-3)
})

results <- runAnalysis("processCapabilityStudies", .pcWithinCiData, .pcWithinCiOptions("rBar"))

test_that("Process capability (within) table with R-bar confidence intervals matches", {
  table <- .pcWithinTable(results)
  jaspTools::expect_snapshot_table(table, "process-capability-within-table-with-r-bar-confidence-intervals")
})

options <- .pcWithinCiOptions("rBar")
options$historicalStdDev <- TRUE
options$historicalStdDevValue <- 1
results <- runAnalysis("processCapabilityStudies", .pcWithinCiData, options)

test_that("Within Cp/Cpk confidence intervals are not computed with a historical std. dev.", {
  table <- .pcWithinTable(results)
  row <- table[["data"]][[1]]
  expect_identical(unlist(row[c("cplci", "cpuci", "cpklci", "cpkuci")]), c(cplci = "*", cpuci = "*", cpklci = "*", cpkuci = "*"))
  expect_true(any(grepl("Confidence intervals for Cp and Cpk are not computed when a historical standard deviation is used.",
                        unlist(table[["footnotes"]]), fixed = TRUE)))
})

options$stagesWideFormat <- "stage"
results <- runAnalysis("processCapabilityStudies", cbind(.pcWithinCiData, stage = rep(c("A", "B"), each = 10)), options)

test_that("Within Cp/Cpk confidence intervals are not computed with a historical std. dev. and stages", {
  rows <- .pcWithinTable(results)[["data"]]
  ciCells <- lapply(rows, function(row) unname(unlist(row[c("cplci", "cpuci", "cpklci", "cpkuci")])))
  expect_identical(ciCells, list(rep("*", 4), rep("*", 4), rep("-", 4)))
})
})
