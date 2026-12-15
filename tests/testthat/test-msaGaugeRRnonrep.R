context("[Quality Control] MSA Gauge non-replicabe")

# Long format ####

## Default settings ####
options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$partLongFormat <- "Batch"
options$operatorLongFormat <- "Operator"
options$measurementLongFormat <- "Result"
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", options)


test_that("LF1.1 Default settings - Measurements by operator plot matches", {
  plotName <- results[["results"]][["NRoperatorGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_measurements-by-operator")
})

test_that("LF1.2 Default settings - Operator A plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_A"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_operator-a")
})

test_that("LF1.3 Default settings - Operator B plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_operator-b")
})

test_that("LF1.4 Default settings - Operator C plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_C"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_operator-c")
})

test_that("LF1.5 Default settings - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_components-of-variation")
})

test_that("LF1.6 Default settings - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "lf1-6-default-settings-gauge-r-r-nested")
})

test_that("LF1.7 Default settings - Variance components table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  jaspTools::expect_snapshot_table(table, "lf1-7-default-settings-variance-components")
})

test_that("LF1.8 Default settings - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table3"]]
  jaspTools::expect_snapshot_table(table, "lf1-8-default-settings-gauge-evaluation")
})

test_that("LF1.9 Default settings - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_range-chart-by-operator")
})

test_that("LF1.10 Default settings - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf1-10-default-settings-test-results-for-range-chart")
})

test_that("LF1.11 Default settings - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_average-chart-by-operator")
})

test_that("LF1.12 Default settings - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf1-12-default-settings-test-results-for-x-bar-chart")
})

## Historical std. dev. ####

options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$partLongFormat <- "Batch"
options$operatorLongFormat <- "Operator"
options$measurementLongFormat <- "Result"
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$processVariationReference <- "historicalSd"
options$historicalSdValue <- 3
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", options)


test_that("LF2.1 Historical std. dev. - Measurements by operator plot matches", {
  plotName <- results[["results"]][["NRoperatorGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_measurements-by-operator")
})

test_that("LF2.2 Historical std. dev. - Operator A plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_A"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_operator-a")
})

test_that("LF2.3 Historical std. dev. - Operator B plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_operator-b")
})

test_that("LF2.4 Historical std. dev. - Operator C plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_C"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_operator-c")
})

test_that("LF2.5 Historical std. dev. - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_components-of-variation")
})

test_that("LF2.6 Historical std. dev. - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "lf2-6-historical-std-dev-gauge-r-r-nested")
})

test_that("LF2.7 Historical std. dev. - Variance components table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  jaspTools::expect_snapshot_table(table, "lf2-7-historical-std-dev-variance-components")
})

test_that("LF2.8 Historical std. dev. - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table3"]]
  jaspTools::expect_snapshot_table(table, "lf2-8-historical-std-dev-gauge-evaluation")
})

test_that("LF2.9 Historical std. dev. - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_range-chart-by-operator")
})

test_that("LF2.10 Historical std. dev. - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf2-10-historical-std-dev-test-results-for-range-chart")
})

test_that("LF2.11 Historical std. dev. - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_average-chart-by-operator")
})

test_that("LF2.12 Historical std. dev. - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf2-12-historical-std-dev-test-results-for-x-bar-chart")
})

## Report ####

options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$partLongFormat <- "Batch"
options$operatorLongFormat <- "Operator"
options$measurementLongFormat <- "Result"
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$report <- TRUE
options$reportGaugeName <- TRUE
options$reportGaugeNameText <- "Test Name"
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", options)

test_that("LF3 Report - Gauge r&R (non-replicable) report plot matches", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF3_gauge-r-r-non-replicable-report")
})

# Wide format ####

## Default settings ####
options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$partWideFormat <- "Batch"
options$operatorWideFormat <- "Operator"
options$measurementsWideFormat <- c("Result1", "Result2")
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_wide.csv", options)


test_that("WF1.1 Default settings - Measurements by operator plot matches", {
  plotName <- results[["results"]][["NRoperatorGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_measurements-by-operator")
})

test_that("WF1.2 Default settings - Operator A plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_A"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_operator-a")
})

test_that("WF1.3 Default settings - Operator B plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_operator-b")
})

test_that("WF1.4 Default settings - Operator C plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_C"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_operator-c")
})

test_that("WF1.5 Default settings - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_components-of-variation")
})

test_that("WF1.6 Default settings - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "wf1-6-default-settings-gauge-r-r-nested")
})

test_that("WF1.7 Default settings - Variance components table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  jaspTools::expect_snapshot_table(table, "wf1-7-default-settings-variance-components")
})

test_that("WF1.8 Default settings - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table3"]]
  jaspTools::expect_snapshot_table(table, "wf1-8-default-settings-gauge-evaluation")
})

test_that("WF1.9 Default settings - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_range-chart-by-operator")
})

test_that("WF1.10 Default settings - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf1-10-default-settings-test-results-for-range-chart")
})

test_that("WF1.11 Default settings - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_average-chart-by-operator")
})

test_that("WF1.12 Default settings - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf1-12-default-settings-test-results-for-x-bar-chart")
})

## Historical std. dev. ####

options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$partWideFormat <- "Batch"
options$operatorWideFormat <- "Operator"
options$measurementsWideFormat <- c("Result1", "Result2")
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$processVariationReference <- "historicalSd"
options$historicalSdValue <- 3
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_wide.csv", options)

test_that("WF2.1 Historical std. dev. - Measurements by operator plot matches", {
  plotName <- results[["results"]][["NRoperatorGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_measurements-by-operator")
})

test_that("WF2.2 Historical std. dev. - Operator A plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_A"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_operator-a")
})

test_that("WF2.3 Historical std. dev. - Operator B plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_operator-b")
})

test_that("WF2.4 Historical std. dev. - Operator C plot matches", {
  plotName <- results[["results"]][["NRpartOperatorGraph"]][["collection"]][["NRpartOperatorGraph_C"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_operator-c")
})

test_that("WF2.5 Historical std. dev. - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_components-of-variation")
})

test_that("WF2.6 Historical std. dev. - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "wf2-6-historical-std-dev-gauge-r-r-nested")
})

test_that("WF2.7 Historical std. dev. - Variance components table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  jaspTools::expect_snapshot_table(table, "wf2-7-historical-std-dev-variance-components")
})

test_that("WF2.8 Historical std. dev. - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table3"]]
  jaspTools::expect_snapshot_table(table, "wf2-8-historical-std-dev-gauge-evaluation")
})

test_that("WF2.9 Historical std. dev. - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_range-chart-by-operator")
})

test_that("WF2.10 Historical std. dev. - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf2-10-historical-std-dev-test-results-for-range-chart")
})

test_that("WF2.11 Historical std. dev. - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_average-chart-by-operator")
})

test_that("WF2.12 Historical std. dev. - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf2-12-historical-std-dev-test-results-for-x-bar-chart")
})

## Report ####

options <- analysisOptions("msaGaugeRRnonrep")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$partWideFormat <- "Batch"
options$operatorWideFormat <- "Operator"
options$measurementsWideFormat <- c("Result1", "Result2")
options$tolerance <- TRUE
options$toleranceValue <- 15
options$rChart <- TRUE
options$xBarChart <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$report <- TRUE
options$reportGaugeName <- TRUE
options$reportGaugeNameText <- "Test Name"
set.seed(1)

results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_wide.csv", options)

test_that("WF3 Report - Gauge r&R (non-replicable) report plot matches", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF3_gauge-r-r-non-replicable-report")
})

# Operator variance larger than part(operator) variance ####
# 3 operators x 3 parts per operator x 2 replicates; reproducibility = (MS_O - MS_P(O)) / (3 * 2)
nestedData <- data.frame(
  Operator    = rep(c("A", "B", "C"), each = 6),
  Part        = rep(1:9, each = 2),
  PartReused  = rep(rep(1:3, each = 2), 3),
  Measurement = c(10.1, 10.3, 11.0, 10.8, 10.5, 10.6,
                  12.2, 12.5, 12.9, 13.0, 12.4, 12.1,
                  14.8, 15.0, 15.6, 15.3, 14.9, 15.2)
)

options <- analysisOptions("msaGaugeRRnonrep")
options$partLongFormat <- "Part"
options$operatorLongFormat <- "Operator"
options$measurementLongFormat <- "Measurement"
options$tolerance <- TRUE
options$toleranceValue <- 15
set.seed(1)
results <- runAnalysis("msaGaugeRRnonrep", nestedData, options)

test_that("LF4.1 Operator effect - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "lf4-1-operator-effect-gauge-r-r-nested")
})

test_that("LF4.2 Operator effect - Variance components table results match", {
  snapshotTableNode <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "lf4-2-operator-effect-variance-components")
  # moment estimators: (MS_O - MS_P(O)) / (b * r) and (MS_P(O) - MS_E) / r
  expect_equal(table[[3]][["Var"]], (31.7216666666667 - 0.231111111111111) / (3 * 2))
  expect_equal(table[[4]][["Var"]], (0.231111111111111 - 0.0277777777777775) / 2)
})

test_that("LF4.3 Operator effect - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table3"]]
  jaspTools::expect_snapshot_table(table, "lf4-3-operator-effect-gauge-evaluation")
})

## Part labels reused across operators ####
options$partLongFormat <- "PartReused"
set.seed(1)
resultsReused <- runAnalysis("msaGaugeRRnonrep", nestedData, options)

test_that("LF4.4 Part labels reused across operators give the same variance components", {
  table <- resultsReused[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  jaspTools::expect_snapshot_table(table, "lf4-4-part-labels-reused-across-operators-give-the-same-variance-components")
})

## Unequal number of parts per operator ####
options$partLongFormat <- "Part"
set.seed(1)
resultsUnbalanced <- runAnalysis("msaGaugeRRnonrep", nestedData[nestedData$Part != 9, ], options)

test_that("LF4.5 Unequal number of parts per operator gives an error", {
  expect_identical(resultsUnbalanced[["results"]][["gaugeRRNonRep"]][["error"]][["errorMessage"]],
                   "Unbalanced design. Some operators measured more parts than others.")
})

# Wide format, part labels reused across operators ####
# 2 operators x 3 parts per operator x 2 replicates; reproducibility = (MS_O - MS_P(O)) / (3 * 2)
nestedDataWide <- data.frame(
  Operator = rep(c("A", "B"), each = 3),
  Batch    = rep(1:3, 2),
  Result1  = c(10.1, 11.0, 10.5, 12.2, 12.9, 12.4),
  Result2  = c(10.3, 10.8, 10.6, 12.5, 13.0, 12.1)
)

options <- analysisOptions("msaGaugeRRnonrep")
options$dataFormat <- "wideFormat"
options$partWideFormat <- "Batch"
options$operatorWideFormat <- "Operator"
options$measurementsWideFormat <- c("Result1", "Result2")
options$tolerance <- TRUE
options$toleranceValue <- 15
set.seed(1)
results <- runAnalysis("msaGaugeRRnonrep", nestedDataWide, options)

test_that("WF4.1 Reused part labels - Gauge r&R (nested) table results match", {
  table <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table1"]]
  jaspTools::expect_snapshot_table(table, "wf4-1-reused-part-labels-gauge-r-r-nested")
})

test_that("WF4.2 Reused part labels - Variance components table results match", {
  snapshotTableNode <- results[["results"]][["gaugeRRNonRep"]][["collection"]][["gaugeRRNonRep_Table2"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "wf4-2-reused-part-labels-variance-components")
  # moment estimators: (MS_O - MS_P(O)) / (b * r) and (MS_P(O) - MS_E) / r
  expect_equal(table[[3]][["Var"]], (11.6033333333333 - 0.265833333333332) / (3 * 2))
  expect_equal(table[[4]][["Var"]], (0.265833333333332 - 0.0233333333333331) / 2)
})

# Charts by operator depend on the data assignment ####
# jasp-stats/INTERNAL-jasp#3434: the range/average chart containers are only built when absent, so they
# must depend on the data format and the variable assignment. jaspTools runs are stateless (no old state
# is reused), so the dependency vectors are tested directly.

test_that("LF5.1 Range/average charts by operator depend on data assignment, data format and rules", {
  required <- c("dataFormat", "report",
                "measurementLongFormat", "operatorLongFormat", "partLongFormat",
                "measurementsWideFormat", "operatorWideFormat", "partWideFormat",
                jaspQualityControl:::.getDependenciesControlChartRules())
  for (chart in c("rChart", "xBarChart")) {
    deps <- jaspQualityControl:::.msaGaugeRRnonrepChartByOperatorDependencies(chart)
    expect_true(chart %in% deps)
    expect_true(all(required %in% deps), info = chart)
  }
})

test_that("LF5.2 Chart and data dependency options exist in the QML of the non-replicable analysis", {
  qml <- paste(readLines(system.file("qml", "msaGaugeRRnonrep.qml", package = "jaspQualityControl")), collapse = "\n")
  deps <- c(jaspQualityControl:::.msaGaugeRRnonrepChartByOperatorDependencies("rChart"),
            jaspQualityControl:::.msaGaugeRRnonrepChartByOperatorDependencies("xBarChart"))
  deps <- setdiff(deps, jaspQualityControl:::.getDependenciesControlChartRules()) # defined in common/ControlChartTests.qml
  for (dep in unique(deps))
    expect_true(grepl(sprintf("name:\\s*\"%s\"", dep), qml), info = dep)
})

test_that("LF5.3 Measurements by part x operator plot depends on the data assignment", {
  calls <- 0
  testthat::local_mocked_bindings(
    .msaGaugeRRnonrepDataDependencies = function() {
      calls <<- calls + 1
      c("dataFormat", "measurementLongFormat", "operatorLongFormat", "partLongFormat",
        "measurementsWideFormat", "operatorWideFormat", "partWideFormat")
    },
    .package = "jaspQualityControl"
  )
  opts <- analysisOptions("msaGaugeRRnonrep")
  opts$testSet <- "jaspDefault"
  opts$partLongFormat <- "Batch"
  opts$operatorLongFormat <- "Operator"
  opts$measurementLongFormat <- "Result"
  opts$partMeasurementPlot <- TRUE
  set.seed(1)
  runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", opts, view = FALSE)
  expect_gt(calls, 0)
})

# Other outputs that are not rebuilt in every run also depend on the data assignment ####
# The measurements by operator plot and the report are skipped when the design is unbalanced, and the
# unbalanced-design error plot is only replaced when the ANOVA is ticked, so they must depend on the
# data format and the variables. Counted as in LF5.3: the helper is called when the element gets its deps.

.countDataDependencyCalls <- function(dataset, ...) {
  calls <- 0
  testthat::with_mocked_bindings(
    {
      opts <- analysisOptions("msaGaugeRRnonrep")
      opts$testSet <- "jaspDefault"
      opts$partLongFormat <- "Batch"
      opts$operatorLongFormat <- "Operator"
      opts$measurementLongFormat <- "Result"
      opts$anova <- FALSE
      extra <- list(...)
      for (name in names(extra))
        opts[[name]] <- extra[[name]]
      set.seed(1)
      res <- runAnalysis("msaGaugeRRnonrep", dataset, opts, view = FALSE)
    },
    .msaGaugeRRnonrepDataDependencies = function() {
      calls <<- calls + 1
      c("dataFormat", "measurementLongFormat", "operatorLongFormat", "partLongFormat",
        "measurementsWideFormat", "operatorWideFormat", "partWideFormat")
    },
    .package = "jaspQualityControl"
  )
  list(calls = calls, results = res)
}

nestedLong <- read.csv(testthat::test_path("datasets", "msaGaugeRRNested", "msaGaugeRRNested_long.csv"))

test_that("LF5.4 Measurements by operator plot depends on the data assignment", {
  out <- .countDataDependencyCalls(nestedLong, operatorMeasurementPlot = TRUE)
  expect_false(is.null(out$results[["results"]][["NRoperatorGraph"]]))
  expect_gt(out$calls, 0)
})

test_that("LF5.5 Unbalanced-design error depends on the data assignment", {
  out <- .countDataDependencyCalls(nestedLong[-1, ], operatorMeasurementPlot = TRUE)
  expect_identical(out$results[["results"]][["gaugeRRNonRep"]][["error"]][["errorMessage"]],
                   "Unbalanced design. Some parts have more repeated measurements than others.")
  expect_gt(out$calls, 0)
})

test_that("LF5.6 Report depends on the data format", {
  out <- .countDataDependencyCalls(nestedLong, report = TRUE)
  expect_false(is.null(out$results[["results"]][["report"]]))
  expect_gt(out$calls, 0)
})

# Report with "Graph variation components" unticked ####
# The report builds its own components of variation plot. With the checkbox unticked it used to get the
# ANOVA tables container instead, and the analysis stopped with "Expecting a single string value".

test_that("LF6.1 Report is the same with and without Graph variation components", {
  reportLayers <- function(varianceComponentsGraph) {
    opts <- analysisOptions("msaGaugeRRnonrep")
    opts$testSet <- "jaspDefault"
    opts$partLongFormat <- "Batch"
    opts$operatorLongFormat <- "Operator"
    opts$measurementLongFormat <- "Result"
    opts$report <- TRUE
    opts$varianceComponentsGraph <- varianceComponentsGraph
    set.seed(1)
    results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", opts, view = FALSE)
    expect_identical(results[["status"]], "complete", label = paste("status with varianceComponentsGraph =", varianceComponentsGraph))
    reportKey <- results[["results"]][["report"]][["data"]]
    report <- results[["state"]][["figures"]][[reportKey]][["obj"]]
    lapply(report$subplots, function(p) if (inherits(p, "ggplot")) ggplot2::layer_data(p, 1) else class(p))
  }
  ticked   <- reportLayers(TRUE)
  unticked <- reportLayers(FALSE)
  expect_true(any(vapply(ticked, is.data.frame, logical(1)))) # the plot data, not only the classes, are compared
  expect_identical(unticked, ticked)
})

# Plots ticked before the variables are assigned ####
# Like the other plots, the measurements by part plot is shown empty until all variables are assigned.

test_that("LF7.1 Measurements by part plot is shown empty before the variables are assigned", {
  assigned <- list("no variables" = c(part = "", operator = "", measurement = ""),
                   "part missing" = c(part = "", operator = "Operator", measurement = "Result"))
  for (case in names(assigned)) {
    opts <- analysisOptions("msaGaugeRRnonrep")
    opts$testSet <- "jaspDefault"
    opts$partLongFormat <- assigned[[case]][["part"]]
    opts$operatorLongFormat <- assigned[[case]][["operator"]]
    opts$measurementLongFormat <- assigned[[case]][["measurement"]]
    opts$partMeasurementPlot <- TRUE
    set.seed(1)
    results <- runAnalysis("msaGaugeRRnonrep", "datasets/msaGaugeRRNested/msaGaugeRRNested_long.csv", opts, view = FALSE)
    plots <- results[["results"]][["NRpartOperatorGraph"]][["collection"]]
    expect_length(plots, 1)
    expect_identical(plots[[1]][["data"]], "", label = paste("empty plot,", case))
  }
})
