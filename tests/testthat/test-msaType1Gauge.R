context("[Quality Control] MSA - Type 1 Instrument Capability")
set.seed(1)

# Basic tests ####

## Standard settings (verified with Minitab) ####

options <- analysisOptions("msaType1Gauge")
options$measurement <- "dm"
options$referenceValue <- -4
options$toleranceRange <- 15
options$histogram <- TRUE
options$biasTable <- TRUE
options$percentToleranceForCg <- 20
results <- runAnalysis("msaType1Gauge", "datasets/msaType1InstrumentCapability/msaType1.csv", options)

test_that("1.1 Standard settings - Bias histogram plot matches", {
  plotName <- results[["results"]][["biasHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_bias-histogram")
})

test_that("1.2 Standard settings - Run chart of dm plot matches", {
  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_run-chart-of-dm")
})

test_that("1.3 Standard settings - Basic statistics table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  jaspTools::expect_snapshot_table(table, "standard-settings-basic-statistics")
})

test_that("1.4 Standard settings - Capability table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  jaspTools::expect_snapshot_table(table, "standard-settings-capability")
})

test_that("1.5 Standard settings - t-test of observed bias against 0 table results match", {
  table <- results[["results"]][["biasTtest"]]
  jaspTools::expect_snapshot_table(table, "standard-settings-t-test-of-observed-bias-against-0")
})

## Alternative settings (verified with Minitab)  ####

options <- analysisOptions("msaType1Gauge")
options$measurement <- "dm"
options$referenceValue <- -4
options$toleranceRange <- 15
options$histogram <- TRUE
options$biasTable <- TRUE
options$percentToleranceForCg <- 15
options$studyVarianceMultiplier <- 4
results <- runAnalysis("msaType1Gauge", "datasets/msaType1InstrumentCapability/msaType1.csv", options)

test_that("2.1 Alternative settings - Bias histogram plot matches", {
  plotName <- results[["results"]][["biasHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_bias-histogram")
})

test_that("2.2 Alternative settings - Run chart of dm plot matches", {
  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_run-chart-of-dm")
})

test_that("2.3 Alternative settings - Basic statistics table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  jaspTools::expect_snapshot_table(table, "alternative-settings-basic-statistics")
})

test_that("2.4 Alternative settings - Capability table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  jaspTools::expect_snapshot_table(table, "alternative-settings-capability")
})

test_that("2.5 Alternative settings - t-test of observed bias against 0 table results match", {
  table <- results[["results"]][["biasTtest"]]
  jaspTools::expect_snapshot_table(table, "alternative-settings-t-test-of-observed-bias-against-0")
})

# Missing data ####

## One missing value (verified with Minitab)  ####

options <- analysisOptions("msaType1Gauge")
options$measurement <- "dmMissing1"
options$referenceValue <- -4
options$toleranceRange <- 15
options$histogram <- TRUE
options$biasTable <- TRUE
options$percentToleranceForCg <- 20
results <- runAnalysis("msaType1Gauge", "datasets/msaType1InstrumentCapability/msaType1.csv", options)

test_that("3.1 Missing 1 value - Bias histogram plot matches", {
  plotName <- results[["results"]][["biasHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "3_bias-histogram")
})

test_that("3.2 Missing 1 value - Run chart of dmMissing1 plot matches", {
  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "3_run-chart-of-dmmissing1")
})

test_that("3.3 Missing 1 value - Basic statistics table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  jaspTools::expect_snapshot_table(table, "missing-1-value-basic-statistics")
})

test_that("3.4 Missing 1 value - Capability table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  jaspTools::expect_snapshot_table(table, "missing-1-value-capability")
})

test_that("3.5 Missing 1 value - t-test of observed bias against 0 table results match", {
  table <- results[["results"]][["biasTtest"]]
  jaspTools::expect_snapshot_table(table, "missing-1-value-t-test-of-observed-bias-against-0")
})

## Half missing value (verified with Minitab)  ####

options <- analysisOptions("msaType1Gauge")
options$measurement <- "dmMissing25"
options$referenceValue <- -4
options$toleranceRange <- 15
options$histogram <- TRUE
options$biasTable <- TRUE
options$percentToleranceForCg <- 20
results <- runAnalysis("msaType1Gauge", "datasets/msaType1InstrumentCapability/msaType1.csv", options)

test_that("4.1 Missing half values - Bias histogram plot matches", {
  plotName <- results[["results"]][["biasHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_bias-histogram")
})

test_that("4.2 Missing half values - Run chart of dmMissing25 plot matches", {
  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_run-chart-of-dmmissing25")
})

test_that("4.3 Missing half values - Basic statistics table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  jaspTools::expect_snapshot_table(table, "missing-half-values-basic-statistics")
})

test_that("4.4 Missing half values - Capability table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  jaspTools::expect_snapshot_table(table, "missing-half-values-capability")
})

test_that("4.5 Missing half values - t-test of observed bias against 0 table results match", {
  table <- results[["results"]][["biasTtest"]]
  jaspTools::expect_snapshot_table(table, "missing-half-values-t-test-of-observed-bias-against-0")
})

## All-but-one missing value ####

options <- analysisOptions("msaType1Gauge")
options$measurement <- "dmMissing49"
options$referenceValue <- -4
options$toleranceRange <- 15
options$histogram <- TRUE
options$biasTable <- TRUE
options$percentToleranceForCg <- 20
results <- runAnalysis("msaType1Gauge", "datasets/msaType1InstrumentCapability/msaType1.csv", options)

test_that("5.1 Missing all-but-one values - Run chart of dmMissing49 plot matches", {
  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "5_run-chart-of-dmmissing49")
})

test_that("5.2 Missing all-but-one values - Basic statistics table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  jaspTools::expect_snapshot_table(table, "missing-all-but-one-values-basic-statistics")
})

test_that("5.3 Missing all-but-one values - Capability table results match", {
  table <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  jaspTools::expect_snapshot_table(table, "missing-all-but-one-values-capability")
})
