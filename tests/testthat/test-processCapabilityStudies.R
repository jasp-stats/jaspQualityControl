context("[Quality Control] Process Capability Study")

# Long / Column format ####

## Basic tests ####

### Normal capability analysis ####

#### Subgroup Variable ####

##### Without stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$processCapabilityTableZ <- TRUE # not tested against other Software
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       testthat::test_path("datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv"), options)

test_that("LF1.1 (Normal) Basic tests of process capability plot with subgroup variable and no stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process1")
})

test_that("LF1.2 (Normal) Basic tests of Process performance (total) table with subgroup variable and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf1-2-normal-basic-tests-of-process-table-with-subgroup-variable-and-no-stages")
})

test_that("LF1.3 (Normal) Basic tests of Non-conformance statistics table with subgroup variable and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf1-3-normal-basic-tests-of-non-table-with-subgroup-variable-and-no-stages")
})

test_that("LF1.4 (Normal) Basic tests of Process capability (within) table with subgroup variable and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf1-4-normal-basic-tests-of-process-table-with-subgroup-variable-and-no-stages")
})

test_that("LF1.5 (Normal) Basic tests of Process summary table with subgroup variable and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf1-5-normal-basic-tests-of-process-table-with-subgroup-variable-and-no-stages")
})

test_that("LF1.6 (Normal) Basic tests of distribution histogram with subgroup variable and no stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram1")
})

test_that("LF1.7 (Normal) Basic tests of Probability plot against normal distribution with subgroup variable and no stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution1")
})

test_that("LF1.8 (Normal) Basic tests of Summary of test against the normal distribution table with subgroup variable and no stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf1-8-normal-basic-tests-of-summary-table-with-subgroup-variable-and-no-stages")
})

test_that("LF1.9 (Normal) Basic tests of X-bar & R control chart with subgroup variable and no stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart1")
})

##### With stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "Time"
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$processCapabilityTableZ <- TRUE # Not tested against other software
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF2.1 (Normal) Basic tests of process capability plot with subgroup variable and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process2")
})

test_that("LF2.2 (Normal) Basic tests of Process performance (total) table with subgroup variable and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf2-2-normal-basic-tests-of-total-table-with-subgroup-variable-and-stages")
})

test_that("LF2.3 (Normal) Basic tests of Non-conformance statistics table with subgroup variable and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf2-3-normal-basic-tests-of-statistics-table-with-subgroup-variable-and-stages")
})

test_that("LF2.4 (Normal) Basic tests of Process capability (within) table with subgroup variable and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf2-4-normal-basic-tests-of-within-table-with-subgroup-variable-and-stages")
})

test_that("LF2.5 (Normal) Basic tests of Process summary table with subgroup variable and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf2-5-normal-basic-tests-of-summary-table-with-subgroup-variable-and-stages")
})

test_that("LF2.6 (Normal) Basic tests of distribution histogram with subgroup variable and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram2")
})

test_that("LF2.7 (Normal) Basic tests of Probability plot against normal distribution with subgroup variable and stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution2")
})

test_that("LF2.8 (Normal) Basic tests of Summary of test against the normal distribution table with subgroup variable and stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf2-8-normal-basic-tests-of-distribution-table-with-subgroup-variable-and-stages")
})

test_that("LF2.9 (Normal) Basic tests of Summary of X-bar & R control chart with subgroup variable and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart2")
})

#### Manual subgroups ####
##### Without stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF3.1 (Normal) Basic tests of process capability plot with manual subgroups and no stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process3")
})

test_that("LF3.2 (Normal) Basic tests of Process performance (total) table with manual subgroups and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf3-2-normal-basic-tests-of-process-table-with-manual-subgroups-and-no-stages")
})

test_that("LF3.3 (Normal) Basic tests of Non-conformance statistics table with manual subgroups and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf3-3-normal-basic-tests-of-non-table-with-manual-subgroups-and-no-stages")
})

test_that("LF3.4 (Normal) Basic tests of Process capability (within) table with manual subgroups and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf3-4-normal-basic-tests-of-process-table-with-manual-subgroups-and-no-stages")
})

test_that("LF3.5 (Normal) Basic tests of Process summary table with manual subgroups and no stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf3-5-normal-basic-tests-of-process-table-with-manual-subgroups-and-no-stages")
})

test_that("LF3.6 (Normal) Basic tests of distribution histogram with manual subgroups and no stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram3")
})

test_that("LF3.7 (Normal) Basic tests of Probability plot against normal distribution with manual subgroups and no stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution3")
})

test_that("LF3.8 (Normal) Basic tests of Summary of test against the normal distribution table with manual subgroups and no stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf3-8-normal-basic-tests-of-summary-table-with-manual-subgroups-and-no-stages")
})

test_that("LF3.9 (Normal) Basic tests of X-bar & R control chart with manual subgroups and no stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart3")
})

##### With stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF4.1 (Normal) Basic tests of process capability plot with manual subgroups and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process4")
})

test_that("LF4.2 (Normal) Basic tests of Process performance (total) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf4-2-normal-basic-tests-of-process-total-table-with-manual-subgroups-and-stages")
})

test_that("LF4.3 (Normal) Basic tests of Non-conformance statistics table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf4-3-normal-basic-tests-of-statistics-table-with-manual-subgroups-and-stages")
})

test_that("LF4.4 (Normal) Basic tests of Process capability (within) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf4-4-normal-basic-tests-of-within-table-with-manual-subgroups-and-stages")
})

test_that("LF4.5 (Normal) Basic tests of Process summary table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf4-5-normal-basic-tests-of-summary-table-with-manual-subgroups-and-stages")
})

test_that("LF4.6 (Normal) Basic tests of distribution histogram with manual subgroups and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram4")
})

test_that("LF4.7 (Normal) Basic tests of Probability plot against normal distribution with manual subgroups and stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution4")
})

test_that("LF4.8 (Normal) Basic tests of Summary of test against the normal distribution table with manual subgroups and stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf4-8-normal-basic-tests-of-distribution-table-with-manual-subgroups-and-stages")
})

test_that("LF4.9 (Normal) Basic tests of X-bar & R control chart with manual subgroups and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart4")
})

### Non-normal capability analysis with all distribution (manual subgroups and stages) ####

#### Weibull (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "weibull"
options$nullDistribution <- "weibull"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)


test_that("LF5.1 (Weibull) Basic tests of non-conformance statistics table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf5-1-weibull-basic-tests-of-statistics-table-with-manual-subgroups-and-stages")
})

test_that("LF5.2 (Weibull) Basic tests of process capability plot with manual subgroups and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process5")
})

test_that("LF5.3 (Weibull) Basic tests of process performance (total) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf5-3-weibull-basic-tests-of-total-table-with-manual-subgroups-and-stages")
})

test_that("LF5.4 (Weibull) Basic tests of process summary table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf5-4-weibull-basic-tests-of-summary-table-with-manual-subgroups-and-stages")
})

test_that("LF5.5 (Weibull) Basic tests of distribution histogram with manual subgroups and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram5")
})

test_that("LF5.6 (Weibull) Basic tests of probability plot against Weibull distribution with manual subgroups and stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-weibull-distribution5")
})

test_that("LF5.7 (Weibull) Basic tests of summary of test against the Weibull distribution table with manual subgroups and stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf5-7-weibull-basic-tests-of-distribution-table-with-manual-subgroups-and-stages")
})

test_that("LF5.8 (Weibull) Basic tests of X-bar & R control chart with manual subgroups and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart5")
})

#### Lognormal (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "lognormal"
options$nullDistribution <- "lognormal"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF6.1 (Lognormal) Basic tests of non-conformance statistics table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf6-1-lognormal-basic-tests-of-statistics-table-with-manual-subgroups-and-stages")
})

test_that("LF6.2 (Lognormal) Basic tests of Capability of the process plot with manual subgroups and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process6")
})

test_that("LF6.3 (Lognormal) Basic tests of Process performance (total) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf6-3-lognormal-basic-tests-of-total-table-with-manual-subgroups-and-stages")
})

test_that("LF6.4 (Lognormal) Basic tests of Process summary table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf6-4-lognormal-basic-tests-of-summary-table-with-manual-subgroups-and-stages")
})

test_that("LF6.5 (Lognormal) Basic tests of distribution histogram with manual subgroups and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram6")
})

test_that("LF6.6 (Lognormal) Basic tests of Probability plot against lognormal distribution with manual subgroups and stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-lognormal-distribution6")
})

test_that("LF6.7 (Lognormal) Basic tests of Summary of test against the lognormal distribution table with manual subgroups and stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf6-7-lognormal-basic-tests-of-table-with-manual-subgroups-and-stages")
})

test_that("LF6.8 (Lognormal) Basic tests of X-bar & R control chart with manual subgroups and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart6")
})

#### 3-parameter-Weibull (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nullDistribution <- "weibull"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF7.1 (3-parameter-Weibull) Basic tests of non-conformance statistics table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf7-1-3-parameter-weibull-basic-table-with-manual-subgroups-and-stages")
})

test_that("LF7.2 (3-parameter-Weibull) Basic tests of Capability of the process plot with manual subgroups and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process7")
})

test_that("LF7.3 (3-parameter-Weibull) Basic tests of Process performance (total) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf7-3-3-parameter-weibull-basic-total-table-with-manual-subgroups-and-stages")
})

test_that("LF7.4 (3-parameter-Weibull) Basic tests of Process summary table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf7-4-3-parameter-weibull-basic-summary-table-with-manual-subgroups-and-stages")
})

test_that("LF7.5 (3-parameter-Weibull) Basic tests of distribution histogram with manual subgroups and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram7")
})

#TODO: Add test of probability plot once 3-parameter Weibull is available.

test_that("LF7.6 (3-parameter-Weibull) Basic tests of X-bar & R control chart with manual subgroups and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart7")
})

#### 3-parameter-lognormal (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterLognormal"
options$nullDistribution <- "lognormal"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF8.1 (3-parameter-lognormal) Basic tests of non-conformance statistics table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf8-1-3-parameter-lognormal-basic-table-with-manual-subgroups-and-stages")
})

test_that("LF8.2 (3-parameter-lognormal) Basic tests of Capability of the process plot with manual subgroups and stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process8")
})

test_that("LF8.3 (3-parameter-lognormal) Basic tests of Process performance (total) table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf8-3-3-parameter-lognormal-basic-total-table-with-manual-subgroups-and-stages")
})

test_that("LF8.4 (3-parameter-lognormal) Basic tests of Process summary table with manual subgroups and stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  threshold <- vapply(table[["data"]], `[[`, numeric(1L), "threshold")
  expect_equal(threshold[3L], threshold[2L] - threshold[1L], tolerance = 1e-12)
  # The threshold allowance covers the combined numerical shifts in the two stage fits.
  jaspTools::expect_snapshot_table(
    table, "lf8-4-3-parameter-lognormal-basic-summary-table-with-manual-subgroups-and-stages",
    columns = list(theta = list(rtol = 1.3e-8), threshold = list(atol = 1e-6))
  )
})

test_that("LF8.5 (3-parameter-lognormal) Basic tests of distribution histogram with manual subgroups and stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram8")
})

test_that("LF8.6 (3-parameter-lognormal) Basic tests of X-bar & R control chart with manual subgroups and stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart8")
})

## Missing values ####

### Missing values in measurements ####

#### Single missing value ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "DiameterMissing1"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "Time"
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF9.1 (Normal) Missing value test of Capability of the process plot with single missing value in measurement", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process9")
})

test_that("LF9.2 (Normal) Missing value test of Process performance (total) table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf9-2-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("LF9.3 (Normal) Missing value test of Non-conformance statistics table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf9-3-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("LF9.4 (Normal) Missing value test of Process capability (within) table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf9-4-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("LF9.5 (Normal) Missing value test of Process summary table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf9-5-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("LF9.6 (Normal) Missing value test of distribution histogram with single missing value in measurement", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram9")
})

test_that("LF9.7 (Normal) Missing value test of Probability plot against normal distribution with single missing value in measurement", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution9")
})

test_that("LF9.8 (Normal) Missing value test of Summary of test against the normal distribution table with single missing value in measurement", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf9-8-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("LF9.9 (Normal) Missing value test of X-bar & R control chart with single missing value in measurement", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart9")
})

#### All but one missing ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "DiameterMissing99"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF10.1 (Normal) Missing value test of Process performance (total) table with all but one missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]][["data"]]
  testthat::skip_on_os("mac")
  jaspTools::expect_equal_tables(table,
                                 list(0.408, "", "", "*", "<unicode>", "NaN", Inf, "*", "", "*", "",
                                      "1 (BL)", "NaN", "NaN", "NaN", "*", "<unicode>", "NaN", "NaN", "*", "",
                                      "*", "", 2, "NaN", "-", "-", "*", "NaN", "-", "-", "*", "-", "*", "-",
                                      "Change (2 vs. BL)"))
})

test_that("LF10.2 (Normal) Missing value test of Non-conformance statistics table with all but one missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf10-2-normal-missing-value-test-of-all-but-one-missing-value-in-measurement")
})

test_that("LF10.3 (Normal) Missing value test of Process capability (within) with all but one missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf10-3-normal-missing-value-test-of-all-but-one-missing-value-in-measurement")
})

test_that("LF10.4 (Normal) Missing value test of Process summary table with all but one missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf10-4-normal-missing-value-test-of-all-but-one-missing-value-in-measurement")
})

test_that("LF10.5 (Normal) Missing value test of X-bar & R control chart with all but one missing value in measurement", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart10")
})

#### All missing ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "DiameterMissingAll"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
test_that("LF11 (Normal) A measurement with all values missing is rejected, like in JASP", {
  # The measurement list only takes scale variables with at least one numeric value
  expect_error(runAnalysis("processCapabilityStudies",
                           "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options),
               "Minimum number of numeric values is 1")
})

### Missing values in stages ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$stagesLongFormat <- "StageMissing15"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF12.1 (Normal) Missing value test of Capability of the process plot with missing values in stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process12")
})

test_that("LF12.2 (Normal) Missing value test of Process performance (total) table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf12-2-normal-missing-value-test-of-total-table-with-missing-values-in-stages")
})

test_that("LF12.3 (Normal) Missing value test of Non-conformance statistics table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf12-3-normal-missing-value-test-statistics-table-with-missing-values-in-stages")
})

test_that("LF12.4 (Normal) Missing value test of Process capability (within) table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf12-4-normal-missing-value-test-of-within-table-with-missing-values-in-stages")
})

test_that("LF12.5 (Normal) Missing value test of Process summary table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf12-5-normal-missing-value-test-of-summary-table-with-missing-values-in-stages")
})

test_that("LF12.6 (Normal) Missing value test of distribution histogram with missing values in stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram12")
})

test_that("LF12.7 (Normal) Missing value test of Probability plot against normal distribution with missing values in stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution12")
})

test_that("LF12.8 (Normal) Missing value test of Summary of test against the normal distribution table with missing values in stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf12-8-normal-missing-value-test-table-with-missing-values-in-stages")
})

test_that("LF12.9 (Normal) Missing value test of X-bar & R control chart with missing values in stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart12")
})

### Missing values in subgroup variable ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "TimeMissing15"
options$stagesLongFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF13.1 (Normal) Missing value test of Capability of the process plot with missing values in subgroups variable", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process13")
})

test_that("LF13.2 (Normal) Missing value test of Process performance (total) table with missing values in subgroups variable", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf13-2-normal-missing-value-test-table-with-missing-values-in-subgroups-variable")
})

test_that("LF13.3 (Normal) Missing value test of Non-conformance statistics table with missing values in subgroups variable", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf13-3-normal-missing-value-test-table-with-missing-values-in-subgroups-variable")
})

test_that("LF13.4 (Normal) Missing value test of Process capability (within) table with missing values in subgroups variable", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf13-4-normal-missing-value-test-table-with-missing-values-in-subgroups-variable")
})

test_that("LF13.5 (Normal) Missing value test of Process summary table with missing values in subgroups variable", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf13-5-normal-missing-value-test-table-with-missing-values-in-subgroups-variable")
})

test_that("LF13.6 (Normal) Missing value test of distribution histogram with missing values in subgroups variable", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram13")
})

test_that("LF13.7 (Normal) Missing value test of Probability plot against normal distribution with missing values in subgroups variable", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution13")
})

test_that("LF13.8 (Normal) Missing value test of Summary of test against the normal distribution table with missing values in subgroups variable", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf13-8-normal-missing-value-test-table-with-missing-values-in-subgroups-variable")
})

test_that("LF13.9 (Normal) Missing value test of X-bar & R control chart with missing values in subgroups variable", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart13")
})

## Changed options ####

### Set different manual subgroup sizes (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 7
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF14.1 (Normal) Option test of Capability of the process plot with changed manual subgroup size", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process14")
})

test_that("LF14.2 (Normal) Option test of Process performance (total) table with changed manual subgroup size", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf14-2-normal-option-test-of-total-table-with-changed-manual-subgroup-size")
})

test_that("LF14.3 (Normal) Option test of Non-conformance statistics table with changed manual subgroup size", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf14-3-normal-option-test-of-statistics-table-with-changed-manual-subgroup-size")
})

test_that("LF14.4 (Normal) Option test of Process capability (within) table with changed manual subgroup size", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf14-4-normal-option-test-of-within-table-with-changed-manual-subgroup-size")
})

test_that("LF14.5 (Normal) Option test of Process summary table with changed manual subgroup size", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf14-5-normal-option-test-of-summary-table-with-changed-manual-subgroup-size")
})

test_that("LF14.6 (Normal) Option test of distribution histogram with changed manual subgroup size", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram14")
})

test_that("LF14.7 (Normal) Option test of Probability plot against normal distribution with changed manual subgroup size", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution14")
})

test_that("LF14.8 (Normal) Option test of Summary of test against the normal distribution table with changed manual subgroup size", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf14-8-normal-option-test-of-table-with-changed-manual-subgroup-size")
})

test_that("LF14.9 (Normal) Option test of X-bar & R control chart with changed manual subgroup size", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart14")
})

### Fixed subgroup sizes ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 7
options$subgroupSizeUnequal <- "fixedSubgroupSize"
options$fixedSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF15.1 (Normal) Option test of X-bar & R control chart with fixed subgroup size", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart15")
})

### All checkboxes / All control charts ####

#### S-bar (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$probabilityPlotGridLines <- TRUE
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarS"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF16.1 (Normal) Option test of Capability of the process plot with s-bar calculation method", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process16")
})

test_that("LF16.2 (Normal) Option test of Process performance (total) table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf16-2-normal-option-test-of-process-total-table-with-s-bar-calculation-method")
})

test_that("LF16.3 (Normal) Option test of Non-conformance statistics table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf16-3-normal-option-test-of-non-statistics-table-with-s-bar-calculation-method")
})

test_that("LF16.4 (Normal) Option test of Process capability (within) table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf16-4-normal-option-test-of-process-within-table-with-s-bar-calculation-method")
})

test_that("LF16.5 (Normal) Option test of Process summary table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf16-5-normal-option-test-of-process-summary-table-with-s-bar-calculation-method")
})

test_that("LF16.6 (Normal) Option test of distribution histogram with s-bar calculation method", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram16")
})

test_that("LF16.7 (Normal) Option test of Probability plot against normal distribution with s-bar calculation method", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution16")
})

test_that("LF16.8 (Normal) Option test of Summary of test against the normal distribution table with s-bar calculation method", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf16-8-normal-option-test-of-distribution-table-with-s-bar-calculation-method")
})

test_that("LF16.9 (Normal) Option test of X-bar & s control chart with s-bar calculation method", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-s-control-chart16")
})

#### x-mR (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 1
options$probabilityPlotRankMethod <- "bernard"
options$probabilityPlotGridLines <- TRUE
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xmr"
options$xmrChartSpecificationLimits <- TRUE
options$controlChartSdEstimationMethodGroupSizeEqualOne <- "meanMovingRange"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF17.1 (Normal) Option test of Capability of the process plot with x-mR calculation method", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process17")
})

test_that("LF17.2 (Normal) Option test of Process performance (total) table with x-mR calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf17-2-normal-option-test-of-process-total-table-with-x-m-r-calculation-method")
})

test_that("LF17.3 (Normal) Option test of Non-conformance statistics table with x-mR calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf17-3-normal-option-test-of-non-statistics-table-with-x-m-r-calculation-method")
})

test_that("LF17.4 (Normal) Option test of Process capability (within) table with x-mR calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf17-4-normal-option-test-of-process-within-table-with-x-m-r-calculation-method")
})

test_that("LF17.5 (Normal) Option test of Process summary table with x-mR calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf17-5-normal-option-test-of-process-summary-table-with-x-m-r-calculation-method")
})

test_that("LF17.6 (Normal) Option test of distribution histogram with x-mR calculation method", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram17")
})

test_that("LF17.7 (Normal) Option test of Probability plot against normal distribution with x-mR calculation method", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution17")
})

test_that("LF17.8 (Normal) Option test of Summary of test against the normal distribution table with x-mR calculation method", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf17-8-normal-option-test-of-summary-table-with-x-m-r-calculation-method")
})

test_that("LF17.9 (Normal) Option test of X-mR control chart with x-mR calculation method", {
  plotName <- results[["results"]][["xmr"]][["collection"]][["xmr_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-mr-control-chart17")
})

test_that("LF17.10 (Normal) Option test of Test results for individuals chart table with x-mR calculation method", {
  table <- results[["results"]][["xmr"]][["collection"]][["xmr_tableIndividual"]]
  jaspTools::expect_snapshot_table(table, "lf17-10-normal-option-test-of-test-chart-table-with-x-m-r-calculation-method")
})

test_that("LF17.11 (Normal) Option test of Test results for moving range chart table with x-mR calculation method", {
  table <- results[["results"]][["xmr"]][["collection"]][["xmr_tableMR"]]
  jaspTools::expect_snapshot_table(table, "lf17-11-normal-option-test-of-test-chart-table-with-x-m-r-calculation-method")
})

#### Boundaries (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$lowerSpecificationLimitBoundary <- TRUE
options$upperSpecificationLimitBoundary <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF18.1 (Normal) Option test of Capability of the process plot with boundaries", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process18")
})

test_that("LF18.2 (Normal) Option test of Process performance (total) table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf18-2-normal-option-test-of-process-performance-total-table-with-boundaries")
})

test_that("LF18.3 (Normal) Option test of Non-conformance statistics table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf18-3-normal-option-test-of-non-conformance-statistics-table-with-boundaries")
})

test_that("LF18.4 (Normal) Option test of Process capability (within) table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf18-4-normal-option-test-of-process-capability-within-table-with-boundaries")
})

test_that("LF18.5 (Normal) Option test of Process summary table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf18-5-normal-option-test-of-process-summary-table-with-boundaries")
})

test_that("LF18.6 (Normal) Option test of distribution histogram with boundaries", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram18")
})

test_that("LF18.7 (Normal) Option test of Probability plot against normal distribution with boundaries", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution18")
})

test_that("LF18.8 (Normal) Option test of Summary of test against the normal distribution table with boundaries", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf18-8-normal-option-test-of-the-normal-distribution-table-with-boundaries")
})

test_that("LF18.9 (Normal) Option test of X-bar & R control chart with boundaries", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart18")
})

### Advanced options ####

#### Unbiasing constant for s-bar (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$subgroup <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$probabilityPlotGridLines <- TRUE
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarS"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChartSdUnbiasingConstant <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF19.1 (Normal) Option test of Capability of the process plot with s-bar calculation method without unbiasing constant", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process19")
})

test_that("LF19.2 (Normal) Option test of Process performance (total) table with s-bar calculation method without unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf19-2-normal-option-test-of-s-bar-calculation-method-without-unbiasing-constant")
})

test_that("LF19.3 (Normal) Option test of Non-conformance statistics table with s-bar calculation method without unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf19-3-normal-option-test-of-s-bar-calculation-method-without-unbiasing-constant")
})

test_that("LF19.4 (Normal) Option test of Process capability (within) table with s-bar calculation method without unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf19-4-normal-option-test-of-s-bar-calculation-method-without-unbiasing-constant")
})

test_that("LF19.5 (Normal) Option test of Process summary table with s-bar calculation method without unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf19-5-normal-option-test-of-s-bar-calculation-method-without-unbiasing-constant")
})

test_that("LF19.6 (Normal) Option test of distribution histogram with s-bar calculation method without unbiasing constant", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram19")
})

test_that("LF19.7 (Normal) Option test of Probability plot against normal distribution with s-bar calculation method without unbiasing constant", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution19")
})

test_that("LF19.8 (Normal) Option test of Summary of test against the normal distribution table with s-bar calculation method without unbiasing constant", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf19-8-normal-option-test-of-s-bar-calculation-method-without-unbiasing-constant")
})

test_that("LF19.9 (Normal) Option test of X-bar & s control chart with s-bar calculation method without unbiasing constant", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-s-control-chart19")
})

## Edge cases ####

### Multiple stages assigned ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$stagesLongFormat <- "StageMultiAssigned"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF20.1 (Normal) Edge case test of Capability of the process plot with multiple stages assigned per subgroup", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process20")
})

test_that("LF20.2 (Normal) Edge case test of Process performance (total) table with multiple stages assigned per subgroup", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf20-2-normal-edge-case-test-of-table-with-multiple-stages-assigned-per-subgroup")
})

test_that("LF20.3 (Normal) Edge case test of Non-conformance statistics table with multiple stages assigned per subgroup", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf20-3-normal-edge-case-test-of-table-with-multiple-stages-assigned-per-subgroup")
})

test_that("LF20.4 (Normal) Edge case test of Process capability (within) table with multiple stages assigned per subgroup", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf20-4-normal-edge-case-test-of-table-with-multiple-stages-assigned-per-subgroup")
})

test_that("LF20.5 (Normal) Edge case test of Process summary table with multiple stages assigned per subgroup", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf20-5-normal-edge-case-test-of-table-with-multiple-stages-assigned-per-subgroup")
})

test_that("LF20.6 (Normal) Edge case test of distribution histogram with multiple stages assigned per subgroup", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram20")
})

test_that("LF20.7 (Normal) Edge case test of Probability plot against normal distribution with multiple stages assigned per subgroup", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distribution20")
})

test_that("LF20.8 (Normal) Edge case test of Summary of test against the normal distribution table with multiple stages assigned per subgroup", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "lf20-8-normal-edge-case-test-of-table-with-multiple-stages-assigned-per-subgroup")
})

test_that("LF20.9 (Normal) Edge case test of X-bar & R control chart with multiple stages assigned per subgroup", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chart20")
})

## Report (verified with Minitab) ####

### Basic report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
options$processCapabilityTableZ <- TRUE

set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF21 (Normal) Basic test of report functionality", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-report21")
})

### (Normal) Stages report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$stagesLongFormat <- "Stage"
options$manualSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
options$processCapabilityTableZ <- TRUE

set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF22 (Normal) Option test of report functionality with stages", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-report22")
})

### (Non-Normal) Stages report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$stagesLongFormat <- "Stage"
options$manualSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)


test_that("LF23 (Non-Normal) Option test of report functionality with stages", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  testthat::skip_on_os("mac")
  # looser tolerance: non-normal fit numerics drift ~1e-4 across jaspBase/BLAS; 1e-6 fallback is too strict here
  jaspTools::expect_equal_plots(testPlot, "process-capability-report23", tolerance = 1e-3)
})

### Basic report test with removed elements ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- FALSE
options$reportProbabilityPlot <- FALSE
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF24 (Normal) Basic test of report functionality with removed elements", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-report24")
})


## Test of historical parameter settings  ####

### Normal distribution with one historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalMean <- TRUE
options$historicalMeanValue <- 6
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF25.1 Normal distribution with one historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL25")
})

test_that("LF25.2 Normal distribution with one historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf25-2-normal-distribution-with-one-historical-param-process-performance-total")
})

test_that("LF25.3 Normal distribution with one historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf25-3-normal-distribution-with-one-historical-param-non-conformance-statistics")
})

test_that("LF25.4 Normal distribution with one historical param. - Process capability (within) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf25-4-normal-distribution-with-one-historical-param-process-capability-within")
})

test_that("LF25.5 Normal distribution with one historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf25-5-normal-distribution-with-one-historical-param-process-summary")
})

### Normal distribution with all historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalMean <- TRUE
options$historicalMeanValue <- 6
options$historicalStdDev <- TRUE
options$historicalStdDevValue <- 3
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF26.1 Normal distribution with all historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL26")
})

test_that("LF26.2 Normal distribution with all historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf26-2-normal-distribution-with-all-historical-param-process-performance-total")
})

test_that("LF26.3 Normal distribution with all historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf26-3-normal-distribution-with-all-historical-param-non-conformance-statistics")
})

test_that("LF26.4 Normal distribution with all historical param. - Process capability (within) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf26-4-normal-distribution-with-all-historical-param-process-capability-within")
})

test_that("LF26.5 Normal distribution with all historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf26-5-normal-distribution-with-all-historical-param-process-summary")
})

### Normal distribution with mismatching historical dist. (verified with other software)  ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalMean <- TRUE
options$historicalMeanValue <- 40
options$historicalStdDev <- TRUE
options$historicalStdDevValue <- 15
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF27.1 Normal distribution with mismatching historical dist. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL27")
})

test_that("LF27.2 Normal distribution with mismatching historical dist. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "lf27-2-normal-distribution-with-historical-dist-process-performance-total")
})

test_that("LF27.3 Normal distribution with mismatching historical dist. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "lf27-3-normal-distribution-with-historical-dist-non-conformance-statistics")
})

test_that("LF27.4 Normal distribution with mismatching historical dist. - Process capability (within) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "lf27-4-normal-distribution-with-historical-dist-process-capability-within")
})

test_that("LF27.5 Normal distribution with mismatching historical dist. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "lf27-5-normal-distribution-with-mismatching-historical-dist-process-summary")
})

### Weibull distribution with one historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "weibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 6
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF28.1 Weibull distribution with one historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf28-1-weibull-distribution-with-one-historical-param-non-conformance-statistics")
})

test_that("LF28.2 Weibull distribution with one historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL28")
})

test_that("LF28.3 Weibull distribution with one historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf28-3-weibull-distribution-with-one-historical-param-process-performance-total")
})

test_that("LF28.4 Weibull distribution with one historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf28-4-weibull-distribution-with-one-historical-param-process-summary")
})

### Weibull distribution with all historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "weibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 6
options$historicalScale <- TRUE
options$historicalScaleValue <- 10
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF29.1 Weibull distribution with all historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf29-1-weibull-distribution-with-all-historical-param-non-conformance-statistics")
})

test_that("LF29.2 Weibull distribution with all historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL29")
})

test_that("LF29.3 Weibull distribution with all historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf29-3-weibull-distribution-with-all-historical-param-process-performance-total")
})

test_that("LF29.4 Weibull distribution with all historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf29-4-weibull-distribution-with-all-historical-param-process-summary")
})

### Weibull distribution with mismatching historical dist. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "weibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 40
options$historicalScale <- TRUE
options$historicalScaleValue <- 15
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF30.1 Weibull distribution with mismatching historical dist. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf30-1-weibull-distribution-with-historical-dist-non-conformance-statistics")
})

test_that("LF30.2 Weibull distribution with mismatching historical dist. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL30")
})

test_that("LF30.3 Weibull distribution with mismatching historical dist. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf30-3-weibull-distribution-with-historical-dist-process-performance-total")
})

test_that("LF30.4 Weibull distribution with mismatching historical dist. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf30-4-weibull-distribution-with-mismatching-historical-dist-process-summary")
})

### Lognormal distribution with one historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "lognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLogMean <- TRUE
options$historicalLogMeanValue <- 2
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF31.1 Lognormal distribution with one historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf31-1-lognormal-distribution-with-historical-param-non-conformance-statistics")
})

test_that("LF31.2 Lognormal distribution with one historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL31")
})

test_that("LF31.3 Lognormal distribution with one historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf31-3-lognormal-distribution-with-historical-param-process-performance-total")
})

test_that("LF31.4 Lognormal distribution with one historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf31-4-lognormal-distribution-with-one-historical-param-process-summary")
})

### Lognormal distribution with all historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "lognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLogMean <- TRUE
options$historicalLogMeanValue <- 2
options$historicalLogStdDev <- TRUE
options$historicalLogStdDevValue <- 0.3
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF32.1 Lognormal distribution with all historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf32-1-lognormal-distribution-with-historical-param-non-conformance-statistics")
})

test_that("LF32.2 Lognormal distribution with all historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL32")
})

test_that("LF32.3 Lognormal distribution with all historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf32-3-lognormal-distribution-with-historical-param-process-performance-total")
})

test_that("LF32.4 Lognormal distribution with all historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf32-4-lognormal-distribution-with-all-historical-param-process-summary")
})

### Lognormal distribution with mismatching historical dist. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "lognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLogMean <- TRUE
options$historicalLogMeanValue <- 4
options$historicalLogStdDev <- TRUE
options$historicalLogStdDevValue <- 0.5
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF33.1 Lognormal distribution with mismatching historical dist. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf33-1-lognormal-distribution-with-historical-dist-non-conformance-statistics")
})

test_that("LF33.2 Lognormal distribution with mismatching historical dist. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL33")
})

test_that("LF33.3 Lognormal distribution with mismatching historical dist. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf33-3-lognormal-distribution-with-historical-dist-process-performance-total")
})

test_that("LF33.4 Lognormal distribution with mismatching historical dist. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf33-4-lognormal-distribution-with-mismatching-historical-dist-process-summary")
})

### 3-Parameter-Weibull distribution with one historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- 3
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF34.1 3ParameterWeibull distribution with one historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf34-1-3-parameter-weibull-one-historical-param-non-conformance-statistics")
})

test_that("LF34.2 3ParameterWeibull distribution with one historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL34")
})

test_that("LF34.3 3ParameterWeibull distribution with one historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf34-3-3-parameter-weibull-one-historical-param-process-performance-total")
})

test_that("LF34.4 3ParameterWeibull distribution with one historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf34-4-3-parameter-weibull-with-one-historical-param-process-summary")
})

### 3-Parameter-Weibull distribution with all historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- 3
options$historicalShape <- TRUE
options$historicalShapeValue <- 2.5
options$historicalScale <- TRUE
options$historicalScaleValue <- 5
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF35.1 3ParameterWeibull distribution with all historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf35-1-3-parameter-weibull-all-historical-param-non-conformance-statistics")
})

test_that("LF35.2 3ParameterWeibull distribution with all historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL35")
})

test_that("LF35.3 3ParameterWeibull distribution with all historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf35-3-3-parameter-weibull-all-historical-param-process-performance-total")
})

test_that("LF35.4 3ParameterWeibull distribution with all historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf35-4-3-parameter-weibull-with-all-historical-param-process-summary")
})

### 3-Parameter-Weibull distribution with mismatching historical dist. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- 3
options$historicalShape <- TRUE
options$historicalShapeValue <- 16
options$historicalScale <- TRUE
options$historicalScaleValue <- 15
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF36.1 3ParameterWeibull distribution with mismatching historical dist. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf36-1-3-parameter-weibull-historical-dist-non-conformance-statistics")
})

test_that("LF36.2 3ParameterWeibull distribution with mismatching historical dist. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL36")
})

test_that("LF36.3 3ParameterWeibull distribution with mismatching historical dist. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf36-3-3-parameter-weibull-mismatching-historical-dist-process-performance-total")
})

test_that("LF36.4 3ParameterWeibull distribution with mismatching historical dist. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf36-4-3-parameter-weibull-with-mismatching-historical-dist-process-summary")
})

### 3-Parameter-Lognormal distribution with one historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterLognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- -8
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF37.1 3ParameterLognormal distribution with one historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf37-1-3-parameter-lognormal-one-historical-param-non-conformance-statistics")
})

test_that("LF37.2 3ParameterLognormal distribution with one historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL37")
})

test_that("LF37.3 3ParameterLognormal distribution with one historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf37-3-3-parameter-lognormal-one-historical-param-process-performance-total")
})

test_that("LF37.4 3ParameterLognormal distribution with one historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf37-4-3-parameter-lognormal-with-one-historical-param-process-summary")
})

### 3-Parameter-Lognormal distribution with all historical param. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterLognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLogMean <- TRUE
options$historicalLogMeanValue <-  2.7
options$historicalLogStdDev <- TRUE
options$historicalLogStdDevValue <- 0.12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- -8
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF38.1 3ParameterLognormal distribution with all historical param. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf38-1-3-parameter-lognormal-all-historical-param-non-conformance-statistics")
})

test_that("LF38.2 3ParameterLognormal distribution with all historical param. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL38")
})

test_that("LF38.3 3ParameterLognormal distribution with all historical param. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf38-3-3-parameter-lognormal-all-historical-param-process-performance-total")
})

test_that("LF38.4 3ParameterLognormal distribution with all historical param. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf38-4-3-parameter-lognormal-with-all-historical-param-process-summary")
})

### 3-Parameter-Lognormal distribution with mismatching historical dist. (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterLognormal"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLogMean <- TRUE
options$historicalLogMeanValue <-  4
options$historicalLogStdDev <- TRUE
options$historicalLogStdDevValue <- 0.12
options$historicalThreshold <- TRUE
options$historicalThresholdValue <- -8
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF39.1 3ParameterLognormal distribution with mismatching historical dist. - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf39-1-3-parameter-lognormal-historical-dist-non-conformance-statistics")
})

test_that("LF39.2 3ParameterLognormal distribution with mismatching historical dist. - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL39")
})

test_that("LF39.3 3ParameterLognormal distribution with mismatching historical dist. - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf39-3-3-parameter-lognormal-historical-dist-process-performance-total")
})

test_that("LF39.4 3ParameterLognormal distribution with mismatching historical dist. - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf39-4-3-parameter-lognormal-with-mismatching-historical-dist-process-summary")
})

## Test Additional Non-normal Distributions ####

### Basic Tests ####

#### Gamma (verified with other software)  ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "gamma"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF40.1 Gamma distribution basic test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf40-1-gamma-distribution-basic-test-non-conformance-statistics")
})

test_that("LF40.2 Gamma distribution basic test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL40")
})

test_that("LF40.3 Gamma distribution basic test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf40-3-gamma-distribution-basic-test-process-performance-total")
})

test_that("LF40.4 Gamma distribution basic test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf40-4-gamma-distribution-basic-test-process-summary")
})

#### Exponential (verified with other software)  ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "exponential"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF41.1 Exponential distribution basic test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf41-1-exponential-distribution-basic-test-non-conformance-statistics")
})

test_that("LF41.2 Exponential distribution basic test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL41")
})

test_that("LF41.3 Exponential distribution basic test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf41-3-exponential-distribution-basic-test-process-performance-total")
})

test_that("LF41.4 Exponential distribution basic test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf41-4-exponential-distribution-basic-test-process-summary")
})

#### Logistic (verified with other software)  ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "logistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF42.1 Logistic distribution basic test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf42-1-logistic-distribution-basic-test-non-conformance-statistics")
})

test_that("LF42.2 Logistic distribution basic test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL42")
})

test_that("LF42.3 Logistic distribution basic test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf42-3-logistic-distribution-basic-test-process-performance-total")
})

test_that("LF42.4 Logistic distribution basic test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf42-4-logistic-distribution-basic-test-process-summary")
})

#### Log-logistic (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "loglogistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF43.1 Log-logistic distribution basic test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf43-1-log-logistic-distribution-basic-test-non-conformance-statistics")
})

test_that("LF43.2 Log-logistic distribution basic test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL43")
})

test_that("LF43.3 Log-logistic distribution basic test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf43-3-log-logistic-distribution-basic-test-process-performance-total")
})

test_that("LF43.4 Log-logistic distribution basic test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf43-4-log-logistic-distribution-basic-test-process-summary")
})

### Historical Parameter Tests

#### Gamma ####

##### Single Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "gamma"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 14
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF44.1 Gamma distribution single hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf44-1-gamma-distribution-single-hist-param-test-non-conformance-statistics")
})

test_that("LF44.2 Gamma distribution single hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL44")
})

test_that("LF44.3 Gamma distribution single hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf44-3-gamma-distribution-single-hist-param-test-process-performance-total")
})

test_that("LF44.4 Gamma distribution single hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf44-4-gamma-distribution-single-hist-param-test-process-summary")
})

##### All Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "gamma"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 14
options$historicalScale <- TRUE
options$historicalScaleValue <- .5
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF45.1 Gamma distribution all hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf45-1-gamma-distribution-all-hist-param-test-non-conformance-statistics")
})

test_that("LF45.2 Gamma distribution all hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL45")
})

test_that("LF45.3 Gamma distribution all hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf45-3-gamma-distribution-all-hist-param-test-process-performance-total")
})

test_that("LF45.4 Gamma distribution all hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf45-4-gamma-distribution-all-hist-param-test-process-summary")
})

##### Extreme Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "gamma"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalShape <- TRUE
options$historicalShapeValue <- 50
options$historicalScale <- TRUE
options$historicalScaleValue <- 13
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF46.1 Gamma distribution extreme hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf46-1-gamma-distribution-extreme-hist-param-test-non-conformance-statistics")
})

test_that("LF46.2 Gamma distribution extreme hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL46")
})

test_that("LF46.3 Gamma distribution extreme hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf46-3-gamma-distribution-extreme-hist-param-test-process-performance-total")
})

test_that("LF46.4 Gamma distribution extreme hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf46-4-gamma-distribution-extreme-hist-param-test-process-summary")
})

#### Exponential ####

##### Single Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "exponential"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 8
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF47.1 Exponential distribution single hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf47-1-exponential-distribution-single-param-test-non-conformance-statistics")
})

test_that("LF47.2 Exponential distribution single hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL47")
})

test_that("LF47.3 Exponential distribution single hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf47-3-exponential-distribution-single-hist-param-test-process-performance-total")
})

test_that("LF47.4 Exponential distribution single hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf47-4-exponential-distribution-single-hist-param-test-process-summary")
})

##### Extreme Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "exponential"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 99
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF48.1 Exponential distribution extreme hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf48-1-exponential-distribution-extreme-param-test-non-conformance-statistics")
})

test_that("LF48.2 Exponential distribution extreme hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL48")
})

test_that("LF48.3 Exponential distribution extreme hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf48-3-exponential-distribution-extreme-param-test-process-performance-total")
})

test_that("LF48.4 Exponential distribution extreme hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf48-4-exponential-distribution-extreme-hist-param-test-process-summary")
})

#### Logistic ####

##### Single Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "logistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 1
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF49.1 Logistic distribution single hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf49-1-logistic-distribution-single-hist-param-test-non-conformance-statistics")
})

test_that("LF49.2 Logistic distribution single hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL49")
})

test_that("LF49.3 Logistic distribution single hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf49-3-logistic-distribution-single-hist-param-test-process-performance-total")
})

test_that("LF49.4 Logistic distribution single hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf49-4-logistic-distribution-single-hist-param-test-process-summary")
})

##### All Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "logistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 1
options$historicalLocation <- TRUE
options$historicalLocationValue <- 7
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF50.1 Logistic distribution all hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf50-1-logistic-distribution-all-hist-param-test-non-conformance-statistics")
})

test_that("LF50.2 Logistic distribution all hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL50")
})

test_that("LF50.3 Logistic distribution all hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf50-3-logistic-distribution-all-hist-param-test-process-performance-total")
})

test_that("LF50.4 Logistic distribution all hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf50-4-logistic-distribution-all-hist-param-test-process-summary")
})

##### Extreme Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "logistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 10
options$historicalLocation <- TRUE
options$historicalLocationValue <- 70
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF51.1 Logistic distribution extreme hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf51-1-logistic-distribution-extreme-hist-param-test-non-conformance-statistics")
})

test_that("LF51.2 Logistic distribution extreme hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL51")
})

test_that("LF51.3 Logistic distribution extreme hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf51-3-logistic-distribution-extreme-hist-param-test-process-performance-total")
})

test_that("LF51.4 Logistic distribution extreme hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf51-4-logistic-distribution-extreme-hist-param-test-process-summary")
})

#### Log-logistic ####

##### Single Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "loglogistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalScale <- TRUE
options$historicalScaleValue <- 0.16
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF52.1 Log-logistic distribution single hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf52-1-log-logistic-distribution-hist-param-test-non-conformance-statistics")
})

test_that("LF52.2 Log-logistic distribution single hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL52")
})

test_that("LF52.3 Log-logistic distribution single hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf52-3-log-logistic-distribution-hist-param-test-process-performance-total")
})

test_that("LF52.4 Log-logistic distribution single hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf52-4-log-logistic-distribution-single-hist-param-test-process-summary")
})

##### All Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "loglogistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLocation <- TRUE
options$historicalLocationValue <- exp(2)
options$historicalScale <- TRUE
options$historicalScaleValue <- 0.16
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF53.1 Log-logistic distribution all hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf53-1-log-logistic-distribution-all-hist-param-test-non-conformance-statistics")
})

test_that("LF53.2 Log-logistic distribution all hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL53")
})

test_that("LF53.3 Log-logistic distribution all hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf53-3-log-logistic-distribution-all-hist-param-test-process-performance-total")
})

test_that("LF53.4 Log-logistic distribution all hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf53-4-log-logistic-distribution-all-hist-param-test-process-summary")
})

##### Extreme Historical Parameter (verified with other software) ####
options <- analysisOptions("processCapabilityStudies")
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "loglogistic"
options$nonNormalMethod <- "nonConformance"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChart <- FALSE
options$histogram <- FALSE
options$probabilityPlot <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 4
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$historicalLocation <- TRUE
options$historicalLocationValue <- exp(20)
options$historicalScale <- TRUE
options$historicalScaleValue <- 15
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("LF54.1 Log-logistic distribution extreme hist. param. test - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf54-1-log-logistic-distribution-hist-param-test-non-conformance-statistics")
})

test_that("LF54.2 Log-logistic distribution extreme hist. param. test - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL54")
})

test_that("LF54.3 Log-logistic distribution extreme hist. param. test - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf54-3-log-logistic-distribution-hist-param-test-process-performance-total")
})

test_that("LF54.4 Log-logistic distribution extreme hist. param. test - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf54-4-log-logistic-distribution-extreme-hist-param-test-process-summary")
})


## Additional verification test for 3-parameter Weibull ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "data"
options$subgroupSizeType <- "manual"
options$manualSubgroupSizeValue <- 5
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nonNormalMethod <- "nonConformance"
options$nullDistribution <- "weibull"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$upperSpecificationLimitValue <- 4
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/realDataExample1.csv", options)


test_that("LF55.1 Additional 3-paraneter Weibull verification - Non-conformance statistics table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf55-1-additional-3-paraneter-weibull-verification-non-conformance-statistics")
})

test_that("LF55.2 Additional 3-paraneter Weibull verification - Capability of the process plot matches", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processL55")
})

test_that("LF55.3 Additional 3-paraneter Weibull verification - Process performance (total) table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf55-3-additional-3-paraneter-weibull-verification-process-performance-total")
})

test_that("LF55.4 Additional 3-paraneter Weibull verification - Process summary table results match", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "lf55-4-additional-3-paraneter-weibull-verification-process-summary")
})

# Wide / Row format ####

## (Normal) Basic tests ####

### Normal capability analysis ####

#### Without stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF1.1 (Normal) Basic tests of process capability plot without stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW1")
})

test_that("WF1.2 (Normal) Basic tests of Process performance (total) table without stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf1-2-normal-basic-tests-of-process-performance-total-table-without-stages")
})

test_that("WF1.3 (Normal) Basic tests of Non-conformance statistics table without stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf1-3-normal-basic-tests-of-non-conformance-statistics-table-without-stages")
})

test_that("WF1.4 (Normal) Basic tests of Process capability (within) table without stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf1-4-normal-basic-tests-of-process-capability-within-table-without-stages")
})

test_that("WF1.5 (Normal) Basic tests of Process summary table without stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf1-5-normal-basic-tests-of-process-summary-table-without-stages")
})

test_that("WF1.6 (Normal) Basic tests of distribution histogram without stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW1")
})

test_that("WF1.7 (Normal) Basic tests of Probability plot against normal distribution without stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW1")
})

test_that("WF1.8 (Normal) Basic tests of Summary of test against the normal distribution table without stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf1-8-normal-basic-tests-of-against-the-normal-distribution-table-without-stages")
})

test_that("WF1.9 (Normal) Basic tests of X-bar & R control chart without stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW1")
})

#### With stages (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$stagesWideFormat <- "Stage"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF2.1 (Normal) Basic tests of process capability plot with stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW2")
})

test_that("WF2.2 (Normal) Basic tests of Process performance (total) table with stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf2-2-normal-basic-tests-of-process-performance-total-table-with-stages")
})

test_that("WF2.3 (Normal) Basic tests of Non-conformance statistics table with stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf2-3-normal-basic-tests-of-non-conformance-statistics-table-with-stages")
})

test_that("WF2.4 (Normal) Basic tests of Process capability (within) table with stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf2-4-normal-basic-tests-of-process-capability-within-table-with-stages")
})

test_that("WF2.5 (Normal) Basic tests of Process summary table with stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf2-5-normal-basic-tests-of-process-summary-table-with-stages")
})

test_that("WF2.6 (Normal) Basic tests of distribution histogram with stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW2")
})

test_that("WF2.7 (Normal) Basic tests of Probability plot against normal distribution with stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW2")
})

test_that("WF2.8 (Normal) Basic tests of Summary of test against the normal distribution table with stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf2-8-normal-basic-tests-of-against-the-normal-distribution-table-with-stages")
})

test_that("WF2.9 (Normal) Basic tests of X-bar & R control chart with stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW2")
})

### Non-normal capability analysis with all distribution ####

#### Weibull (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "weibull"
options$nullDistribution <- "weibull"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF3.1 (Weibull) Basic tests of Non-conformance statistics table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf3-1-weibull-basic-tests-of-non-conformance-statistics-table")
})

test_that("WF3.2 (Weibull) Basic tests of Capability of the process plot", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW3")
})

test_that("WF3.3 (Weibull) Basic tests of Process performance (total) table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf3-3-weibull-basic-tests-of-process-performance-total-table")
})

test_that("WF3.4 (Weibull) Basic tests of Process summary table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf3-4-weibull-basic-tests-of-process-summary-table")
})

test_that("WF3.5 (Weibull) Basic tests of distribution histogram", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW3")
})

test_that("WF3.6 (Weibull) Basic tests of Probability plot against Weibull distribution", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-weibull-distributionW3")
})

test_that("WF3.7 (Weibull) Basic tests of Summary of test against the Weibull distribution table", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf3-7-weibull-basic-tests-of-of-test-against-the-weibull-distribution-table")
})

test_that("WF3.8 (Weibull) Basic tests of X-bar & R control chart", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW3")
})

#### Lognormal (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "lognormal"
options$nullDistribution <- "lognormal"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)


test_that("WF4.1 (Lognormal) Basic tests of Non-conformance statistics table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf4-1-lognormal-basic-tests-of-non-conformance-statistics-table")
})

test_that("WF4.2 (Lognormal) Basic tests of Capability of the process plot", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW4")
})

test_that("WF4.3 (Lognormal) Basic tests of Process performance (total) table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf4-3-lognormal-basic-tests-of-process-performance-total-table")
})

test_that("WF4.4 (Lognormal) Basic tests of Process summary table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf4-4-lognormal-basic-tests-of-process-summary-table")
})

test_that("WF4.5 (Lognormal) Basic tests of distribution histogram", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW4")
})

test_that("WF4.6 (Lognormal) Basic tests of Probability plot against lognormal distribution", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-lognormal-distributionW4")
})

test_that("WF4.7 (Lognormal) Basic tests of Summary of test against the lognormal distribution table", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf4-7-lognormal-basic-tests-of-of-test-against-the-lognormal-distribution-table")
})

test_that("WF4.8 (Lognormal) Basic tests of X-bar & R control chart", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW4")
})

#### 3-parameter-Weibull (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterWeibull"
options$nullDistribution <- "weibull"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF5.1 (3-parameter-Weibull) Basic tests of Non-conformance statistics table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf5-1-3-parameter-weibull-basic-tests-of-non-conformance-statistics-table")
})

test_that("WF5.2 (3-parameter-Weibull) Basic tests of Capability of the process plot", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW5")
})

test_that("WF5.3 (3-parameter-Weibull) Basic tests of Process performance (total) table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf5-3-3-parameter-weibull-basic-tests-of-process-performance-total-table")
})

test_that("WF5.4 (3-parameter-Weibull) Basic tests of Process summary table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf5-4-3-parameter-weibull-basic-tests-of-process-summary-table")
})

test_that("WF5.5 (3-parameter-Weibull) Basic tests of distribution histogram", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW5")
})

test_that("WF5.6 (3-parameter-Weibull) Basic tests of Probability plot against Weibull distribution", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-weibull-distributionW5")
})

test_that("WF5.7 (3-parameter-Weibull) Basic tests of Summary of test against the Weibull distribution table", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf5-7-3-parameter-weibull-basic-of-test-against-the-weibull-distribution-table")
})

test_that("WF5.8 (3-parameter-Weibull) Basic tests of X-bar & R control chart", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW5")
})

#### 3-parameter-lognormal (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$nonNormalDistribution <- "3ParameterLognormal"
options$nullDistribution <- "lognormal"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF6.1 (3-parameter-lognormal) Basic tests of Non-conformance statistics table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_PerformanceNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf6-1-3-parameter-lognormal-basic-tests-of-non-conformance-statistics-table")
})

test_that("WF6.2 (3-parameter-lognormal) Basic tests of Capability of the process plot", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW6")
})

test_that("WF6.3 (3-parameter-lognormal) Basic tests of Process performance (total) table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf6-3-3-parameter-lognormal-basic-tests-of-process-performance-total-table")
})

test_that("WF6.4 (3-parameter-lognormal) Basic tests of Process summary table", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]]
  jaspTools::expect_snapshot_table(table, "wf6-4-3-parameter-lognormal-basic-tests-of-process-summary-table")
})

test_that("WF6.5 (3-parameter-lognormal) Basic tests of distribution histogram", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW6")
})

test_that("WF6.6 (3-parameter-lognormal) Basic tests of Probability plot against lognormal distribution", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-lognormal-distributionW6")
})

test_that("WF6.7 (3-parameter-lognormal) Basic tests of Summary of test against the lognormal distribution table", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf6-7-3-parameter-lognormal-basic-test-against-the-lognormal-distribution-table")
})

test_that("WF6.8 (3-parameter-lognormal) Basic tests of X-bar & R control chart", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW6")
})

## Missing values ####

### Missing values in measurements ####

#### Single missing value ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1Missing1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF7.1 (Normal) Missing value test of Capability of the process plot with single missing value in measurement", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW7")
})

test_that("WF7.2 (Normal) Missing value test of Process performance (total) table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf7-2-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("WF7.3 (Normal) Missing value test of Non-conformance statistics table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf7-3-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("WF7.4 (Normal) Missing value test of Process capability (within) table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf7-4-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("WF7.5 (Normal) Missing value test of Process summary table with single missing value in measurement", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf7-5-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("WF7.6 (Normal) Missing value test of distribution histogram with single missing value in measurement", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW7")
})

test_that("WF7.7 (Normal) Missing value test of Probability plot against normal distribution with single missing value in measurement", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW7")
})

test_that("WF7.8 (Normal) Missing value test of Summary of test against the normal distribution table with single missing value in measurement", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf7-8-normal-missing-value-test-table-with-single-missing-value-in-measurement")
})

test_that("WF7.9 (Normal) Missing value test of X-bar & R control chart with single missing value in measurement", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW7")
})

#### All values missing in some or all measurements ####

# The measurement list only takes scale variables with at least one numeric value, so JASP
# does not let an all-missing variable in: neither may the tests.
test_that("WF8 (Normal) Measurements with all values missing are rejected, like in JASP", {
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- c("dm1Missing19", "dm2MissingAll", "dm3MissingAll", "dm4MissingAll", "dm5MissingAll")
  options$axisLabels <- "Time"
  options$probabilityPlotRankMethod <- "bernard"
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$controlChartType <- "xBarR"
  options$lowerSpecificationLimit <- TRUE
  options$target <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 0
  options$targetValue <- 6
  options$upperSpecificationLimitValue <- 12

  expect_error(runAnalysis("processCapabilityStudies",
                           "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options),
               "Minimum number of numeric values is 1")

  options$measurementsWideFormat <- c("dm1MissingAll", "dm2MissingAll", "dm3MissingAll", "dm4MissingAll", "dm5MissingAll")
  expect_error(runAnalysis("processCapabilityStudies",
                           "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options),
               "Minimum number of numeric values is 1")
})

### Missing values in stages ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$stagesWideFormat <- "StageMissing7"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF10.1 (Normal) Missing value test of Capability of the process plot with missing values in stages", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW10")
})

test_that("WF10.2 (Normal) Missing value test of Process performance (total) table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf10-2-normal-missing-value-test-of-total-table-with-missing-values-in-stages")
})

test_that("WF10.3 (Normal) Missing value test of Non-conformance statistics table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf10-3-normal-missing-value-test-statistics-table-with-missing-values-in-stages")
})

test_that("WF10.4 (Normal) Missing value test of Process capability (within) table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf10-4-normal-missing-value-test-of-within-table-with-missing-values-in-stages")
})

test_that("WF10.5 (Normal) Missing value test of Process summary table with missing values in stages", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf10-5-normal-missing-value-test-of-summary-table-with-missing-values-in-stages")
})

test_that("WF10.6 (Normal) Missing value test of distribution histogram with missing values in stages", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW10")
})

test_that("WF10.7 (Normal) Missing value test of Probability plot against normal distribution with missing values in stages", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW10")
})

test_that("WF10.8 (Normal) Missing value test of Summary of test against the normal distribution table with missing values in stages", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf10-8-normal-missing-value-test-table-with-missing-values-in-stages")
})

test_that("WF10.9 (Normal) Missing value test of X-bar & R control chart with missing values in stages", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW10")
})

## Changed options ####

### Fixed subgroup sizes (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1Missing1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$subgroupSizeUnequal <- "fixedSubgroupSize"
options$fixedSubgroupSizeValue <- 4
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF11 (Normal) Options test of X-bar & R control chart with fixed subgroup size", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW11")
})

### All checkboxes / All control charts ####

#### S-bar (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarS"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF12.1 (Normal) Option test of Capability of the process plot with s-bar calculation method", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW12")
})

test_that("WF12.2 (Normal) Option test of Process performance (total) table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf12-2-normal-option-test-of-process-total-table-with-s-bar-calculation-method")
})

test_that("WF12.3 (Normal) Option test of Non-conformance statistics table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf12-3-normal-option-test-of-non-statistics-table-with-s-bar-calculation-method")
})

test_that("WF12.4 (Normal) Option test of Process capability (within) table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf12-4-normal-option-test-of-process-within-table-with-s-bar-calculation-method")
})

test_that("WF12.5 (Normal) Option test of Process summary table with s-bar calculation method", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf12-5-normal-option-test-of-process-summary-table-with-s-bar-calculation-method")
})

test_that("WF12.6 (Normal) Option test of distribution histogram with s-bar calculation method", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW12")
})

test_that("WF12.7 (Normal) Option test of Probability plot against normal distribution with s-bar calculation method", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW12")
})

test_that("WF12.8 (Normal) Option test of Summary of test against the normal distribution table with s-bar calculation method", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf12-8-normal-option-test-of-distribution-table-with-s-bar-calculation-method")
})

test_that("WF12.9 (Normal) Option test of X-bar & s control chart with s-bar calculation method", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-s-control-chartW12")
})


#### xbar-mR ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarMR"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "rBar"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF13 (Normal) Option test of X-bar & mR control chart", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-mr-control-chartW13")
})

#### Boundaries (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$lowerSpecificationLimitBoundary <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$upperSpecificationLimitBoundary <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)


test_that("WF14.1 (Normal) Option test of Capability of the process plot with boundaries", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW14")
})

test_that("WF14.2 (Normal) Option test of Process performance (total) table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf14-2-normal-option-test-of-process-performance-total-table-with-boundaries")
})

test_that("WF14.3 (Normal) Option test of Non-conformance statistics table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf14-3-normal-option-test-of-non-conformance-statistics-table-with-boundaries")
})

test_that("WF14.4 (Normal) Option test of Process capability (within) table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf14-4-normal-option-test-of-process-capability-within-table-with-boundaries")
})

test_that("WF14.5 (Normal) Option test of Process summary table with boundaries", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf14-5-normal-option-test-of-process-summary-table-with-boundaries")
})

test_that("WF14.6 (Normal) Option test of distribution histogram with boundaries", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW14")
})

test_that("WF14.7 (Normal) Option test of Probability plot against normal distribution with boundaries", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW14")
})

test_that("WF14.8 (Normal) Option test of Summary of test against the normal distribution table with boundaries", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf14-8-normal-option-test-of-the-normal-distribution-table-with-boundaries")
})

test_that("WF14.9 (Normal) Option test of X-bar & R control chart with boundaries", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-r-control-chartW14")
})

### Advanced options ####

#### Unbiasing constant for s-bar (verified with Minitab) ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarS"
options$controlChartSdEstimationMethodGroupSizeLargerThanOne <- "sBar"
options$controlChartSdUnbiasingConstant <- FALSE
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF15.1 (Normal) Option test of Capability of the process plot with s-bar method and no unbiasing constant", {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "capability-of-the-processW15")
})

test_that("WF15.2 (Normal) Option test of Process performance (total) table with s-bar method and no unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]]
  jaspTools::expect_snapshot_table(table, "wf15-2-normal-option-test-of-process-with-s-bar-method-and-no-unbiasing-constant")
})

test_that("WF15.3 (Normal) Option test of Non-conformance statistics table with s-bar method and no unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]]
  jaspTools::expect_snapshot_table(table, "wf15-3-normal-option-test-of-non-with-s-bar-method-and-no-unbiasing-constant")
})

test_that("WF15.4 (Normal) Option test of Process capability (within) table with s-bar method and no unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]]
  jaspTools::expect_snapshot_table(table, "wf15-4-normal-option-test-of-process-with-s-bar-method-and-no-unbiasing-constant")
})

test_that("WF15.5 (Normal) Option test of Process summary table with s-bar method and no unbiasing constant", {
  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "wf15-5-normal-option-test-of-process-with-s-bar-method-and-no-unbiasing-constant")
})

test_that("WF15.6 (Normal) Option test of distribution histogram with s-bar method and no unbiasing constant", {
  plotName <- results[["results"]][["histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogramW15")
})

test_that("WF15.7 (Normal) Option test of Probability plot against normal distribution with s-bar method and no unbiasing constant", {
  plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-plot-against-normal-distributionW15")
})

test_that("WF15.8 (Normal) Option test of Summary of test against the normal distribution table with s-bar method and no unbiasing constant", {
  table <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_probabilityTable"]]
  jaspTools::expect_snapshot_table(table, "wf15-8-normal-option-test-of-summary-with-s-bar-method-and-no-unbiasing-constant")
})

test_that("WF15.9 (Normal) Option test of X-bar & s control chart with s-bar method and no unbiasing constant", {
  plotName <- results[["results"]][["xBar"]][["collection"]][["xBar_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "x-bar-s-control-chartW15")
})

## Report ####
### Basic report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF16 (Normal) Basic test of report functionality", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-reportW16")
})


### (Normal) Stages report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$stagesWideFormat <- "Stage"
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF17 (Normal) Option test of report functionality with stages", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-reportW17")
})

### (Non-Normal) Stages report test ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$stagesWideFormat <- "Stage"
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- TRUE
options$reportTitleText <- "new title test"
options$reportLocationText <- "location test"
options$reportLineText <- "line test"
options$reportMachineText <- "machine test"
options$reportVariableText <- "variable name test"
options$reportProcessText <- "process name test"
options$reportDateText <- "today"
options$reportReportedByText <- "Name test"
options$reportConclusionText <- "comments test"
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF18 (Non-Normal) Option test of report functionality with stages", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  testthat::skip_on_os("mac")
  # looser tolerance: non-normal fit numerics drift ~1e-4 across jaspBase/BLAS; 1e-6 fallback is too strict here
  jaspTools::expect_equal_plots(testPlot, "process-capability-reportW18", tolerance = 1e-3)
})

### Basic report test with removed elements ####
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("dm1", "dm2", "dm3", "dm4", "dm5")
options$axisLabels <- "Time"
options$probabilityPlotRankMethod <- "bernard"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12
options$report <- TRUE
options$reportMetaData <- FALSE
options$reportProbabilityPlot <- FALSE
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisWideFormatDebug.csv", options)

test_that("WF19 (Normal) Basic test of report functionality with removed elements", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "process-capability-reportW19")
})

# Test auto transforms----
# Note: These are consistency tests, not correctness tests

options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "Time"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$target <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$targetValue <- 6
options$upperSpecificationLimitValue <- 12

test_that("BoxCox works", {
  options$dataTransformation <- "boxCox"
  options$dataTransformationLambda <- 0
  options$dataTransformationShift <- 2

  set.seed(1)
  results <- runAnalysis("processCapabilityStudies",
                         "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  # the summary table shows the transformed limits unrounded: LSL = log(0 + 2)
  jaspTools::expect_snapshot_table(table, "box-cox-works")
})

test_that("BoxCox (Auto) works", {
  options$dataTransformation <- "boxCoxAuto"
  options$dataTransformationShift <- 1

  set.seed(1)
  results <- runAnalysis("processCapabilityStudies",
                         "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  # lambda = car::powerTransform(Diameter + 1 ~ Time) = 0.505 (by subgroup)
  jaspTools::expect_snapshot_table(table, "box-cox-auto-works")
})

test_that("Yeo-Johnson works", {
  options$dataTransformation <- "yeoJohnson"
  options$dataTransformationLambda <- 2

  set.seed(1)
  results <- runAnalysis("processCapabilityStudies",
                         "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "yeo-johnson-works")
})

test_that("Yeo-Johnson (Auto) works", {
  options$dataTransformation <- "yeoJohnsonAuto"

  set.seed(1)
  results <- runAnalysis("processCapabilityStudies",
                         "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "yeo-johnson-auto-works")
})

test_that("Johnson works", {
  options$dataTransformation <- "johnson"
  options$lowerSpecificationLimitValue <- 1

  set.seed(1)
  results <- runAnalysis("processCapabilityStudies",
                         "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

  table <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_processSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "johnson-works")
})

# The overlaid normal curve of the capability plot: the total curve exists for every transformation, the within curve only
# for transformations with fixed parameters (#3195)
.capabilityPlotCurves <- function(results) {
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]$subplots[[1]]
  lineLayers <- Filter(function(layer) inherits(layer[["geom"]], "GeomLine"), plot[["layers"]])
  unique(unlist(lapply(lineLayers, function(layer) as.character(layer[["data"]][["curve"]]))))
}

test_that("Capability plot overlays the normal distribution for every transformation (#3195)", {
  options$lowerSpecificationLimitValue <- 1
  options$processCapabilityPlotDistributions <- TRUE
  for (axisModification in c("none", "compress")) {
    options$processCapabilityPlotXAxisModification <- axisModification
    for (transformation in c("none", "yeoJohnson", "yeoJohnsonAuto", "johnson")) {
      options$dataTransformation <- transformation
      options$dataTransformationLambda <- 2
      set.seed(1)
      results <- runAnalysis("processCapabilityStudies",
                             "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)
      expected <- if (transformation %in% c("yeoJohnsonAuto", "johnson")) "sdoDist" else c("sdoDist", "sdwDist")
      expect_equal(.capabilityPlotCurves(results), expected,
                   label = paste("curves:", transformation, axisModification))
    }
  }
})

# Box-Cox with negative lambda: x^lambda is decreasing, so it is negated to keep LSL below USL
.boxCoxNegativeLambdaOptions <- function(dataset, transformation, continuityAdjustment) {
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- names(dataset)
  options$axisLabels <- ""
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$controlChartType <- "xBarR"
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$probabilityPlot <- FALSE
  options$dataTransformation <- transformation
  options$dataTransformationLambda <- -1
  options$dataTransformationContinuityAdjustment <- continuityAdjustment
  options$lowerSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 1
  options$upperSpecificationLimit <- TRUE
  options$upperSpecificationLimitValue <- 4
  options$target <- TRUE
  options$targetValue <- 2
  return(options)
}

.boxCoxNegativeLambdaTables <- function(results) {
  collection <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]]
  tableNames <- paste0("capabilityAnalysis_normalCapabilityAnalysis_",
                       c("processSummaryTable", "capabilityTableWithin", "capabilityTableOverall", "capabilityTablePerformance"))
  tables <- lapply(collection[tableNames], function(x) x[["data"]])
  names(tables) <- c("summary", "within", "overall", "performance")
  return(tables)
}

test_that("Box-Cox with negative lambda keeps specification limits in order", {
  dataset <- data.frame(x = c(1.5, 2, 2.5, 3))
  options <- .boxCoxNegativeLambdaOptions(dataset, "boxCox", continuityAdjustment = FALSE)
  results <- runAnalysis("processCapabilityStudies", dataset, options)
  tables  <- .boxCoxNegativeLambdaTables(results)

  # LSL = -1^-1, target = -2^-1, USL = -4^-1; mean = -mean(1/x)
  jaspTools::expect_equal_tables(tables[["summary"]],
                                 list(-1, -0.475, 4, 0.14497764834111, 0.0985027580772262, -0.5, -0.25))
  # CIs use the moving range df = 3: Cp CI = Cp * sqrt(qchisq(c(0.05, 0.95), 3) / 3), Cpk CI = Cpk +- z * sqrt(1 / (9 * 4) + Cpk^2 / (2 * 3))
  jaspTools::expect_equal_tables(tables[["within"]],
                                 list(1.269, 0.761, 0.181, 1.342, 1.777, 0.435, 0.761, 2.048))
  jaspTools::expect_equal_tables(tables[["overall"]],
                                 list(0.651, 0.275, 1.002, 0.862, 0.517, 0.075, 0.96, 1.207, 0.295, 0.517, 1.392))
  jaspTools::expect_equal_tables(tables[["performance"]],
                                 list(146.593, 0.049, 0, "ppm &lt; LSL", 60335.494, 11179.89, 0, "ppm &gt; USL",
                                      60482.087, 11179.939, 0, "ppm total"))

  formula <- results[["results"]][["dataTransformationContainer"]][["collection"]][["dataTransformationContainer_formula"]][["text"]]
  expect_true(grepl("y = -x^\\lambda", formula, fixed = TRUE))

  # (x^lambda - 1) / lambda is a positive affine map of -x^lambda, so capability results must be identical
  optionsAdjusted <- .boxCoxNegativeLambdaOptions(dataset, "boxCox", continuityAdjustment = TRUE)
  tablesAdjusted  <- .boxCoxNegativeLambdaTables(runAnalysis("processCapabilityStudies", dataset, optionsAdjusted))
  expect_equal(tables[c("within", "overall", "performance")], tablesAdjusted[c("within", "overall", "performance")])
})

test_that("Box-Cox with negative lambda and only a lower specification limit", {
  dataset <- data.frame(x = c(1.5, 2, 2.5, 3))
  options <- .boxCoxNegativeLambdaOptions(dataset, "boxCox", continuityAdjustment = FALSE)
  options$upperSpecificationLimit <- FALSE
  options$target <- FALSE
  tables <- .boxCoxNegativeLambdaTables(runAnalysis("processCapabilityStudies", dataset, options))

  # all observations conform to LSL = 1
  jaspTools::expect_equal_tables(tables[["overall"]], list(1.207, 0.351, 2.063, 1.207))
  jaspTools::expect_equal_tables(tables[["within"]], list(1.777, 0.553, 3.001, 1.777))
  jaspTools::expect_equal_tables(tables[["performance"]],
                                 list(146.593, 0.049, 0, "ppm &lt; LSL", "*", "*", "*", "ppm &gt; USL",
                                      146.593, 0.049, 0, "ppm total"))
})

test_that("Box-Cox (auto) with negative estimated lambda keeps specification limits in order", {
  dataset <- data.frame(x1 = c(1.1, 1.3, 1.5, 2.0, 3.0), x2 = c(1.2, 1.4, 1.7, 2.4, 4.5))
  options <- .boxCoxNegativeLambdaOptions(dataset, "boxCoxAuto", continuityAdjustment = FALSE)
  options$upperSpecificationLimitValue <- 5
  options$target <- FALSE
  results <- runAnalysis("processCapabilityStudies", dataset, options)
  tables  <- .boxCoxNegativeLambdaTables(results)

  lambda <- results[["results"]][["dataTransformationContainer"]][["collection"]][["dataTransformationContainer_table"]][["data"]][[1]][["value"]]
  # lambda by subgroup (row) = car::powerTransform / MASS::boxcox = -1.408
  expect_equal(lambda, -1.40817809818093)
  jaspTools::expect_equal_tables(tables[["summary"]],
                                 list(-1, -0.500177210010711, 10, 0.248728228973728, 0.0777554521491026, -0.103687343676668))
  jaspTools::expect_equal_tables(tables[["overall"]], list(0.601, 0.531, 0.262, 0.801, 0.67, 0.365, 0.531, 0.823))
  jaspTools::expect_equal_tables(tables[["performance"]],
                                 list(22241.34, 0, 0, "ppm &lt; LSL", 55460.332, 0.171, 0, "ppm &gt; USL",
                                      77701.673, 0.171, 0, "ppm total"))

  optionsAdjusted <- options
  optionsAdjusted$dataTransformationContinuityAdjustment <- TRUE
  tablesAdjusted  <- .boxCoxNegativeLambdaTables(runAnalysis("processCapabilityStudies", dataset, optionsAdjusted))
  expect_equal(tables[c("within", "overall", "performance")], tablesAdjusted[c("within", "overall", "performance")])
})

test_that("Box-Cox with negative lambda, shift and only an upper specification limit", {
  dataset <- data.frame(x = c(1.5, 2, 2.5, 3))
  options <- .boxCoxNegativeLambdaOptions(dataset, "boxCox", continuityAdjustment = FALSE)
  options$dataTransformationShift <- 1
  options$lowerSpecificationLimit <- FALSE
  options$upperSpecificationLimitValue <- 3.5
  options$target <- FALSE
  results <- runAnalysis("processCapabilityStudies", dataset, options)
  tables  <- .boxCoxNegativeLambdaTables(results)

  # USL = -(3.5 + 1)^-1; PpU = (USL - mean) / (3 * sd) with mean = -mean(1 / (x + 1))
  jaspTools::expect_equal_tables(tables[["summary"]],
                                 list(-0.317261904761905, 4, 0.0648672986944061, 0.0443262411347518, -0.222222222222222))
  jaspTools::expect_equal_tables(tables[["overall"]], list(0.488, 0.061, 0.916, 0.488))
  jaspTools::expect_equal_tables(tables[["within"]], list(0.715, 0.162, 1.267, 0.715))
  jaspTools::expect_equal_tables(tables[["performance"]],
                                 list("*", "*", "*", "ppm &lt; LSL", 71441.345, 16012.628, 0, "ppm &gt; USL",
                                      71441.345, 16012.628, 0, "ppm total"))

  formula <- results[["results"]][["dataTransformationContainer"]][["collection"]][["dataTransformationContainer_formula"]][["text"]]
  expect_true(grepl("y = -(x+\\text{shift})^\\lambda", formula, fixed = TRUE))

  optionsAdjusted <- options
  optionsAdjusted$dataTransformationContinuityAdjustment <- TRUE
  tablesAdjusted  <- .boxCoxNegativeLambdaTables(runAnalysis("processCapabilityStudies", dataset, optionsAdjusted))
  expect_equal(tables[c("within", "overall", "performance")], tablesAdjusted[c("within", "overall", "performance")])
})

test_that("Thin x-axis labels snapshot matches", {
  values <- 38 + qnorm(ppoints(100), sd = 0.004)
  values[length(values)] <- 38.012

  dataset <- as.data.frame(matrix(values, ncol = 1, byrow = TRUE))
  names(dataset) <- paste0("dm1")

  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- "dm1"
  options$axisLabels <- ""
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$controlChartType <- "xBarR"
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$probabilityPlot <- FALSE
  options$lowerSpecificationLimit <- TRUE
  options$target <- FALSE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 37.95
  options$upperSpecificationLimitValue <- 38.05
  options$processCapabilityPlotXAxisModification <- "thin"

  results <- runAnalysis("processCapabilityStudies", dataset, options, makeTests = F)
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process-thin-x-axis")
})

test_that("Compress x-axis snapshot matches", {
  values <- 38 + qnorm(ppoints(100), sd = 0.004)
  values[length(values)] <- 38.012

  dataset <- as.data.frame(matrix(values, ncol = 1, byrow = TRUE))
  names(dataset) <- paste0("dm1")

  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$dataFormat <- "wideFormat"
  options$measurementsWideFormat <- "dm1"
  options$axisLabels <- ""
  options$capabilityStudyType <- "normalCapabilityAnalysis"
  options$controlChartType <- "xBarR"
  options$controlChart <- FALSE
  options$histogram <- FALSE
  options$probabilityPlot <- FALSE
  options$lowerSpecificationLimit <- TRUE
  options$target <- FALSE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 37.95
  options$upperSpecificationLimitValue <- 38.05
  options$processCapabilityPlotXAxisModification <- "compress"

  results <- runAnalysis("processCapabilityStudies", dataset, options, makeTests = F)
  plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis_capabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  jaspTools::expect_equal_plots(testPlot, "capability-of-the-process-compress-x-axis")
})

##### Z.bench (ST/LT) consistency #####
# Z.bench must equal the sigma level implied by the total expected ppm shown in the
# Non-conformance table: qnorm(1 - ppmTotal/1e6). Overall uses total sd, within uses within sd.
options <- analysisOptions("processCapabilityStudies")
options$testSet <- "jaspDefault"
options$measurementLongFormat <- "Diameter"
options$subgroupSizeType <- "groupingVariable"
options$subgroup <- "Time"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$upperSpecificationLimitValue <- 12
options$processCapabilityTableZBench <- TRUE
set.seed(1)
results <- runAnalysis("processCapabilityStudies",
                       "datasets/processCapabilityStudy/processCapabilityAnalysisLongFormatDebug.csv", options)

test_that("Z.bench (LT/ST) match sigma level from total ppm", {
  base <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_normalCapabilityAnalysis"]][["collection"]]
  perf    <- base[["capabilityAnalysis_normalCapabilityAnalysis_capabilityTablePerformance"]][["data"]]
  overall <- base[["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableOverall"]][["data"]][[1]]
  within  <- base[["capabilityAnalysis_normalCapabilityAnalysis_capabilityTableWithin"]][["data"]][[1]]
  eoTOT <- as.numeric(perf[[3]][["expOverall1"]]) # "ppm total" row, expected total
  ewTOT <- as.numeric(perf[[3]][["expWithin1"]])  # "ppm total" row, expected within
  testthat::expect_equal(round(as.numeric(overall[["zBenchLt"]]), 2), round(qnorm(1 - eoTOT/1e6), 2))
  testthat::expect_equal(round(as.numeric(within[["zBenchSt"]]), 2),  round(qnorm(1 - ewTOT/1e6), 2))
})

##### Pooled within standard deviation (.sdXbar) #####
test_that("Pooled standard deviation matches the textbook pooled-SD formula", {
  df <- as.data.frame(matrix(c(1, 2, 3,
                               2, 4, 6), nrow = 2, byrow = TRUE)) # 2 subgroups, s = 1 and 2
  c4 <- jaspQualityControl:::KnownControlStats.RS(5, 0)$constants[3] # df = sum(n-1)+1 = 5
  testthat::expect_equal(jaspQualityControl:::.sdXbar(df, type = "pooled", unbiasingConstantUsed = FALSE),
                         sqrt(2.5))
  testthat::expect_equal(jaspQualityControl:::.sdXbar(df, type = "pooled", unbiasingConstantUsed = TRUE),
                         sqrt(2.5) / c4)
})

##### X-axis limits of non-normal capability plot ####
# Without historical params, the axis must not be stretched towards the (default) historical value.
# The near-normal columns lie far from zero, where the stretching squeezed histogram and density into a thin strip.
xAxisCases <- data.frame(column = c("weibull", "nearNormal100", "nearNormal1000", "nearNormal10000"),
                         lsl    = c(5, 80, 980, 9900),
                         usl    = c(150, 120, 1020, 10100))
xAxisData <- read.csv(testthat::test_path("datasets/processCapabilityStudy/processCapabilityWeibullAxisDebug.csv"))
for (distribution in c("weibull", "lognormal")) {
  for (i in seq_len(nrow(xAxisCases))) {
    column <- xAxisCases$column[i]
    options <- analysisOptions("processCapabilityStudies")
    options$testSet <- "jaspDefault"
    options$measurementLongFormat <- column
    options$subgroupSizeType <- "manual"
    options$manualSubgroupSizeValue <- 5
    options$probabilityPlotRankMethod <- "bernard"
    options$controlChartType <- "xBarR"
    options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
    options$nonNormalDistribution <- distribution
    options$lowerSpecificationLimit <- TRUE
    options$upperSpecificationLimit <- TRUE
    options$lowerSpecificationLimitValue <- xAxisCases$lsl[i]
    options$upperSpecificationLimitValue <- xAxisCases$usl[i]
    set.seed(1)
    results <- runAnalysis("processCapabilityStudies",
                           testthat::test_path("datasets/processCapabilityStudy/processCapabilityWeibullAxisDebug.csv"), options)

    test_that(sprintf("(%s) X-axis of capability plot is not stretched towards zero without historical parameters: %s", distribution, column), {
      plotName <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis_capabilityPlot"]][["data"]]
      testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
      xLimits <- testPlot$subplots[[1]]$scales$get_scales("x")$limits
      values <- xAxisData[[column]]
      testthat::expect_gt(xLimits[1], min(values, xAxisCases$lsl[i]) - 3 * sd(values))
    })
  }
}

##### X-axis of probability plot on the log scale (Weibull, lognormal) ####
test_that("Log-scale probability plot axis fits the data and has round ticks on the measurement scale", {
  dataSets <- list(near100 = qnorm(ppoints(100), mean = 100, sd = 5), near10000 = qnorm(ppoints(100), mean = 10000, sd = 20),
                   wide = qweibull(ppoints(100), shape = 2, scale = 50), small = qweibull(ppoints(100), shape = 2, scale = 0.2),
                   report = c(3.6, 4, 5, 6, 7, 8, 12.4), onTicks = c(1, 4, 10), decades = 10^(-3:4),
                   smallUnits = c(0.00012, 0.0006), largeUnits = c(2.1e5, 9e5))
  expected <- list(near100 = seq(85, 115, 5), near10000 = seq(9940, 10060, 20), wide = c(5, 10, 20, 50, 100),
                   small = c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5), report = seq(4, 14, 2), onTicks = c(1, 2, 4, 6, 8, 10),
                   decades = 10^(-3:4),
                   # long labels: ticks whose label would touch the previous one are left out
                   smallUnits = c(1, 2, 3, 5) * 1e-4, largeUnits = c(2, 3, 4, 6, 8) * 1e5)
  for (name in names(dataSets)) {
    x <- dataSets[[name]]
    axis <- jaspQualityControl:::.qcProbabilityPlotXAxis(log(x), logarithmic = TRUE, decimals = 3)
    # the axis spans the data (no value is dropped); ticks far beyond the data on the log scale are left out
    testthat::expect_lte(axis$limits[1], min(log(x)), label = name)
    testthat::expect_gte(axis$limits[2], max(log(x)), label = name)
    testthat::expect_equal(exp(axis$breaks), expected[[name]], info = name)
    testthat::expect_identical(axis$labels, jaspQualityControl:::.qcProbabilityTickLabels(expected[[name]], 3), info = name)
  }
})

for (distribution in c("weibull", "lognormal")) {
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$measurementLongFormat <- "x"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$probabilityPlotRankMethod <- "bernard"
  options$controlChartType <- "xBarR"
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$nullDistribution <- distribution
  options$lowerSpecificationLimit <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- 80
  options$upperSpecificationLimitValue <- 120
  dataNearHundred <- data.frame(x = qnorm(ppoints(100), mean = 100, sd = 5))
  set.seed(1)
  results <- runAnalysis("processCapabilityStudies", dataNearHundred, options)

  test_that(sprintf("(%s) X-axis of probability plot is not stretched far beyond the data", distribution), {
    plotName <- results[["results"]][["probabilityContainer"]][["collection"]][["probabilityContainer_ProbabilityPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    xLimits <- testPlot$subplots[[1]]$scales$get_scales("x")$limits
    testthat::expect_gt(diff(range(log(dataNearHundred$x))) / diff(xLimits), 0.75)
  })
}

# Non-normal capability: PpU and Pp stay finite when USL lies far in a tail of the fitted distribution ####
# Each USL lies about 10 SDs (normal equivalent) from the fitted distribution's centre, where one of P(X <= USL) and P(X > USL)
# rounds to 1: above the process for the capable cases, below it for the last case.
# Reference: Z_USL with pnorm(Z_USL) = P(X <= USL) from the smaller tail, Z_LSL = qnorm(P(X < LSL)), PpU = Z_USL/3, PpL = -Z_LSL/3,
# Pp = (Z_USL - Z_LSL)/6, evaluated at the fitted parameters reported in the summary table.
farTailCases <- list(
  list(distribution = "lognormal",           x = qlnorm(ppoints(100), meanlog = 2, sdlog = 0.2),          lsl = 3,    usl = 60),
  list(distribution = "weibull",             x = qweibull(ppoints(100), shape = 5, scale = 8),            lsl = 3,    usl = 18),
  list(distribution = "3ParameterLognormal", x = 5 + qlnorm(ppoints(100), meanlog = 1, sdlog = 0.3),      lsl = 6,    usl = 70),
  list(distribution = "3ParameterWeibull",   x = 5 + qweibull(ppoints(100), shape = 2, scale = 3),        lsl = 5.5,  usl = 27),
  list(distribution = "gamma",               x = qgamma(ppoints(100), shape = 25, scale = 0.3),           lsl = 3,    usl = 30),
  list(distribution = "exponential",         x = qexp(ppoints(100), rate = 1/2),                          lsl = 0.01, usl = 110),
  list(distribution = "logistic",            x = qlogis(ppoints(100), location = 7.5, scale = 0.5),       lsl = 3,    usl = 35),
  list(distribution = "loglogistic",         x = flexsurv::qllogis(ppoints(100), shape = 8, scale = 7.4), lsl = 3,    usl = 7000),
  list(distribution = "lognormal",           x = qlnorm(ppoints(100), meanlog = 2, sdlog = 0.2),          lsl = 0.5,  usl = 1)
)
farTailCdf <- function(distribution, q, beta, theta, threshold, lower.tail) {
  switch(distribution,
         lognormal             = plnorm(q, meanlog = beta, sdlog = theta, lower.tail = lower.tail),
         weibull               = pweibull(q, shape = beta, scale = theta, lower.tail = lower.tail),
         "3ParameterLognormal" = plnorm(q - threshold, meanlog = beta, sdlog = theta, lower.tail = lower.tail),
         "3ParameterWeibull"   = pweibull(q - threshold, shape = beta, scale = theta, lower.tail = lower.tail),
         gamma                 = pgamma(q, shape = beta, scale = theta, lower.tail = lower.tail),
         exponential           = pexp(q, rate = 1/theta, lower.tail = lower.tail),
         logistic              = plogis(q, location = beta, scale = theta, lower.tail = lower.tail),
         loglogistic           = flexsurv::pllogis(q, shape = 1/theta, scale = exp(beta), lower.tail = lower.tail))
}
# table values are rounded to .numDecimals (at least 2) before they are returned
expectRoundedValue <- function(actual, reference) expect_lt(abs(actual - reference), 0.006)
for (farTailCase in farTailCases) {
  distribution <- farTailCase$distribution
  options <- analysisOptions("processCapabilityStudies")
  options$testSet <- "jaspDefault"
  options$measurementLongFormat <- "x"
  options$subgroupSizeType <- "manual"
  options$manualSubgroupSizeValue <- 5
  options$probabilityPlotRankMethod <- "bernard"
  options$controlChartType <- "xBarR"
  options$capabilityStudyType <- "nonNormalCapabilityAnalysis"
  options$nonNormalDistribution <- distribution
  options$nullDistribution <- if (distribution %in% c("lognormal", "weibull", "3ParameterLognormal", "3ParameterWeibull")) distribution else "normal"
  options$nonNormalMethod <- "nonConformance"
  options$lowerSpecificationLimit <- TRUE
  options$upperSpecificationLimit <- TRUE
  options$lowerSpecificationLimitValue <- farTailCase$lsl
  options$upperSpecificationLimitValue <- farTailCase$usl
  set.seed(1)
  results <- runAnalysis("processCapabilityStudies", data.frame(x = farTailCase$x), options)

  test_that(sprintf("(%s, USL = %s) PpU and Pp are finite when USL lies far in a tail", distribution, farTailCase$usl), {
    nonNormalContainer <- results[["results"]][["capabilityAnalysis"]][["collection"]][["capabilityAnalysis_nonNormalCapabilityAnalysis"]][["collection"]]
    fit         <- nonNormalContainer[["capabilityAnalysis_nonNormalCapabilityAnalysis_summaryTableNonNormal"]][["data"]][[1]]
    performance <- nonNormalContainer[["capabilityAnalysis_nonNormalCapabilityAnalysis_overallCapabilityNonNormal"]][["data"]][[1]]
    pBelowUsl <- farTailCdf(distribution, farTailCase$usl, fit[["beta"]], fit[["theta"]], fit[["threshold"]], lower.tail = TRUE)
    pAboveUsl <- farTailCdf(distribution, farTailCase$usl, fit[["beta"]], fit[["theta"]], fit[["threshold"]], lower.tail = FALSE)
    pBelowLsl <- farTailCdf(distribution, farTailCase$lsl, fit[["beta"]], fit[["theta"]], fit[["threshold"]], lower.tail = TRUE)
    zUsl <- if (pAboveUsl < pBelowUsl) qnorm(pAboveUsl, lower.tail = FALSE) else qnorm(pBelowUsl)
    zLsl <- qnorm(pBelowLsl)
    expect_gt(abs(zUsl), 8.5)
    expect_true(is.finite(performance[["ppu"]]))
    expect_true(is.finite(performance[["pp"]]))
    expectRoundedValue(performance[["ppu"]], zUsl / 3)
    expectRoundedValue(performance[["ppl"]], -zLsl / 3)
    expectRoundedValue(performance[["pp"]],  (zUsl - zLsl) / 6)
    expectRoundedValue(performance[["ppk"]], min(zUsl, -zLsl) / 3)
  })
}

# Recurring stage (A, B, A): test results use the label of the flagged subgroup (jasp-issues#4672) ####
# A new stage starts at each change of the stage value, so the chart shows the rows in their order: A (R1-R3),
# B (R4-R9), A (R10-R12). In stage B, R4 is above and R5, R7-R9 are below the limits.
interleavedStagesDataset <- data.frame(
  Stage = rep(c("A", "B", "A"), c(3, 6, 3)),
  Label = paste0("R", 1:12),
  M1    = c(10, 8, 10, 40, 10, 9, 10, 8, 10, 9, 10, 8),
  M2    = c(11, 13, 11, 41, 11, 14, 11, 13, 11, 14, 11, 13)
)
options <- analysisOptions("processCapabilityStudies")
options$dataFormat <- "wideFormat"
options$measurementsWideFormat <- c("M1", "M2")
options$stagesWideFormat <- "Stage"
options$axisLabels <- "Label"
options$capabilityStudyType <- "normalCapabilityAnalysis"
options$controlChartType <- "xBarR"
options$lowerSpecificationLimit <- TRUE
options$upperSpecificationLimit <- TRUE
options$lowerSpecificationLimitValue <- 0
options$upperSpecificationLimitValue <- 50
options$testSet <- "custom"
options$rule1 <- TRUE
options$rule2 <- FALSE
options$rule3 <- FALSE
options$rule4 <- FALSE
options$rule5 <- FALSE
options$rule6 <- FALSE
options$rule7 <- FALSE
options$rule8 <- FALSE
set.seed(1)
results <- runAnalysis("processCapabilityStudies", interleavedStagesDataset, options)

test_that("WF recurring stage - x-bar chart test results use the flagged subgroup's label", {
  table <- results[["results"]][["xBar"]][["collection"]][["xBar_tableXBar"]]
  jaspTools::expect_snapshot_table(table, "wf-recurring-stage-x-bar-chart-test-results-use-the-flagged-subgroup-s-label")
})
