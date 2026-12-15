context("[Quality Control] Gauge r&R")

# Long format ####

## Default settings ####
options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorLongFormat <- "Operators"
options$partLongFormat <- "Parts"
options$measurementLongFormat <- "Dm"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", options)

test_that("LF1.1 Default settings - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "lf1-1-default-settings-variance-components")
})

test_that("LF1.2 Default settings - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "lf1-2-default-settings-gauge-evaluation")
})

test_that("LF1.3 Default settings - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_components-of-variation")
})

test_that("LF1.4 Default settings - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "lf1-4-default-settings-two-way-anova-table-with-interaction")
})

test_that("LF1.4b Random effect ANOVA - Part and Operator are tested against the interaction mean square", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]][["data"]]
  dataset <- read.csv(testthat::test_path("datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv"))
  dataset$Parts <- factor(dataset$Parts)
  dataset$Operators <- factor(dataset$Operators)
  reference <- anova(lm(Dm ~ Parts * Operators, data = dataset))
  for (i in 1:2) {
    fRandom <- reference[["Mean Sq"]][i] / reference[["Mean Sq"]][3]
    pRandom <- pf(fRandom, reference[["Df"]][i], reference[["Df"]][3], lower.tail = FALSE)
    expect_equal(table[[i]][["F value"]], fRandom, tolerance = 1e-8)
    expect_equal(log(table[[i]][["Pr(>F)"]]), log(pRandom), tolerance = 1e-8)
  }
  # the interaction is tested against repeatability, as in the fixed-effects model
  expect_equal(table[[3]][["F value"]], reference[["F value"]][3], tolerance = 1e-8)
  expect_equal(table[[3]][["Pr(>F)"]], reference[["Pr(>F)"]][3], tolerance = 1e-8)
})

test_that("LF1.5 Default settings - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "lf1-5-default-settings-two-way-anova-table-without-interaction")
})

test_that("LF1.6 Default settings - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_part-by-operator-interaction")
})

test_that("LF1.7 Default settings - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_measurements-by-operator")
})

test_that("LF1.8 Default settings - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_measurements-by-part")
})

test_that("LF1.9 Default settings - Matrix plot for operators matches", {
  plotName <- results[["results"]][["gaugeScatterOperators"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_matrix-plot-for-operators")
})

test_that("LF1.10 Default settings - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_range-chart-by-operator")
})

test_that("LF1.11 Default settings - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf1-11-default-settings-test-results-for-range-chart")
})

test_that("LF1.12 Default settings - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_traffic-plot")
})

test_that("LF1.13 Default settings - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "1_average-chart-by-operator")
})

test_that("LF1.14 Default settings - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf1-14-default-settings-test-results-for-x-bar-chart")
})

## Historical std. dev ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorLongFormat <- "Operators"
options$partLongFormat <- "Parts"
options$measurementLongFormat <- "Dm"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$processVariationReference <- "historicalSd"
options$historicalSdValue <- 3
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", options)

test_that("LF2.1 Historical std. dev. - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "lf2-1-historical-std-dev-variance-components")
})

test_that("LF2.2 Historical std. dev. - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "lf2-2-historical-std-dev-gauge-evaluation")
})

test_that("LF2.3 Historical std. dev. - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_components-of-variation")
})

test_that("LF2.4 Historical std. dev. - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "lf2-4-historical-std-dev-two-way-anova-table-with-interaction")
})

test_that("LF2.5 Historical std. dev. - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "lf2-5-historical-std-dev-two-way-anova-table-without-interaction")
})

test_that("LF2.6 Historical std. dev. - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_part-by-operator-interaction")
})

test_that("LF2.7 Historical std. dev. - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_measurements-by-operator")
})

test_that("LF2.8 Historical std. dev. - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_measurements-by-part")
})

test_that("LF2.9 Historical std. dev. - Matrix plot for operators matches", {
  plotName <- results[["results"]][["gaugeScatterOperators"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_matrix-plot-for-operators")
})

test_that("LF2.10 Historical std. dev. - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_range-chart-by-operator")
})

test_that("LF2.11 Historical std. dev. - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf2-11-historical-std-dev-test-results-for-range-chart")
})

test_that("LF2.12 Historical std. dev. - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_traffic-plot")
})

test_that("LF2.13 Historical std. dev. - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "2_average-chart-by-operator")
})

test_that("LF2.14 Historical std. dev. - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf2-14-historical-std-dev-test-results-for-x-bar-chart")
})

## Fixed effects model ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorLongFormat <- "Operators"
options$partLongFormat <- "Parts"
options$measurementLongFormat <- "Dm"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "fixedEffect"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", options)

test_that("LF3.1 Fixed effect ANOVA - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "lf3-1-fixed-effect-anova-two-way-anova-table-with-interaction")
})

test_that("LF3.1b Fixed effect ANOVA - F and p-values match two-way fixed-effects ANOVA (error term = repeatability)", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]][["data"]]
  dataset <- read.csv(testthat::test_path("datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv"))
  dataset$Parts <- factor(dataset$Parts)
  dataset$Operators <- factor(dataset$Operators)
  reference <- anova(lm(Dm ~ Parts * Operators, data = dataset))
  for (i in 1:3) {
    expect_equal(table[[i]][["F value"]], reference[["F value"]][i], tolerance = 1e-8)
    # compare on log scale so that tiny p-values (e.g., Parts) are checked with relative precision
    expect_equal(log(table[[i]][["Pr(>F)"]]), log(reference[["Pr(>F)"]][i]), tolerance = 1e-8)
  }
})

test_that("LF3.2 Fixed effect ANOVA - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "lf3-2-fixed-effect-anova-two-way-anova-table-without-interaction")
})

test_that("LF3.3 Fixed vs random effects - model type changes only the Part and Operator F and p-values", {
  # alpha 0.05 removes the interaction (p = 0.268), alpha 0.5 keeps it
  for (alpha in c(0.05, 0.5)) {
    optionsFixed <- options
    optionsFixed$anovaAlphaForInteractionRemoval <- alpha
    optionsRandom <- optionsFixed
    optionsRandom$anovaModelType <- "randomEffect"
    set.seed(1)
    fixed  <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", optionsFixed, view = FALSE)
    set.seed(1)
    random <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", optionsRandom, view = FALSE)
    fixed  <- fixed[["results"]][["gaugeANOVA"]][["collection"]]
    random <- random[["results"]][["gaugeANOVA"]][["collection"]]

    # same tables, so the same interaction removal decision; check that both paths are covered
    expect_identical(names(fixed), names(random))
    expect_identical("gaugeANOVA_anovaTable2" %in% names(fixed), alpha == 0.05)

    tableNames <- names(fixed)[vapply(fixed, function(x) !is.null(x[["schema"]]), logical(1))]
    for (name in tableNames) {
      fixedData  <- fixed[[name]][["data"]]
      randomData <- random[[name]][["data"]]
      if (name == "gaugeANOVA_anovaTable1") {
        for (i in 1:2) { # Part and Operator rows
          fixedData[[i]][c("F value", "Pr(>F)")]  <- NULL
          randomData[[i]][c("F value", "Pr(>F)")] <- NULL
        }
      }
      expect_equal(fixedData, randomData, label = name)
      expect_equal(fixed[[name]][["footnotes"]], random[[name]][["footnotes"]], label = name)
    }
  }
})

## Type 3 study ####
options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$partLongFormat <- "Parts"
options$measurementLongFormat <- "Dm"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$type3 <- TRUE
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", options)


test_that("LF4.1 Type 3 study - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "lf4-1-type-3-study-variance-components")
})

test_that("LF4.2 Type 3 study - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "lf4-2-type-3-study-gauge-evaluation")
})

test_that("LF4.3 Type 3 study - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_components-of-variation")
})

test_that("LF4.4 Type 3 study - One-way ANOVA table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "lf4-4-type-3-study-one-way-anova")
})

test_that("LF4.4b Type 3 study - fixed effects model type gives the same one-way ANOVA and variance components", {
  optionsFixed <- options
  optionsFixed$anovaModelType <- "fixedEffect"
  set.seed(1)
  resultsFixed <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", optionsFixed, view = FALSE)
  expect_equal(resultsFixed[["status"]], results[["status"]])
  for (name in c("gaugeANOVA_anovaTable1", "gaugeANOVA_RRtable1", "gaugeANOVA_RRtable2"))
    expect_equal(resultsFixed[["results"]][["gaugeANOVA"]][["collection"]][[name]][["data"]],
                 results[["results"]][["gaugeANOVA"]][["collection"]][[name]][["data"]])
})

test_that("LF4.5 Type 3 study - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_part-by-operator-interaction")
})

test_that("LF4.6 Type 3 study - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_measurements-by-operator")
})

test_that("LF4.7 Type 3 study - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_measurements-by-part")
})

test_that("LF4.9 Type 3 study - Range chart by operator is not shown", {
  expect_null(results[["results"]][["rChart"]])
})

test_that("LF4.11 Type 3 study - traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "4_traffic-plot")
})

test_that("LF4.12 Type 3 study - Average chart by operator is not shown", {
  expect_null(results[["results"]][["xBarChart"]])
})

## Report ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorLongFormat <- "Operators"
options$partLongFormat <- "Parts"
options$measurementLongFormat <- "Dm"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$report <- TRUE
options$reportRChartByOperator <- TRUE
options$reportMeasurementsByOperatorPlot <- TRUE
options$reportAverageChartByOperator <- TRUE
options$reportPartByOperatorPlot <- TRUE
options$reportGaugeNameText <- "Name of the gauge study"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_long.csv", options)



test_that("LF5. Gauge r&R report plot matches", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "5_gauge-r-r-report")
})

test_that("LF5.1 Components of variation plot: abbreviated source labels for the report only", {
  varCompLabels <- function(...) {
    p <- jaspQualityControl:::.gaugeVarCompGraph(c(1.4, 1.2, 0.2, 98.6), c(12, 11, 4.6, 99.3), c(24, 22, 9, 198), ...)
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()
  }
  expect_equal(varCompLabels(), c("Gauge r&R", "Repeatability", "Reproducibility", "Part-to-part"))
  expect_equal(varCompLabels(abbreviateLabels = TRUE), c("Gauge r&R", "Repeat", "Reprod", "Part-to-part"))
  expect_equal(varCompLabels(Type3 = TRUE, abbreviateLabels = TRUE), c("Gauge r&R", "Repeat", "Part-to-part"))
})

## Real Data Example 1 (Flooring Issue) ####

## Standard output ####
options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$dataFormat <- "longFormat"
options$measurementLongFormat <- "Response"
options$operatorLongFormat <- "Appraiser"
options$partLongFormat <- "Part"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/realDataExample1.csv", options)

test_that("LF6.1 Real data example 1 - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "lf6-1-real-data-example-1-variance-components")
})

test_that("LF6.2 Real data example 1 - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "lf6-2-real-data-example-1-gauge-evaluation")
})

test_that("LF6.3 Real data example 1 - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_components-of-variation")
})

test_that("LF6.4 Real data example 1 - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "lf6-4-real-data-example-1-two-way-anova-table-with-interaction")
})

test_that("LF6.5 Real data example 1 - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_part-by-operator-interaction")
})

test_that("LF6.6 Real data example 1 - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_measurements-by-operator")
})

test_that("LF6.7 Real data example 1 - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_measurements-by-part")
})

test_that("LF6.8 Real data example 1 - Matrix plot for operators matches", {
  plotName <- results[["results"]][["gaugeScatterOperators"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_matrix-plot-for-operators")
})

test_that("LF6.9 Real data example 1 - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_range-chart-by-operator")
})

test_that("LF6.10 Real data example 1 - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf6-10-real-data-example-1-test-results-for-range-chart")
})

test_that("LF6.11 Real data example 1 - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_traffic-plot")
})

test_that("LF6.12 Real data example 1 - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "6_average-chart-by-operator")
})

test_that("LF6.13 Real data example 1 - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "lf6-13-real-data-example-1-test-results-for-x-bar-chart")
})

# Wide format ####

## Default settings ####
options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- list("Measurement1", "Measurement2", "Measurement3")
options$dataFormat <- "wideFormat"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_wide.csv", options)

test_that("WF1.1 Default Settings - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "wf1-1-default-settings-variance-components")
})

test_that("WF1.2 Default Settings - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "wf1-2-default-settings-gauge-evaluation")
})

test_that("WF1.3 Default Settings - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_components-of-variation")
})

test_that("WF1.4 Default Settings - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "wf1-4-default-settings-two-way-anova-table-with-interaction")
})

test_that("WF1.5 Default Settings - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "wf1-5-default-settings-two-way-anova-table-without-interaction")
})

test_that("WF1.6 Default Settings - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_part-by-operator-interaction")
})

test_that("WF1.7 Default Settings - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_measurements-by-operator")
})

test_that("WF1.8 Default Settings - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_measurements-by-part")
})

test_that("WF1.9 Default Settings - Matrix plot for operators matches", {
  plotName <- results[["results"]][["gaugeScatterOperators"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_matrix-plot-for-operators")
})

test_that("WF1.10 Default Settings - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_range-chart-by-operator")
})

test_that("WF1.11 Default Settings - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf1-11-default-settings-test-results-for-range-chart")
})

test_that("WF1.12 Default Settings - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_traffic-plot")
})

test_that("WF1.13 Default Settings - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_average-chart-by-operator")
})

test_that("WF1.14 Default Settings - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf1-14-default-settings-test-results-for-x-bar-chart")
})

## Historical std. dev ####
options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- list("Measurement1", "Measurement2", "Measurement3")
options$dataFormat <- "wideFormat"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$processVariationReference <- "historicalSd"
options$historicalSdValue <- 3
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_wide.csv", options)

test_that("WF2.1 Historical std. dev. - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "wf2-1-historical-std-dev-variance-components")
})

test_that("WF2.2 Historical std. dev. - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "wf2-2-historical-std-dev-gauge-evaluation")
})

test_that("WF2.3 Historical std. dev. - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_components-of-variation")
})

test_that("WF2.4 Historical std. dev. - -way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "wf2-4-historical-std-dev-way-anova-table-with-interaction")
})

test_that("WF2.5 Historical std. dev. - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "wf2-5-historical-std-dev-two-way-anova-table-without-interaction")
})

test_that("WF2.6 Historical std. dev. - Part by operator interaction plot matches", {
  plotName <- results[["results"]][["gaugeByInteraction"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_part-by-operator-interaction")
})

test_that("WF2.7 Historical std. dev. - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_measurements-by-operator")
})

test_that("WF2.8 Historical std. dev. - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_measurements-by-part")
})

test_that("WF2.9 Historical std. dev. - Matrix plot for operators matches", {
  plotName <- results[["results"]][["gaugeScatterOperators"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_matrix-plot-for-operators")
})

test_that("WF2.10 Historical std. dev. - Range chart by operator plot matches", {
  plotName <- results[["results"]][["rChart"]][["collection"]][["rChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_range-chart-by-operator")
})

test_that("WF2.11 Historical std. dev. - Test results for range chart table results match", {
  table <- results[["results"]][["rChart"]][["collection"]][["rChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf2-11-historical-std-dev-test-results-for-range-chart")
})

test_that("WF2.12 Historical std. dev. - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_traffic-plot")
})

test_that("WF2.13 Historical std. dev. - Average chart by operator plot matches", {
  plotName <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF2_average-chart-by-operator")
})

test_that("WF2.14 Historical std. dev. - Test results for x-bar chart table results match", {
  table <- results[["results"]][["xBarChart"]][["collection"]][["xBarChart_table"]]
  jaspTools::expect_snapshot_table(table, "wf2-14-historical-std-dev-test-results-for-x-bar-chart")
})

## Fixed effects model ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- list("Measurement1", "Measurement2", "Measurement3")
options$dataFormat <- "wideFormat"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "fixedEffect"
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_wide.csv", options)

test_that("WF3.1 Fixed effct ANOVA - Two-way ANOVA table with interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "wf3-1-fixed-effct-anova-two-way-anova-table-with-interaction")
})

test_that("WF3.2 Fixed effct ANOVA - Two-way ANOVA table without interaction results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable2"]]
  jaspTools::expect_snapshot_table(table, "wf3-2-fixed-effct-anova-two-way-anova-table-without-interaction")
})

## Type 3 study ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- list("Measurement1", "Measurement2", "Measurement3")
options$dataFormat <- "wideFormat"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$type3 <- TRUE
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_wide.csv", options)


test_that("WF4.1 Type 3 study - Variance components table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable1"]]
  jaspTools::expect_snapshot_table(table, "wf4-1-type-3-study-variance-components")
})

test_that("WF4.2 Type 3 study - Gauge evaluation table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_RRtable2"]]
  jaspTools::expect_snapshot_table(table, "wf4-2-type-3-study-gauge-evaluation")
})

test_that("WF4.3 Type 3 study - Components of variation plot matches", {
  plotName <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_VarCompGraph"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF4_components-of-variation")
})

test_that("WF4.4 Type 3 study - One-way ANOVA table results match", {
  table <- results[["results"]][["gaugeANOVA"]][["collection"]][["gaugeANOVA_anovaTable1"]]
  jaspTools::expect_snapshot_table(table, "wf4-4-type-3-study-one-way-anova")
})

test_that("WF4.6 Type 3 study - Measurements by operator plot matches", {
  plotName <- results[["results"]][["gaugeByOperator"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF4_measurements-by-operator")
})

test_that("WF4.7 Type 3 study - Measurements by part plot matches", {
  plotName <- results[["results"]][["gaugeByPart"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF4_measurements-by-part")
})

test_that("WF4.9 Type 3 study - Range chart by operator is not shown", {
  expect_null(results[["results"]][["rChart"]])
})

test_that("WF4.11 Type 3 study - Traffic plot matches", {
  plotName <- results[["results"]][["trafficPlot"]][["collection"]][["trafficPlot_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF4_traffic-plot")
})

test_that("WF4.12 Type 3 study - Average chart by operator is not shown", {
  expect_null(results[["results"]][["xBarChart"]])
})

## Report ####

options <- analysisOptions("msaGaugeRR")
options$testSet <- "jaspDefault"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- list("Measurement1", "Measurement2", "Measurement3")
options$dataFormat <- "wideFormat"
options$tolerance <- TRUE
options$toleranceValue <- 10
options$rChart <- TRUE
options$xBarChart <- TRUE
options$scatterPlot <- TRUE
options$scatterPlotFitLine <- TRUE
options$scatterPlotOriginLine <- TRUE
options$partMeasurementPlot <- TRUE
options$partMeasurementPlotAllValues <- TRUE
options$operatorMeasurementPlot <- TRUE
options$partByOperatorMeasurementPlot <- TRUE
options$trafficLightChart <- TRUE
options$anovaModelType <- "randomEffect"
options$report <- TRUE
options$reportRChartByOperator <- TRUE
options$reportMeasurementsByOperatorPlot <- TRUE
options$reportAverageChartByOperator <- TRUE
options$reportPartByOperatorPlot <- TRUE
set.seed(1)
results <- runAnalysis("msaGaugeRR", "datasets/msaGaugeRRCrossed/msaGaugeRRCrossed_wide.csv", options)

test_that("WF5 - Gauge r&R report plot matches", {
  plotName <- results[["results"]][["report"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "gauge-r-r-report")
})
