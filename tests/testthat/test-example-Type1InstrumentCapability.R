context("Example: Type1InstrumentCapability")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("msaType1Gauge results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("Type1InstrumentCapability.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("msaType1Gauge", dataset, opts)

  plotName <- results[["results"]][["biasHistogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_bias-histogram")

  plotName <- results[["results"]][["biasRun"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_run-chart-of-jaspcolumn1")

  snapshotTableNode <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Basic"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bias-table-basic")

  snapshotTableNode <- results[["results"]][["biasTable"]][["collection"]][["biasTable_Capability"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bias-table-capability")

  snapshotTableNode <- results[["results"]][["biasTtest"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bias-t-test")

})

