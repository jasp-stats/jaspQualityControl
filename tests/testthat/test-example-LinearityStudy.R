context("Example: LinearityStudy")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("msaGaugeLinearity results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("LinearityStudy.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("msaGaugeLinearity", dataset, opts)

  plotName <- results[["results"]][["LB"]][["collection"]][["LB_plotBias"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_bias-and-linearity")

  plotName <- results[["results"]][["LB"]][["collection"]][["LB_plotProcessVar"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_percentage-process-variation-graph")

  snapshotTableNode <- results[["results"]][["LB"]][["collection"]][["LB_tableEquation"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "lb-table-equation")

  snapshotTableNode <- results[["results"]][["LB"]][["collection"]][["LB_tableGaugeBias"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "lb-table-gauge-bias")

  snapshotTableNode <- results[["results"]][["LB"]][["collection"]][["LB_tableGaugeLinearity"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "lb-table-gauge-linearity")

  snapshotTableNode <- results[["results"]][["LB"]][["collection"]][["LB_tableRegression"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "lb-table-regression")

})

