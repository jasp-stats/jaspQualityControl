context("Example: AttributesAgreementAnalysisWideFormat")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("msaAttribute results match", {

  # Load from JASP example file
  jaspFile <- jaspTools::examplePath("AttributesAgreementAnalysisWideFormat.jasp", source = "library")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("msaAttribute", dataset, opts)

  snapshotTableNode <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "aa-atable-graphs-all-vs-standard")

  snapshotTableNode <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "aa-atable-graphs-between")

  snapshotTableNode <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_EachVsStandard"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "aa-atable-graphs-each-vs-standard")

  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotVs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_each-appraiser-vs-standard")

  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotWithin"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_within-appraisers")

  snapshotTableNode <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_StudyEffectiveness"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "aa-atable-graphs-study-effectiveness")

  snapshotTableNode <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Within"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "aa-atable-graphs-within")

  snapshotTableNode <- results[["results"]][["cohensKappa"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "cohens-kappa")

  snapshotTableNode <- results[["results"]][["cohensKappaCor"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "cohens-kappa-cor")

  snapshotTableNode <- results[["results"]][["fleissKappa"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fleiss-kappa")

})

