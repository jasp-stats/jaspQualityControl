context("Example: FactorialDesignAnalysis")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("doeAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("FactorialDesignAnalysis.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspQualityControl::doeAnalysis(
          data = NULL,
          version = "0.98.6",
          codeFactors = FALSE,
          dependentFactorial = ~ Yield,
          fixedFactorsFactorial = ~ Exposure_time + Develop_time + Mask_dimension,
          highestOrder = FALSE,
          modelTerms = ~ Exposure_time * Develop_time * Mask_dimension,
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("nominal", "nominal", "nominal"), value = list(list(variable = "Exposure_time"), list(variable = "Develop_time"), list(variable = "Mask_dimension"))),
          order = 1,
          tableAlias = FALSE,
          tableEquation = FALSE))

  snapshotTableNode <- results[["results"]][["Yield"]][["collection"]][["Yield_tableAnova"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "yield-table-anova")

  snapshotTableNode <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoding"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "yield-table-coding")

  snapshotTableNode <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoefficients"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "yield-table-coefficients")

  snapshotTableNode <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoefficientsLegend"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "yield-table-coefficients-legend")

  snapshotTableNode <- results[["results"]][["Yield"]][["collection"]][["Yield_tableSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "yield-table-summary")

})

