context("Example: ResponseSurfaceDesignAnalysis")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("doeAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- jaspTools::examplePath("ResponseSurfaceDesignAnalysis.jasp", source = "library")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspQualityControl::doeAnalysis(
          data = NULL,
          version = "0.98.6",
          codeFactors = FALSE,
          continuousFactorsResponseSurface = ~ Inlet_feeding + Time + Oil_temperature,
          dependentResponseSurface = ~ Vdk,
          designType = "responseSurfaceDesign",
          highestOrder = FALSE,
          modelTerms = ~ Inlet_feeding + Time + Oil_temperature,
          optimizationPlotCustomParameterValues = list(optionKey = "variable", types = list("scale", "scale", "scale"), value = list(list(variable = "Inlet_feeding"), list(variable = "Time"), list(variable = "Oil_temperature"))),
          order = 1,
          rsmPredefinedModel = TRUE,
          tableAlias = FALSE,
          tableEquation = FALSE))

  snapshotTableNode <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableAnova"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vdk-table-anova")

  snapshotTableNode <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableCoding"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vdk-table-coding")

  snapshotTableNode <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableCoefficients"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vdk-table-coefficients")

  snapshotTableNode <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableSummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "vdk-table-summary")

})

