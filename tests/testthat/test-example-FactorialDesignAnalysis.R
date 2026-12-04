context("Example: FactorialDesignAnalysis")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("doeAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "FactorialDesignAnalysis.jasp")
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

  table <- results[["results"]][["Yield"]][["collection"]][["Yield_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(725.133928571429, 5075.9375, 7, 8.29316858980904, 0.00391648487987165,
     "Model", 1688.72916666667, 5066.1875, 3, 19.3135573028353, 0.000506583911331782,
     "<unicode> Linear terms", 4590.0625, 4590.0625, 1, 52.4953538241601,
     8.84512701642713e-05, "<unicode> <unicode> Exposure_time", 473.0625,
     473.0625, 1, 5.41029306647605, 0.0484630885931658, "<unicode> <unicode> Develop_time",
     3.0625, 3.0625, 1, 0.0350250178699071, 0.856202495502322, "<unicode> <unicode> Mask_dimension",
     2.43749999999991, 9.74999999999966, 4, 0.0278770550393128, 0.998161646555633,
     "<unicode> Interaction terms", 1.5625, 1.5625, 1, 0.0178699070764832,
     0.896958544582933, "<unicode> <unicode> Exposure_time<unicode><unicode><unicode>Develop_time",
     0.0625, 0.0625, 1, 0.000714796283059328, 0.979325452661291,
     "<unicode> <unicode> Exposure_time<unicode><unicode><unicode>Mask_dimension",
     3.0625, 3.0625, 1, 0.0350250178699071, 0.856202495502322, "<unicode> <unicode> Develop_time<unicode><unicode><unicode>Mask_dimension",
     5.0625, 5.0625, 1, 0.0578984989278055, 0.815900529536508, "<unicode> <unicode> Exposure_time<unicode><unicode><unicode>Develop_time<unicode><unicode><unicode>Mask_dimension",
     87.4375, 699.5, 8, "", "", "Error", "", 5775.4375, 15, "", "",
     "Total"))

  table <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoding"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Exposure_time", "below", "above", "Develop_time", 45, 30, "Mask_dimension",
     "small", "large"))

  table <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(30.3125, "", 1.18536689121333e-06, 2.33770052615813, "(Intercept)",
     12.9668020607485, "", 16.9375, 33.875, 8.84512701642713e-05,
     2.33770052615813, "Exposure_time1", 7.2453677494079, 1, -5.4375,
     -10.875, 0.0484630885931658, 2.33770052615813, "Develop_time1",
     -2.3260036686291, 1, -0.4375, -0.875, 0.856202495502322, 2.33770052615813,
     "Mask_dimension1", -0.187149720464411, 1, -0.3125, -0.625, 0.896958544582933,
     2.33770052615813, "Exposure_time1<unicode>Develop_time1", -0.133678371760293,
     1, -0.0625000000000001, -0.125, 0.979325452661291, 2.33770052615813,
     "Exposure_time1<unicode>Mask_dimension1", -0.0267356743520587,
     1, -0.4375, -0.875, 0.856202495502322, 2.33770052615813, "Develop_time1<unicode>Mask_dimension1",
     -0.187149720464411, 1, -0.5625, -1.125, 0.815900529536508, 2.33770052615813,
     "Exposure_time1<unicode>Develop_time1<unicode>Mask_dimension1",
     -0.240621069168528, 1))

  table <- results[["results"]][["Yield"]][["collection"]][["Yield_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("above", "Exposure_time1", 30, "Develop_time1", "large", "Mask_dimension1"
    ))

  table <- results[["results"]][["Yield"]][["collection"]][["Yield_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.772906814418821, 0.515534537426818, 0.878883634356705, 9.35080210463252
    ))

})

