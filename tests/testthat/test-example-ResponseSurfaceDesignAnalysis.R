context("Example: ResponseSurfaceDesignAnalysis")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("doeAnalysis results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "ResponseSurfaceDesignAnalysis.jasp")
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

  table <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(32.0705532324527, 288.634979092074, 9, 63.7424051345315, 3.31223932582688e-08,
     "Model", 19.7150617371148, 59.1451852113443, 3, 39.1850256960273,
     3.64677477212112e-06, "<unicode> Linear terms", 24.6772610714286,
     24.6772610714286, 1, 49.0477342696375, 2.25952596434629e-05,
     "<unicode> <unicode> Inlet_feeding", 26.4544233065824, 26.4544233065824,
     1, 52.5799650472574, 1.64160761307206e-05, "<unicode> <unicode> Time",
     6.65067857142857, 6.65067857142857, 1, 13.2186758627714, 0.00391707189094086,
     "<unicode> <unicode> Oil_temperature", 4.95080279038475, 14.8524083711542,
     3, 9.84005716766175, 0.00190217445835827, "<unicode> Squared terms",
     0.971816680445323, 0.971816680445323, 1, 1.93155172947741, 0.192073904681291,
     "<unicode> <unicode> Inlet_feeding^2", 5.07806473672078, 5.07806473672078,
     1, 10.0929989389734, 0.00880891663240329, "<unicode> <unicode> Time^2",
     0.364680564192082, 0.364680564192082, 1, 0.724827417192749,
     0.412715467088764, "<unicode> <unicode> Oil_temperature^2",
     38.9541112730073, 116.862333819022, 3, 77.4239447764512, 1.11237050482936e-07,
     "<unicode> Interaction terms", 101.961745328922, 101.961745328922,
     1, 202.655901564034, 1.97376239173674e-08, "<unicode> <unicode> Inlet_feeding<unicode><unicode><unicode>Time",
     0.0982123904506178, 0.0982123904506178, 1, 0.195203803812127,
     0.667180323291372, "<unicode> <unicode> Inlet_feeding<unicode><unicode><unicode>Oil_temperature",
     9.92628374854029, 9.92628374854029, 1, 19.7291638717198, 0.00099213450887104,
     "<unicode> <unicode> Time<unicode><unicode><unicode>Oil_temperature",
     0.503127441846071, 5.53440186030678, 11, "", "", "Error", 0.382337038728022,
     1.91168519364011, 5, 0.633232583015913, 0.683669644320268, "<unicode> Lack of fit",
     0.603786111111111, 3.62271666666667, 6, "", "", "<unicode> Pure error",
     "", 294.169380952381, 20, "", "", "Total"))

  table <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableCoding"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Inlet_feeding", 1500, 900, "Time", 35, 23, "Oil_temperature",
     115, 75))

  table <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-117.456881458704, "", 1.11612166682957e-06, 12.2419292742576,
     "(Intercept)", -9.59463813483165, "", 0.0608618237447772, -2.72428571428572,
     0.000501646267633427, 0.0125197271100799, "Inlet_feeding", 4.86127398861401,
     448.615435332848, 5.17790423110769, 2.8170171012055, 2.12989264950615e-05,
     0.734579666139682, "Time", 7.04879874815797, 610.409226156881,
     0.383100926398737, -1.41428571428571, 0.105096442839072, 0.216930532872266,
     "Oil_temperature", 1.7660074002783, 598.609127511193, -6.73977509890047e-06,
     "", 0.19207390468129, 4.84944717471373e-06, "Inlet_feeding^2",
     -1.38980276639436, 389.13842498036, -0.0385161044139176, "",
     0.00880891663240361, 0.0121236179367843, "Time^2", -3.17694805418239,
     564.252318801174, -0.000928949397252591, "", 0.412715467088767,
     0.00109112561431059, "Oil_temperature^2", -0.851367968150516,
     548.154404795387, -0.00164732142857143, -5.93035714285714, 1.97376239173683e-08,
     0.000115717414121701, "Inlet_feeding<unicode>Time", -14.2357262394313,
     56.9180689819804, -1.53107186244289e-05, -0.183728623493131,
     0.667180323291346, 3.4653845684103e-05, "Inlet_feeding<unicode>Oil_temperature",
     -0.441818745428665, 60.7337031252085, -0.00770982142857148,
     -1.85035714285714, 0.000992134508871042, 0.00173576121182551,
     "Time<unicode>Oil_temperature", -4.44175234245672, 65.8645562940071
    ))

  table <- results[["results"]][["Vdk"]][["collection"]][["Vdk_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(0.965793350741183, 0.937924676228648, 0.98118634290765, 0.709314769228779
    ))

})

