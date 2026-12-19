# doeAnalysis-aliasNoteUnits ----
context("[Quality Control] DoE Analysis - aliased terms note and covariate units")

# jasp-stats/jasp-issues#4692: the partners named in the note on removed aliased terms depended on the units of the
# covariate (stats::alias() drops weights below 1e-6 in absolute terms; covariates are not coded).
aliasNoteData <- data.frame(A = rep(c(-1, 1, -1, 1), 2), B = rep(c(-1, -1, 1, 1), 2), y = c(5, 7, 6, 9, 5.5, 7.4, 6.2, 8.7))

aliasNoteOptions <- function() {
  options <- doeOptions("factorial",
                        response = "y",
                        discrete = character(0),
                        continuous = c("A", "B"),
                        covariates = "X")
  options$codeFactors                <- FALSE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms                 <- lapply(list("A", "B", c("A", "B")), function(x) list(components = x))
  options
}

aliasNoteRemoved <- function(results) {
  table <- results[["results"]][["y"]][["collection"]][["y_tableSummary"]]
  notes <- vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
  grep("aliased terms were removed", notes, value = TRUE)
}

test_that("The note names the covariate an aliased term is aliased with, whatever the covariate units", {
  # X = scale * (5 + A x B), so A x B = X / scale - 5: aliased with X and the intercept
  for (scale in c(1e7, 1, 1e-7)) {
    data <- transform(aliasNoteData, X = scale * (5 + A * B))
    set.seed(1)
    results <- doeRun(data, aliasNoteOptions(), makeTests = FALSE)
    note    <- aliasNoteRemoved(results)
    expect_length(note, 1)
    expect_match(note, "zero: A[^,]+B \\(aliased with X, the intercept\\)[.]$", label = paste("note for X scale", scale))
    expect_identical(jaspQualityControl:::.doeAliasedWith(lm(y ~ A + B + X + A:B, data = data), "A:B"), "X, the intercept",
                     label = paste("partners for X scale", scale))
  }
})

test_that("An alias partner is found when squaring a covariate would overflow or underflow", {
  for (scale in c(1e-170, 1e155)) {
    data <- transform(aliasNoteData, X = scale * (5 + A * B))
    fit <- lm(y ~ A + B + X + A:B, data = data)
    expect_identical(jaspQualityControl:::.doeAliasedWith(fit, "A:B"), "X, the intercept")
  }
})

test_that("A covariate in tiny or large units that is not aliased is not named as a partner", {
  for (scale in c(1e-7, 1e7)) {
    data <- transform(aliasNoteData, C = A * B, X = scale * c(1, 3, 2, 5, 4, 7, 6, 9))
    expect_identical(jaspQualityControl:::.doeAliasedWith(lm(y ~ A + B + C + X + A:B, data = data), "A:B"), "C",
                     label = paste("partners for X scale", scale))
  }
})

# doeAnalysis-discreteLevels ----
context("[Quality Control] DoE Analysis - discrete factor levels")

# JASP Data Library, FactorialDesignAnalysis: three two-level discrete factors, full factorial model.
factorialExample <- data.frame(
  Exposure_time = factor(rep(c("below", "above"), each = 2, times = 4)),
  Develop_time = factor(rep(rep(c("30", "45"), each = 4), times = 2)),
  Mask_dimension = factor(rep(c("small", "large"), each = 8)),
  Yield = c(8, 9, 34, 52, 16, 22, 45, 60, 6, 10, 30, 50, 15, 21, 44, 63)
)

test_that("Factor term lookup handles single-level factors and spaces in names", {
  data <- data.frame(single = factor(c("a", "a")), check.names = FALSE)
  data[["factor with spaces"]] <- factor(c("low", "high"), levels = c("low", "high"))
  map <- jaspQualityControl:::.doeFactorTermMap(c("single", "factor with spaces"), data)
  expect_identical(map, c("factor with spaces1" = "factor with spaces"))
  expect_identical(jaspQualityControl:::.doeCoefficientLevels(names(map), unname(map), data), "low")
  expect_length(jaspQualityControl:::.doeFactorTermMap("single", data), 0)
})

test_that("Uncoded discrete effects identify their contrast levels", {
  options <- doeOptions("factorial",
                        response = "Yield",
                        discrete = c("Exposure_time", "Develop_time", "Mask_dimension"))
  options$contourSurfacePlotResponseDivision <- 5
  options$highestOrder <- FALSE
  options$modelTerms <- lapply(list("Exposure_time", "Develop_time", "Mask_dimension",
                                    c("Exposure_time", "Develop_time"), c("Exposure_time", "Mask_dimension"),
                                    c("Develop_time", "Mask_dimension"),
                                    c("Exposure_time", "Develop_time", "Mask_dimension")),
                               function(term) list(components = term))
  options$codeFactors <- FALSE
  options$tableAlias <- FALSE
  results <- doeRun(factorialExample, options, view = FALSE)
  collection <- results[["results"]][["Yield"]][["collection"]]
  levels <- collection[["Yield_tableCoefficientsLegend"]][["data"]]
  expect_equal(vapply(levels, `[[`, character(1), "factorLevel"), c("above", "30", "large"))
  coefficients <- collection[["Yield_tableCoefficients"]]
  exposure <- Filter(function(row) row[["terms"]] == "Exposure_time1", coefficients[["data"]])[[1]]
  expect_equal(exposure[["coef"]], 16.9375, tolerance = 1e-8)
  expect_equal(exposure[["effects"]], 33.875, tolerance = 1e-8)
  expect_match(paste(vapply(coefficients[["footnotes"]], `[[`, character(1), "text"), collapse = " "),
               "contrast +1", fixed = TRUE)

  options$codeFactors <- TRUE
  coded <- doeRun(factorialExample, options, view = FALSE)[["results"]][["Yield"]][["collection"]]
  exposureCoded <- Filter(function(row) row[["terms"]] == "Exposure_time", coded[["Yield_tableCoefficients"]][["data"]])[[1]]
  expect_equal(exposureCoded[["coef"]], -16.9375, tolerance = 1e-8)
  expect_equal(exposureCoded[["effects"]], -33.875, tolerance = 1e-8)
  expect_equal(coded[["Yield_tableSummary"]][["data"]][[1]][["rsq"]],
               collection[["Yield_tableSummary"]][["data"]][[1]][["rsq"]])
})

# doeAnalysis-inputChecks ----
context("[Quality Control] DoE Analysis - input checks")

# What the analysis shows before it has enough input, and the errors for manual factor coding and for custom settings of
# the optimization plot that do not fit the data.

test_that("Without a response or factors, both designs show only the empty default plot", {
  for (options in list(doeOptions("factorial"), doeOptions("responseSurface", response = "Result"))) {
    set.seed(123)
    results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options, view = FALSE)
    expect_identical(setdiff(names(results[["results"]]), c(".meta", "name")), "defaultPlot")
    expect_identical(results[["results"]][["defaultPlot"]][["title"]], "Design of Experiments - Analysis")
  }
})

#### An injection moulding experiment with Material (Formula1, Formula2), injection pressure and temperature ####
mouldingData <- "datasets/doeAnalysis/doe_realDataExample1.csv"

mouldingOptions <- function() {
  options <- doeOptions("factorial", response = "Strength", discrete = "Material", continuous = c("InjPress", "InjTemp"))
  options$highestOrder <- FALSE
  options$modelTerms   <- list(list(components = "Material"), list(components = "InjTemp"), list(components = "InjPress"))
  options
}

manualCodingError <- function(materialLow, materialHigh) {
  options <- mouldingOptions()
  options$codeFactors            <- TRUE
  options$codeFactorsMethod      <- "manual"
  options$codeFactorsManualTable <- list(list(predictors = "Material", lowValue = materialLow, highValue = materialHigh),
                                         list(predictors = "InjPress", lowValue = "75", highValue = "150"),
                                         list(predictors = "InjTemp", lowValue = "85", highValue = "100"))
  set.seed(123)
  results <- doeRun(mouldingData, options, view = FALSE)
  results[["results"]][["errorPlot"]][["error"]][["errorMessage"]]
}

test_that("Manual coding accepts the levels of the data", {
  expect_null(manualCodingError("Formula1", "Formula2"))
})

# Exact matches, because errors of the model fit used to start with a space when no stepwise method was selected.
test_that("Manual coding with the same low and high level gives an error", {
  expect_identical(manualCodingError("Formula1", "Formula1"), "The specified low/high levels for Material are not distinct.")
})

test_that("Manual coding with a level that is not in the data gives an error", {
  expect_identical(manualCodingError("Formula9", "Formula2"),
                   "The specified low/high level(s) Formula9 for Material do not match the levels in the dataset.")
})

customOptimizationPlot <- function(injectionPressure, injectionTemperature, material) {
  options <- mouldingOptions()
  options$responsesResponseOptimizer <- list(list(variable = "Strength", responseOptimizerGoal = "maximize",
                                                  responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1,
                                                  responseOptimizerWeight = 1))
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(list(variable = "InjPress", value = injectionPressure),
                                                        list(variable = "InjTemp",  value = injectionTemperature),
                                                        list(variable = "Material", value = material))
  set.seed(123)
  results <- doeRun(mouldingData, options, view = FALSE)
  results[["results"]][["plotRo"]][["collection"]]
}

test_that("Custom settings of the optimization plot that are left empty ask for values", {
  output <- customOptimizationPlot("", "", "")
  expect_named(output, "plotRo_table")
  expect_identical(output[["plotRo_table"]][["title"]], "Response Optimizer Settings")
  expect_contains(vapply(output[["plotRo_table"]][["footnotes"]], function(footnote) footnote[["text"]], character(1)),
                  "Enter values for all predictors to create an optimization Plot with manual input parameters.")
})

test_that("A custom setting of a discrete factor that is not one of its levels gives an error", {
  plot <- customOptimizationPlot("100", "90", "Formula9")[["plotRo_plot"]]
  expect_identical(plot[["status"]], "error")
  expect_identical(plot[["error"]][["errorMessage"]],
                   paste("Enter plausible values for all discrete predictors.",
                         "Value Formula9 is not a level of the discrete predictor Material.",
                         "Allowed values: Formula1, Formula2."))
})

test_that("A custom setting of a continuous factor that is not a number gives an error", {
  plot <- customOptimizationPlot("abc", "90", "Formula1")[["plotRo_plot"]]
  expect_identical(plot[["status"]], "error")
  expect_identical(plot[["error"]][["errorMessage"]],
                   "Enter plausible values for all continuous predictors. Only numeric values are allowed.")
})

# doeAnalysis-plotOptions ----
context("[Quality Control] DoE Analysis - plot options")

# Plot options that the other DoE tests leave at their defaults, namely the number of bins of the residual histogram,
# the rotation of the surface plot, individual desirabilities in the optimization plot, and a contour plot with only one
# variable selected.

# Plots with several panels are jaspGraphs matrix plots (R6 objects). Their [[ returns a panel, so the tests use $subplots.
plotObject <- function(results, plot) results[["state"]][["figures"]][[plot[["data"]]]][["obj"]]

#### Residual histogram with a manual number of bins ####
histogramResiduals <- stats::resid(stats::lm(Result ~ A + B + C + D + E,
                                             data = read.csv("datasets/doeAnalysis/2level5facFull.csv", fileEncoding = "UTF-8-BOM")))
histogramBins      <- function(plot) {
  withr::local_options(lifecycle_verbosity = "quiet") # jaspGraphs still uses the ..count.. notation that ggplot2 deprecated
  ggplot2::layer_data(plot, 1)[c("xmin", "xmax", "count")]
}
manualBins        <- histogramBins(jaspGraphs::jaspHistogram(histogramResiduals, "Residuals", binWidthType = "manual", numberOfBins = 5))

histogramOptions <- function() {
  options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C", "D", "E"))
  options$highestOrder                <- FALSE
  options$modelTerms                  <- lapply(c("A", "B", "C", "D", "E"), function(factor) list(components = factor))
  options$histogramBinWidthType       <- "manual"
  options$histogramManualNumberOfBins <- 5
  options
}

test_that("The residual histogram uses the manual number of bins", {
  # the default bins differ, so this test notices when the option is ignored
  expect_false(isTRUE(all.equal(manualBins, histogramBins(jaspGraphs::jaspHistogram(histogramResiduals, "Residuals")))))
  options <- histogramOptions()
  options$plotHist <- TRUE
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/2level5facFull.csv", options, view = FALSE)
  plot    <- plotObject(results, results[["results"]][["Result"]][["collection"]][["Result_plotHist"]])
  expect_equal(histogramBins(plot), manualBins)
})

test_that("The histogram in the four-in-one residual plot uses the manual number of bins", {
  options <- histogramOptions()
  options$fourInOneResidualPlot <- TRUE
  set.seed(123)
  results    <- doeRun("datasets/doeAnalysis/2level5facFull.csv", options, view = FALSE)
  plot       <- plotObject(results, results[["results"]][["Result"]][["collection"]][["Result_fourInOneResidualPlot"]])
  histograms <- Filter(function(subplot) inherits(subplot[["layers"]][[1]][["geom"]], "GeomBar"), plot$subplots)
  expect_length(histograms, 1)
  expect_equal(histogramBins(histograms[[1]]), manualBins)
})

#### Surface plot rotation ####
surfaceOptions <- function() {
  options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"))
  options$rsmPredefinedModel            <- TRUE
  options$rsmPredefinedTerms            <- "fullQuadratic"
  options$contourSurfacePlot            <- TRUE
  options$contourSurfacePlotType        <- "surfacePlot"
  options$contourSurfacePlotVariables   <- c("A", "B")
  options$surfacePlotVerticalRotation   <- 45
  options$surfacePlotHorizontalRotation <- 120
  options
}
surfacePlot <- function(results) {
  plots <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]]
  plots[["Result_contourSurfacePlot_Surface plot of Result vs A and B"]]
}

test_that("A rotated surface plot is drawn", {
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", surfaceOptions(), view = FALSE)
  expect_identical(surfacePlot(results)[["status"]], "complete")
})

test_that("The surface plot is drawn with the horizontal rotation as theta and the vertical rotation as phi", {
  angles <- list()
  testthat::local_mocked_bindings(persp.lm = function(x, form, ..., theta, phi) {
    angles[[length(angles) + 1]] <<- c(theta = theta, phi = phi)
    graphics::plot.new() # a plot that draws nothing cannot be stored
    invisible(NULL)
  }, .package = "rsm")
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", surfaceOptions(), view = FALSE)
  expect_identical(surfacePlot(results)[["status"]], "complete")
  expect_gt(length(angles), 0)
  for (drawn in angles)
    expect_equal(drawn, c(theta = 120, phi = 45))
})

#### Optimization plot with individual desirabilities ####
optimizerStrength <- read.csv("datasets/doeAnalysis/doe_realDataExample1.csv", fileEncoding = "UTF-8-BOM")[["Strength"]]

optimizerOptions <- function(predictionType) {
  options <- doeOptions("factorial", response = "Strength", discrete = "Material", continuous = c("InjPress", "InjTemp"))
  options$highestOrder <- FALSE
  options$modelTerms   <- list(list(components = "Material"), list(components = "InjTemp"), list(components = "InjPress"))
  options$responsesResponseOptimizer <- list(list(variable = "Strength", responseOptimizerGoal = "maximize",
                                                  responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1,
                                                  responseOptimizerWeight = 1))
  options$optimizationPlotPredictionType <- predictionType
  options
}
optimizationPlot <- function(predictionType) {
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", optimizerOptions(predictionType), view = FALSE)
  plotObject(results, results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]])
}
panelY <- function(plot, panel) ggplot2::layer_data(plot$subplots[[panel]], 1)[["y"]]

test_that("The optimization plot can show the individual desirability of each response", {
  responsePlot     <- optimizationPlot("response")
  desirabilityPlot <- optimizationPlot("individualDesirability")
  # The panels run down the columns, one column per factor: the composite desirability on top, Strength below it. To
  # maximize Strength with weight 1, its desirability rises linearly from 0 at the lowest observed Strength to 1 at the
  # highest.
  lowest  <- min(optimizerStrength)
  highest <- max(optimizerStrength)
  for (panel in c(2, 4, 6)) {
    expect_equal(panelY(desirabilityPlot, panel), pmax(0, pmin(1, (panelY(responsePlot, panel) - lowest) / (highest - lowest))),
                 label = paste("panel", panel))
    # with one response, its individual desirability is the composite desirability
    expect_equal(panelY(desirabilityPlot, panel), panelY(desirabilityPlot, panel - 1), label = paste("panel", panel))
    expect_match(ggplot2::get_labs(desirabilityPlot$subplots[[panel]])[["y"]], "^Ind\\. desirability \\(")
  }
})

#### Contour plot with one variable ####
test_that("A contour plot with only one variable selected shows an empty plot without an error", {
  options <- surfaceOptions()
  options$contourSurfacePlotType      <- "contourPlot"
  options$contourSurfacePlotVariables <- "A"
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options, view = FALSE)
  plots   <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]]
  expect_named(plots, "Result_contourSurfacePlot_plot")
  expect_identical(plots[[1]][["title"]], "Contour plot")
  expect_identical(plots[[1]][["status"]], "complete")
})
