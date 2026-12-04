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
