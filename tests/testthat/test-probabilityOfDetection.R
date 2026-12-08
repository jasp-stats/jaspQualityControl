options <- analysisOptions("probabilityOfDetection")
options$covariate <- "target.size"
options$horizontalAsymptotes <- list(
  list(horizontalAsymptoteName = "Asymptote 1", horizontalAsymptoteValue = 0.5, value = "#"),
  list(horizontalAsymptoteName = "Asymptote 2", horizontalAsymptoteValue = 0.25, value = "#2"),
  list(horizontalAsymptoteName = "Asymptote 3", horizontalAsymptoteValue = 0.75, value = "#3")
)
options$outcome <- c("test1", "test2")
options$detectionPlotDataDisplayType <- "points"
options$verticalAsymptotes <- list(
  list(value = "#", verticalAsymptoteValue = 0.1, verticallAsymptoteName = "Asymptote 1"),
  list(value = "#2", verticalAsymptoteValue = 0.2, verticallAsymptoteName = "Asymptote 2"),
  list(value = "#3", verticalAsymptoteValue = 0.3, verticallAsymptoteName = "Asymptote 3")
)
options$detectionPlotCi <- TRUE
options$modelFitTable <- TRUE
options$xAxisTicksType <- "dataAndModelBased"
set.seed(1)
results <- runAnalysis("probabilityOfDetection", "EXAMPLE 8 hit miss repeated measures 24.csv", options)

test_that("Vertical asymptotes table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_asymptoteContainer"]][["collection"]][["mainContainer_asymptoteContainer_xAsymptotesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Asymptote 1", 0.1, 0.663466358381688, "Asymptote 2", 0.2, 0.908621215337589,
                                      "Asymptote 3", 0.3, 0.980450259512257))
})

test_that("Horizontal asymptotes table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_asymptoteContainer"]][["collection"]][["mainContainer_asymptoteContainer_yAsymptotesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Asymptote 1", 0.0580637232550454, 0.5, "Asymptote 2", -0.00981973596020396,
                                      0.25, "Asymptote 3", 0.125953355588338, 0.75))
})

test_that("Detection plot matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_detectionPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "detection-plot")
})

test_that("Fit table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_fitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(290.470583966239))
})

test_that("Parameter estimates table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_mainTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.939354906227213, "Intercept", 16.1813493626685, "target.size"
                                 ))
})

options <- analysisOptions("probabilityOfDetection")
options$covariate <- "depth.inch"
options$horizontalAsymptotes <- list()
options$logTransformedCovariate <- TRUE
options$outcome <- "hit.miss"
options$detectionPlotDataDisplayType <- "points"
options$verticalAsymptotes <- list()
options$detectionPlotCi <- TRUE
options$xAxisTicksType <- "dataAndModelBased"
set.seed(1)
# This fixture also contains a zero depth. The log-scale fit uses the positive rows.
example3 <- subset(read.csv("EXAMPLE 3 hm.csv"), depth.inch > 0)
results <- runAnalysis("probabilityOfDetection", example3, options)


test_that("Detection plot matches for example 3", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_detectionPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "detection-plot-ex3")
})

test_that("Parameter estimates table results matches for example 3", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_mainTable"]][["data"]]
  jaspTools::expect_equal_tables(table, list(17.6573206618451, "Intercept", 4.39007841700679, "log(depth.inch)"))
})

test_that("Detection plot confidence band is a two-sided interval on the link scale", {
  dataset <- na.omit(transform(example3, logDepth = log(depth.inch)))

  checkBand <- function(results, ciLevel, link) {
    model    <- glm(hit.miss ~ logDepth, family = binomial(link), data = dataset)
    plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_detectionPlot"]][["data"]]
    layers   <- ggplot2::ggplot_build(results[["state"]][["figures"]][[plotName]][["obj"]])[["data"]]
    isBand   <- vapply(layers, function(l) "ymin" %in% names(l), logical(1))
    expect_equal(sum(isBand), 1)
    band     <- layers[[which(isBand)]]
    pred     <- predict(model, data.frame(logDepth = band[["x"]]), se.fit = TRUE)
    z        <- qnorm(1 - (1 - ciLevel) / 2)
    linkinv  <- binomial(link)[["linkinv"]]
    expect_equal(band[["ymin"]], unname(linkinv(pred[["fit"]] - z * pred[["se.fit"]])), tolerance = 1e-6)
    expect_equal(band[["ymax"]], unname(linkinv(pred[["fit"]] + z * pred[["se.fit"]])), tolerance = 1e-6)
  }

  checkBand(results, 0.95, "logit")

  options$detectionPlotCiLevel <- 0.8
  set.seed(1)
  checkBand(runAnalysis("probabilityOfDetection", example3, options), 0.8, "logit")

  options$linkFunction <- "probit"
  set.seed(1)
  checkBand(runAnalysis("probabilityOfDetection", example3, options), 0.8, "probit")
})

test_that("Detection plot uses raw depths on the logarithmic axis for a log-depth fit", {
  # In these units all depths exceed 1, so the original plot has finite but incorrect coordinates.
  data <- data.frame(
    Depth = 10 * c(3.2, 4.2, 0.12, 0.18, 0.21, 0.27, 0.35, 0.39, 0.45, 0.51, 0.58, 0.65,
                   0.72, 0.82, 0.9, 1.07, 1.22, 1.42, 1.67, 1.9, 2.2, 2.5, 2.85, 3.8),
    Outcome = factor(ifelse(seq_len(24) %in% c(1, 2, 6, 9, 11, 13, 15, 17, 18, 20, 21, 23, 24),
                            "Present", "Miss"))
  )
  options <- analysisOptions("probabilityOfDetection")
  options$covariate <- "Depth"
  options$outcome <- "Outcome"
  options$logTransformedCovariate <- TRUE
  options$logarithmicXAxis <- TRUE
  options$xAxisTicksType <- "dataAndModelBased"
  options$detectionPlotDataDisplay <- TRUE
  options$detectionPlotDataDisplayType <- "points"
  options$detectionPlotDataDisplayTypePointsJitter <- FALSE
  options$detectionPlotDensityDisplay <- TRUE
  options$detectionPlotCi <- TRUE
  options$detectionPlotCiLevel <- 0.95
  results <- runAnalysis("probabilityOfDetection", data, options, view = FALSE)

  plotName <- results$results$mainContainer$collection$mainContainer_detectionPlot$data
  plot <- if (is.character(plotName) && length(plotName) == 1L)
    results$state$figures[[plotName]]$obj
  plotLayers <- if (inherits(plot, "ggplot")) plot$layers else list()
  builtLayers <- if (inherits(plot, "ggplot")) ggplot2::ggplot_build(plot)$data else list()
  findLayer <- function(matches) {
    index <- match(TRUE, vapply(plotLayers, matches, logical(1)))
    builtLayers[index][[1L]]
  }
  isBand <- function(layer) inherits(layer$geom, "GeomRibbon")
  points <- findLayer(function(layer) inherits(layer$geom, "GeomPoint"))
  band <- findLayer(isBand)
  curve <- findLayer(function(layer) inherits(layer$geom, "GeomLine") &&
                       "probability" %in% names(layer$data))
  densityLayer <- findLayer(function(layer) inherits(layer$geom, "GeomLine") &&
                              "g" %in% names(layer$data))

  model <- glm(Outcome ~ log(Depth), family = binomial("logit"), data = data)
  estimates <- coef(model)
  covariances <- vcov(model)
  curveLogDepth <- log(10) * curve$x
  bandLogDepth <- log(10) * band$x
  bandLink <- estimates[1L] + estimates[2L] * bandLogDepth
  bandSE <- sqrt(covariances[1L, 1L] + 2 * covariances[1L, 2L] * bandLogDepth +
                   covariances[2L, 2L] * bandLogDepth^2)
  offset <- qnorm(0.975) * bandSE
  # A high-resolution density on log10 depths gives the peak locations on the built axis.
  expectedPeaks <- vapply(split(log10(data$Depth), data$Outcome), function(depth) {
    estimate <- stats::density(depth, n = 4096L)
    estimate$x[which.max(estimate$y)]
  }, numeric(1L))
  densityPeaks <- densityLayer$x[c(which.min(densityLayer$y), which.max(densityLayer$y))]

  expect_equal(points$x, log10(data$Depth), tolerance = 1e-8)
  expect_equal(curve$y, plogis(estimates[1L] + estimates[2L] * curveLogDepth), tolerance = 1e-6)
  expect_equal(band$ymin, plogis(bandLink - offset), tolerance = 1e-6)
  expect_equal(band$ymax, plogis(bandLink + offset), tolerance = 1e-6)
  expect_equal(densityPeaks, unname(expectedPeaks), tolerance = 0.01)
})

test_that("Detection plot omits off-scale reference lines with both log options", {
  logDepth <- seq(1.5, 2.5, length.out = 12L)
  data <- data.frame(
    Depth = c(logDepth, logDepth + 0.0005),
    Outcome = factor(rep(c("Miss", "Present"), each = length(logDepth)))
  )
  model <- glm(Outcome ~ Depth, family = binomial("logit"), data = data)
  fillPlot <- jaspQualityControl:::.podFillDetectionPlot
  plotArgs <- list(
    formula = formula(model), dataset = data, model = model,
    yAsymptotes = c(0.01, 0.5, 0.99), xAsymptotes = c(-1000, 2.1, 1000),
    geoms = "none", xBreaks = "dataBased", addJitter = FALSE,
    logarithmicXaxis = TRUE, logTransformedCovariate = TRUE
  )
  plot <- do.call(fillPlot, plotArgs)

  referenceFeet <- function(color) {
    layers <- Filter(function(layer) identical(layer$aes_params$colour, color), plot$layers)
    line <- layers[1L][[1L]]$data
    line$x[line$y == 0]
  }
  halfProbabilityLogDepth <- -coef(model)[[1L]] / coef(model)[[2L]]
  expect_equal(referenceFeet("orange"), exp(halfProbabilityLogDepth), tolerance = 1e-4)
  expect_equal(referenceFeet("green"), exp(2.1), tolerance = 1e-8)
})

test_that("Interactive detection curves predict at raw depths on a logarithmic axis", {
  options <- analysisOptions("probabilityOfDetection")
  options$covariate <- "depth.inch"
  options$outcome <- "hit.miss"
  options$logarithmicXAxis <- TRUE
  options$detectionPlotDataDisplay <- FALSE
  options$detectionPlotDensityDisplay <- FALSE

  for (logCovariate in c(FALSE, TRUE)) {
    options$logTransformedCovariate <- logCovariate
    results <- runAnalysis("probabilityOfDetection", example3, options, view = FALSE)
    plotName <- results$results$mainContainer$collection$mainContainer_detectionPlot$data
    plot <- results$state$figures[[plotName]]$obj
    traces <- jaspGraphs::convertGgplotToPlotly(plot, returnJSON = FALSE)$x$data
    expect_length(traces, 1L)
    curve <- traces[[1L]]
    expect_true(any(curve$x < 0))
    expect_true(all(is.finite(curve$y)))

    toModelX <- if (logCovariate) log else identity
    modelData <- transform(example3, depth = toModelX(depth.inch))
    model <- glm(hit.miss ~ depth, family = binomial("logit"), data = modelData)
    expected <- predict(model, data.frame(depth = toModelX(10^curve$x)), type = "response")
    expect_equal(as.numeric(curve$y), unname(expected), tolerance = 1e-8)

    hover <- strcapture("covariate: ([^<]+)<br />probability: ([^<]+)", curve$text[[1L]],
                        list(covariate = numeric(), probability = numeric()))
    expect_equal(hover$covariate, 10^curve$x[1L], tolerance = 1e-6)
    expect_equal(hover$probability, unname(expected[1L]), tolerance = 1e-6)
  }
})

test_that("Either logarithmic option rejects zero and negative depths", {
  options <- analysisOptions("probabilityOfDetection")
  options$covariate <- "Depth"
  options$outcome <- "Outcome"
  logOptions <- expand.grid(logTransformedCovariate = c(FALSE, TRUE), logarithmicXAxis = c(FALSE, TRUE))

  for (invalidDepth in c(0, -1)) {
    data <- data.frame(Depth = c(invalidDepth, 1:7), Outcome = factor(rep(0:1, 4L)))
    for (i in seq_len(nrow(logOptions))) {
      options[names(logOptions)] <- logOptions[i, ]
      results <- runAnalysis("probabilityOfDetection", data, options, view = FALSE)
      if (any(unlist(logOptions[i, ])))
        expect_match(results$results$errorMessage, "The covariate must be greater than zero", fixed = TRUE)
      else
        expect_identical(results$status, "complete")
    }
  }
})
