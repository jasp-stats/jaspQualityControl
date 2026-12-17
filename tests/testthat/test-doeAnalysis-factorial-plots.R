test_that("Quadratic main effects average over unplotted factor levels", {
  runs <- expand.grid(A = -2:2, B = factor(c("high", "low")), replicate = 1:2)
  runs$y <- with(runs, 100 + 10*A + 7*A^2 + (20 + A)*(B == "high") + replicate)
  fit <- lm(y ~ A*B + I(A^2), runs)
  # The DoE state uses display labels for the fitted coefficients.
  names(fit$coefficients)[names(fit$coefficients) == "I(A^2)"] <- "A^2"

  for (ci in c(FALSE, TRUE)) {
    emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, "A", .95, ci, gridResolution = 5)
    expect_equal(emm$emmean, as.numeric(tapply(runs$y, runs$A, mean)))
    if (ci) {
      L <- colMeans(model.matrix(fit)[runs$A == -2, , drop = FALSE])
      halfWidth <- qt(.975, df.residual(fit)) * sqrt(drop(L %*% vcov(fit) %*% L))
      expect_equal(c(emm$lower.CL[1], emm$upper.CL[1]), 118.5 + c(-1, 1)*halfWidth)
    }
  }
})

test_that("Interaction estimates respect the fitted model's estimable cells", {
  runs <- expand.grid(replicate = 1:2, Z = -1:1, cell = 1:5)
  runs$A <- factor(c("a", "b", "a", "b", "c")[runs$cell])
  runs$B <- factor(c("x", "x", "y", "y", "z")[runs$cell])
  runs$y <- seq_len(nrow(runs)) + runs$Z^2
  fit <- lm(y ~ A + B + Z + I(Z^2), runs)
  observed <- unique(paste(runs$A, runs$B))

  for (ci in c(FALSE, TRUE)) {
    emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, c("A", "B"), .95, ci)
    estimable <- paste(emm$A, emm$B) %in% observed
    expect_equal(is.finite(emm$emmean), estimable)
    if (ci) expect_equal(is.finite(emm$lower.CL) & is.finite(emm$upper.CL), estimable)
  }

  # An emmeans error must not substitute arbitrary values for the aliased cells.
  old <- options("emmeans")
  on.exit(options(old), add = TRUE)
  emmeans::emm_options(rg.limit = 1)
  expect_error(jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, c("A", "B"), .95),
               "limit")
})

test_that("Numeric-looking discrete labels retain their spelling and order", {
  labels <- c("10", "01", "1", "02")
  axis <- jaspQualityControl:::.doeAnalysisPlotXAxis(data.frame(A = factor(labels)), "A", "discrete")
  expect_equal(as.character(axis$emm$x), labels)
  expect_equal(levels(axis$emm$x), c("01", "1", "02", "10"))
})

test_that("Dropping the design factor leaves no factorial plot candidates", {
  runs <- expand.grid(A = -1:1, adjustment = 1:4, Block = factor(1:2))
  runs$y <- with(runs, adjustment + as.integer(Block))
  options <- list(designType = "factorialDesign", continuousFactorsFactorial = "A")
  nuisanceOnly <- lm(y ~ adjustment + Block, runs)
  expect_length(jaspQualityControl:::.doeAnalysisPlotFactorCandidates(options, nuisanceOnly), 0)
  expect_equal(jaspQualityControl:::.doeAnalysisPlotFactorCandidates(options, update(nuisanceOnly, . ~ . + A)), "A")
})

test_that("An x predictor named trace keeps its coordinates and point groups", {
  emm <- expand.grid(trace = c(10, 20, 30), batch = factor(c("blue", "red")))
  axis <- jaspQualityControl:::.doeAnalysisPlotXAxis(emm, "trace", "continuous", trace = emm$batch)
  expect_equal(axis$emm$x, emm$trace)
  expect_equal(axis$emm$trace, emm$batch)
  expect_equal(axis$emmForPoints$x, c(10, 30, 10, 30))
  expect_equal(as.character(axis$emmForPoints$trace), c("blue", "blue", "red", "red"))
})

factorialTestPlots <- function(model, fixed = character(), continuous = character(), interaction = FALSE) {
  # Exercise the subplot builders, capturing their ggplots and error messages in memory.
  newPlot <- function(title, ...) {
    plot <- new.env(parent = emptyenv())
    plot$setError <- function(message) plot$error <- message
    plot
  }
  testthat::local_mocked_bindings(
    createJaspPlot = newPlot, createJaspContainer = function(...) new.env(parent = emptyenv()),
    .package = "jaspQualityControl"
  )
  options <- list(designType = "factorialDesign", fixedFactorsFactorial = fixed,
                  continuousFactorsFactorial = continuous, mainEffectsPlotCi = TRUE,
                  mainEffectsPlotCiLevel = .95, interactionPlotCi = TRUE, interactionPlotCiLevel = .95)
  result <- list(y = list(doeResult = list(object = list(regression = list(object = model)))))
  container <- new.env(parent = emptyenv())
  if (interaction) {
    jaspQualityControl:::.doeAnalysisPlotInteractionEffectsSubplots(container, "y", options, result, TRUE)
    return(Filter(is.environment, as.list(container$interactionEffect)))
  }
  jaspQualityControl:::.doeAnalysisPlotMainEffectsSubplots(container, "y", options, result, TRUE)
  Filter(is.environment, as.list(container$mainEffect))
}

test_that("Continuous main-effect intervals cover the fitted predictor range", {
  runs <- expand.grid(A = seq(0, .001, length.out = 5), replicate = 1:2)
  runs$y <- with(runs, 200*A + replicate)
  plot <- factorialTestPlots(lm(y ~ A, runs), continuous = "A")[[1]]$plotObject
  built <- ggplot2::ggplot_build(plot)
  expect_equal(built$layout$panel_params[[1]]$x.range, c(-.00015, .00115))
  band <- built$data[[1]]
  expect_equal(range(band$x), range(runs$A))
  expect_true(all(band$ymin < band$ymax))
})

test_that("Unestimable marginal means produce an explanation for the affected subplot", {
  runs <- expand.grid(cell = 1:5, Z = -1:1, replicate = 1:2)
  runs$A <- factor(c("a", "b", "a", "b", "c")[runs$cell])
  runs$B <- factor(c("x", "x", "y", "y", "z")[runs$cell])
  runs$y <- seq_len(nrow(runs))
  fit <- lm(y ~ A + B + Z, runs)
  main <- factorialTestPlots(fit, c("A", "B"), "Z")
  pairs <- factorialTestPlots(fit, c("A", "B"), "Z", interaction = TRUE)
  expect_match(main$mainEffect_A$error, "No marginal means are estimable")
  expect_match(pairs$interaction_Z_x_A$error, "No marginal means are estimable")
  expect_equal(sum(is.finite(pairs$interaction_A_x_B$plotObject$data$emmean)), 5)
})

test_that("Distinct main effects and factor pairs survive result-key collisions", {
  factors <- c("A.B", "A_B", "A", "B_x_C", "A_x_B", "C")
  runs <- expand.grid(setNames(rep(list(factor(1:2)), length(factors)), factors))
  runs$y <- seq_len(nrow(runs)) + rep(c(.1, -.2, .5), length.out = nrow(runs))
  fit <- lm(y ~ ., runs)
  main <- factorialTestPlots(fit, fixed = factors)
  pairs <- factorialTestPlots(fit, fixed = factors, interaction = TRUE)
  expect_length(main, length(factors))
  expect_length(pairs, choose(length(factors), 2))
  expect_setequal(vapply(main, function(p) p$plotObject$scales$get_scales("x")$name, ""), factors)
  expect_true(all(c("interaction_A_x_B_x_C", "interaction_A_x_B_x_C_1") %in% names(pairs)))
})

test_that("Marginal-mean failures are reported with a translatable explanation", {
  runs <- expand.grid(A = factor(c("a", "b")), Z = -1:1, replicate = 1:2)
  runs$y <- seq_len(nrow(runs)) + runs$Z
  fit <- lm(y ~ A + Z, runs)
  old <- options("emmeans")
  on.exit(options(old), add = TRUE)
  # The continuous grid exceeds the limit; the two-level factor does not.
  emmeans::emm_options(rg.limit = 10)
  main <- factorialTestPlots(fit, "A", "Z")
  expect_equal(main$mainEffect_Z$error,
               "The marginal means could not be computed: the fitted model requires too many combinations of factor settings.")
  expect_null(main$mainEffect_A$error)

  other <- try(stop("unexpected failure"), silent = TRUE)
  expect_equal(jaspQualityControl:::.doeFactorialPlotEmmeansError(other),
               "The marginal means could not be computed: unexpected failure")
})
