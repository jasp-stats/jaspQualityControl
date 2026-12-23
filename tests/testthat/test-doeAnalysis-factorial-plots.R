test_that("Quadratic main effects average over unplotted factor levels", {
  runs <- expand.grid(A = -2:2, B = factor(c("high", "low")), replicate = 1:2)
  runs$y <- with(runs, 100 + 10*A + 7*A^2 + (20 + A)*(B == "high") + replicate)
  fit <- lm(y ~ A*B + I(A^2), runs)
  # The DoE state uses display labels for the fitted coefficients.
  names(fit$coefficients)[names(fit$coefficients) == "I(A^2)"] <- "A^2"

  for (ci in c(FALSE, TRUE)) {
    emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, "A", list(A = -2:2), .95, ci)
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
    emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, c("A", "B"), list(), .95, ci)
    estimable <- paste(emm$A, emm$B) %in% observed
    expect_equal(is.finite(emm$emmean), estimable)
    if (ci) expect_equal(is.finite(emm$lower.CL) & is.finite(emm$upper.CL), estimable)
  }

  # An emmeans error must not substitute arbitrary values for the aliased cells.
  old <- options("emmeans")
  on.exit(options(old), add = TRUE)
  emmeans::emm_options(rg.limit = 1)
  expect_error(jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, c("A", "B"), list(), .95, TRUE),
               "limit")
})

test_that("Numeric-looking discrete labels retain their spelling and order", {
  labels <- c("10", "01", "1", "02")
  x <- jaspQualityControl:::.doeAnalysisPlotDiscreteX(factor(labels))
  expect_equal(as.character(x), labels)
  expect_equal(levels(x), c("01", "1", "02", "10"))
})

test_that("Only design factors kept in the fitted model are plotted", {
  runs <- expand.grid(A = -1:1, adjustment = 1:4, Block = factor(1:2))
  runs$y <- with(runs, adjustment + as.integer(Block))
  nuisanceOnly <- lm(y ~ adjustment + Block, runs)
  expect_length(jaspQualityControl:::.doeAnalysisPlotFactors(nuisanceOnly, "A", character()), 0)
  expect_equal(jaspQualityControl:::.doeAnalysisPlotFactors(update(nuisanceOnly, . ~ . + A), "A", character()), "A")
})

test_that("A continuous factor of a pair goes on the x-axis", {
  pairs <- jaspQualityControl:::.doeAnalysisPlotPairs(c("D", "C", "E"), continuousPredictors = "C")
  expect_equal(pairs, list(c("C", "D"), c("D", "E"), c("C", "E")))
})

factorialTestPlots <- function(model, fixed = character(), continuous = character(), interaction = FALSE,
                               coding = NULL, ci = TRUE) {
  # Exercise the subplot builder, capturing its ggplots and error messages in memory.
  newPlot <- function(title, ...) {
    plot <- new.env(parent = emptyenv())
    plot$setError <- function(message) plot$error <- message
    plot
  }
  testthat::local_mocked_bindings(
    createJaspPlot = newPlot, createJaspContainer = function(...) new.env(parent = emptyenv()),
    .package = "jaspQualityControl"
  )
  ns <- asNamespace("jaspQualityControl")
  # Automatic coding: the low and high levels are the observed extremes.
  if (is.null(coding) && length(continuous) > 0)
    coding <- data.frame(factor = continuous,
                         low  = vapply(continuous, function(f) as.character(min(model$model[[f]])), ""),
                         high = vapply(continuous, function(f) as.character(max(model$model[[f]])), ""))
  factors  <- ns$.doeAnalysisPlotFactors(model, continuous, fixed)
  termSets <- if (interaction) ns$.doeAnalysisPlotPairs(factors, continuous) else as.list(factors)
  name     <- if (interaction) "interactionEffect" else "mainEffect"
  container <- new.env(parent = emptyenv())
  ns$.doeAnalysisPlotFactorialSubplots(container, name, "Plots", 1, termSets, list(object = model, coding = coding),
                                       "y", continuous, ci, .95, "no plots")
  Filter(is.environment, as.list(container[[name]]))
}

test_that("Continuous main-effect intervals cover the fitted predictor range", {
  runs <- expand.grid(A = seq(0, .001, length.out = 5), replicate = 1:2)
  runs$y <- with(runs, 200*A + replicate)
  plot <- factorialTestPlots(lm(y ~ A, runs), continuous = "A")[[1]]$plotObject
  built <- ggplot2::ggplot_build(plot)
  band <- built$data[[1]]
  expect_equal(range(band$x), range(runs$A))
  expect_true(all(band$ymin < band$ymax))
  expect_equal(plot$scales$get_scales("x")$breaks, jaspGraphs::getPrettyAxisBreaks(range(runs$A)))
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
  expect_equal(sum(is.finite(pairs$interaction_A_x_B$plotObject$data$y)), 5)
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
  expect_setequal(vapply(main, function(p) p$plotObject$labels$x, ""), factors)
  expect_true(all(c("interaction_A_x_B_x_C", "interaction_A_x_B_x_C_1") %in% names(pairs)))
})

test_that("Factors named like plot columns keep their values", {
  runs <- expand.grid(group = c(10, 20, 30), x = factor(c("blue", "red")), replicate = 1:2)
  runs$y <- with(runs, group + (x == "red") * group / 2 + replicate)
  plot <- factorialTestPlots(lm(y ~ group * x, runs), fixed = "x", continuous = "group", interaction = TRUE)[[1]]$plotObject
  expect_equal(range(plot$data$x), c(10, 30))
  expect_equal(levels(plot$data$group), c("blue", "red"))
})

test_that("Lines of a continuous factor are drawn at its coding levels with readable labels", {
  # The labels follow the decimals preference. jaspTools::analysisOptions() in earlier test files resets it to 3, so set it here.
  oldDecimals <- get0(".numDecimals", envir = globalenv(), inherits = FALSE)
  assign(".numDecimals", 3, envir = globalenv())
  on.exit(if (is.null(oldDecimals)) rm(".numDecimals", envir = globalenv()) else assign(".numDecimals", oldDecimals, envir = globalenv()), add = TRUE)

  axial <- 2^(2/4)  # rotatable central composite design with two factors
  runs <- rbind(expand.grid(A = c(-1, 1), B = c(-1, 1)), data.frame(A = c(-axial, axial, 0, 0), B = c(0, 0, -axial, axial)),
                data.frame(A = 0, B = rep(0, 3)))
  runs$y <- with(runs, 10 + A + 2*B + A*B - A^2 + seq_along(A) / 10)
  fit <- lm(y ~ A * B + I(A^2) + I(B^2), runs)

  automatic <- factorialTestPlots(fit, continuous = c("A", "B"), interaction = TRUE)[[1]]$plotObject
  expect_equal(levels(automatic$data$group), c("Low (\u20131.414)", "High (1.414)"))
  expect_equal(sort(unique(automatic$data$x))[c(1, 51)], c(-axial, axial))

  manual <- data.frame(factor = c("A", "B"), low = c("-1", "-1"), high = c("1", "1"))
  plot <- factorialTestPlots(fit, continuous = c("A", "B"), interaction = TRUE, coding = manual)[[1]]$plotObject
  expect_equal(levels(plot$data$group), c("Low (\u20131)", "High (1)"))
  emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, c("A", "B"), list(A = 0, B = c(-1, 1)), .95, FALSE)
  expect_equal(plot$data$y[plot$data$x == 0], emm$emmean)
})

test_that("Discrete x-axes use dodged error bars, and none without intervals", {
  runs <- expand.grid(A = factor(c("a", "b", "c")), B = factor(c("x", "y")), replicate = 1:2)
  runs$y <- seq_len(nrow(runs)) %% 5 + as.integer(runs$A)
  fit <- lm(y ~ A * B, runs)
  hasErrorbars <- function(plot) any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomErrorbar"), logical(1)))
  withCi <- factorialTestPlots(fit, fixed = c("A", "B"), interaction = TRUE)[[1]]$plotObject
  withoutCi <- factorialTestPlots(fit, fixed = c("A", "B"), interaction = TRUE, ci = FALSE)[[1]]$plotObject
  expect_true(hasErrorbars(withCi))
  expect_false(hasErrorbars(withoutCi))
  expect_s3_class(withoutCi$layers[[1]]$position, "PositionDodge")
  expect_no_error(ggplot2::ggplot_build(withoutCi))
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

test_that("Other continuous factors with two settings are held at their mean", {
  # Unbalanced runs (e.g. after missing responses): the mean of B is not the midpoint of its two settings.
  runs <- data.frame(A = factor(c("a", "b", "a", "b", "a", "b", "a")), B = c(-1, -1, 1, 1, 1, 1, 1))
  runs$y <- c(1, 3, 6, 9, 5, 8, 7)
  fit <- lm(y ~ A + B, runs)
  emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, "A", list(), .95, FALSE)
  expected <- predict(fit, data.frame(A = factor(c("a", "b")), B = mean(runs$B)))
  expect_equal(emm$emmean, unname(expected))
})
