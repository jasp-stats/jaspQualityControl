context("[Quality Control] DoE Analysis - stepwise selection")

# Backward and stepwise (both directions) selection by AIC, per design. The reference is stats::step() with the same
# start, scope and direction. The analysis selects in coded units; the factors of both designs below lie symmetrically
# around 0, so coding only rescales their columns. That leaves the AIC of every candidate model unchanged, and step()
# on the data as they are takes the same path.

stepwiseRows <- function(results, dep) results[["results"]][[dep]][["collection"]][[paste0(dep, "_stepwiseTable")]][["data"]]
stepwiseAic  <- function(results, dep) vapply(stepwiseRows(results, dep), function(row) row[["AIC"]], numeric(1))
finalTerms   <- function(results, dep) {
  formula <- tail(stepwiseRows(results, dep), 1)[[1]][["formula"]]
  if (formula == "") character(0) else strsplit(formula, " + ", fixed = TRUE)[[1]]
}
stepTerms    <- function(fit) gsub("I\\((.*)\\^2\\)", "\\1^2", attr(stats::terms(fit), "term.labels")) # I(A^2) is shown as A^2
modelRsq     <- function(results, dep) results[["results"]][[dep]][["collection"]][[paste0(dep, "_tableSummary")]][["data"]][[1]][["rsq"]]

stepReference <- function(scope, data, method) {
  start <- if (method == "backward") scope else stats::update(scope, . ~ 1)
  # do.call() puts the data itself into the model call, which step() evaluates again for every candidate model
  stats::step(do.call(stats::lm, list(formula = start, data = data)), scope = scope, direction = method, trace = 0)
}

expectSameSelection <- function(results, reference) {
  expect_equal(stepwiseAic(results, "Result"), reference[["anova"]][["AIC"]])
  expect_setequal(finalTerms(results, "Result"), stepTerms(reference))
  expect_equal(modelRsq(results, "Result"), summary(reference)[["r.squared"]])
}

#### Two-level factorial design, main effects and two-factor interactions ####
factors        <- c("A", "B", "C", "D", "E")
factorialData  <- read.csv("datasets/doeAnalysis/2level5facFull.csv", fileEncoding = "UTF-8-BOM")
factorialScope <- Result ~ (A + B + C + D + E)^2

factorialStepwiseOptions <- function(method) {
  options <- doeOptions("factorial", response = "Result", continuous = factors, stepwiseMethod = method)
  options$highestOrder <- FALSE
  options$modelTerms   <- c(lapply(factors, function(factor) list(components = factor)),
                            lapply(utils::combn(factors, 2, simplify = FALSE), function(pair) list(components = pair)))
  options
}

for (method in c("backward", "both")) {
  test_that(sprintf("Factorial design, %s selection follows stats::step()", method), {
    set.seed(123)
    results <- doeRun("datasets/doeAnalysis/2level5facFull.csv", factorialStepwiseOptions(method), view = FALSE)
    expectSameSelection(results, stepReference(factorialScope, factorialData, method))
  })
}

#### Central composite design, full quadratic model ####
rsmData  <- read.csv("datasets/doeAnalysis/RSM3contCCD.csv", fileEncoding = "UTF-8-BOM")
rsmScope <- Result ~ A + B + C + I(A^2) + I(B^2) + I(C^2) + A:B + A:C + B:C

rsmStepwiseOptions <- function(method) {
  options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"), stepwiseMethod = method)
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "fullQuadratic"
  options
}

for (method in c("backward", "both")) {
  test_that(sprintf("Response surface design, %s selection follows stats::step()", method), {
    set.seed(123)
    results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", rsmStepwiseOptions(method), view = FALSE)
    expectSameSelection(results, stepReference(rsmScope, rsmData, method))
  })
}

test_that("A contour plot of a factor that the selection removed gives an error", {
  # backward selection keeps B and B^2 (see above), so the plot of A and B cannot be drawn
  options <- rsmStepwiseOptions("backward")
  options$contourSurfacePlot          <- TRUE
  options$contourSurfacePlotType      <- "contourPlot"
  options$contourSurfacePlotVariables <- c("A", "B")
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options, view = FALSE)
  plots   <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]]
  expect_named(plots, "Result_contourSurfacePlot_Contour plot of Result vs A and B")
  expect_identical(plots[[1]][["status"]], "error")
  expect_match(plots[[1]][["error"]][["errorMessage"]],
               "not included in the final model: A. They might have been removed during model selection.", fixed = TRUE)
})

test_that("A stepwise selection that fails gives an error that names the stepwise method", {
  # the full 2^2 model has as many terms as runs, so its AIC is -Inf and backward selection cannot start
  options <- doeOptions("factorial", response = "Result", continuous = c("A", "B"), stepwiseMethod = "backward")
  options$highestOrder <- FALSE
  options$modelTerms   <- list(list(components = "A"), list(components = "B"), list(components = c("A", "B")))
  set.seed(123)
  results   <- doeRun("datasets/doeAnalysis/2level2facFull.csv", options, view = FALSE)
  errorPlot <- results[["results"]][["errorPlot"]]
  expect_identical(errorPlot[["title"]], "Error")
  expect_identical(errorPlot[["status"]], "error")
  # the rest of the message is the error of stats::step(), which R may translate
  expect_match(errorPlot[["error"]][["errorMessage"]],
               "^Stepwise method failed\\. Please consider a different method or starting model\\. .+")
})
