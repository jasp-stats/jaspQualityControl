# Helpers for the DoE analysis tests.
#
# The tests describe a design in DoE terms (response, discrete and continuous factors, covariates, blocks, stepwise
# method) and leave the analysis name and the design-specific option names to these helpers. When those change, only
# this file has to follow; the expected values in the test files stay untouched, which is what shows that the results
# did not change.

.doeDesignTypes <- c(factorial = "factorialDesign", responseSurface = "responseSurfaceDesign")

# Option names per design, keyed by the names the tests use.
.doeOptionNames <- function(design) {
  suffix <- switch(design, factorial = "Factorial", responseSurface = "ResponseSurface",
                   stop("Unknown design: ", design))
  c(response       = paste0("dependent", suffix),
    discrete       = paste0("fixedFactors", suffix),
    continuous     = paste0("continuousFactors", suffix),
    covariates     = "covariates",
    blocks         = paste0("blocks", suffix),
    stepwiseMethod = paste0("stepwiseMethod", suffix))
}

.doeDesignOf <- function(options) {
  design <- names(.doeDesignTypes)[match(options[["designType"]], .doeDesignTypes)]
  if (length(design) != 1 || is.na(design))
    stop("These options do not come from doeOptions().")
  design
}

# Default options for a design, with any of response, discrete, continuous, covariates, blocks and stepwiseMethod set.
doeOptions <- function(design = c("factorial", "responseSurface"), ...) {
  design  <- match.arg(design)
  options <- analysisOptions("doeAnalysis")
  options[["designType"]] <- .doeDesignTypes[[design]]
  doeSet(options, ...)
}

# Change response, discrete, continuous, covariates, blocks or stepwiseMethod of existing options.
doeSet <- function(options, ...) {
  values      <- list(...)
  optionNames <- .doeOptionNames(.doeDesignOf(options))
  unknown     <- setdiff(names(values), names(optionNames))
  if (length(unknown) > 0)
    stop("doeSet() only sets ", paste(names(optionNames), collapse = ", "), "; not ", paste(unknown, collapse = ", "))

  for (name in names(values))
    options[[optionNames[[name]]]] <- values[[name]]

  options
}

# Read response, discrete, continuous, covariates, blocks or stepwiseMethod from options.
doeGet <- function(options, name) {
  options[[.doeOptionNames(.doeDesignOf(options))[[name]]]]
}

doeRun <- function(dataset, options, ...) {
  runAnalysis("doeAnalysis", dataset, options, ...)
}

expectOptimizerSolutionSnapshot <- function(results, name) {
  table <- results[["results"]][["tableRoSolution"]]
  outcome <- Filter(function(state) is.list(state) && "searchFailed" %in% names(state),
                    results[["state"]][["other"]])
  expect_length(outcome, 1L)

  # A discarded optimizer start can vary across platforms with the same best solution.
  warningText <- "Some optimization runs failed; the best solution found is shown."
  isWarning <- vapply(table[["footnotes"]], function(note) identical(note[["text"]], warningText), logical(1))
  warningNote <- list(cols = NULL, myOrder = 0L, rows = NULL, symbol = "<em>Note.</em>", text = warningText)
  expected <- if (outcome[[1L]][["searchFailed"]]) list(warningNote) else list()
  expect_equal(table[["footnotes"]][isWarning], expected)
  table[["footnotes"]] <- table[["footnotes"]][!isWarning]
  jaspTools::expect_snapshot_table(table, name)
}
