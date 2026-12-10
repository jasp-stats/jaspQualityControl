context("[Quality Control] DoE Analysis")

# Basic tests

## Factorial designs

### Two factors full factorial (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = c("A", "B"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level2facFull.csv", options)

test_that("1.1 Two factors full factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "two-factors-full-factorial-anova")
})

test_that("1.2 Two factors full factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "two-factors-full-factorial-coded-coefficients")
})

test_that("1.3 Two factors full factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "two-factors-full-factorial-regression-equation-in-coded-units")
})

test_that("1.4 Two factors full factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "two-factors-full-factorial-model-summary")
})

### Five factors full factorial (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level5facFull.csv", options)


test_that("2.1 Five factors full factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-anova")
})

test_that("2.2 Five factors full factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-coded-coefficients")
})

test_that("2.3 Five factors full factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-regression-equation-in-coded-units")
})

test_that("2.4 Five factors full factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-model-summary")
})

### Five factors full factorial with covariates (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E"), covariates = "Covariate")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level5facFullCovariate.csv", options)

test_that("3.1 Five factors full factorial with covariates ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-with-covariates-anova")
})

test_that("3.2 Five factors full factorial with covariates Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-with-covariates-coded-coefficients")
})

test_that("3.3 Five factors full factorial with covariates Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-with-covariates-regression-equation-in-coded-units")
})

test_that("3.4 Five factors full factorial with covariates Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-factors-full-factorial-with-covariates-model-summary")
})

### Five factors fractional factorial (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level5facPart.csv", options)

test_that("4.1 Five factors fractional factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-factors-fractional-factorial-anova")
})

test_that("4.2 Five factors fractional factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-factors-fractional-factorial-coded-coefficients")
})

test_that("4.3 Five factors fractional factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-factors-fractional-factorial-regression-equation-in-coded-units")
})

test_that("4.4 Five factors fractional factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-factors-fractional-factorial-model-summary")
})

### Nine factors highest factorial ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E", "F", "G", "H", "J"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = "H"),
  list(components = "J"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("A", "F")),
  list(components = c("A", "G")),
  list(components = c("A", "H")),
  list(components = c("A", "J")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("B", "F")),
  list(components = c("B", "G")),
  list(components = c("B", "H")),
  list(components = c("B", "J")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("C", "F")),
  list(components = c("C", "G")),
  list(components = c("C", "H")),
  list(components = c("C", "J")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("D", "H")),
  list(components = c("D", "J")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("E", "H")),
  list(components = c("E", "J")),
  list(components = c("F", "G")),
  list(components = c("F", "H")),
  list(components = c("F", "J")),
  list(components = c("G", "H")),
  list(components = c("G", "J")),
  list(components = c("H", "J"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level9facFull.csv", options)

test_that("5.1 Nine factors highest factorial ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-highest-factorial-anova")
})

test_that("5.2 Nine factors highest factorial Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-highest-factorial-coded-coefficients")
})

test_that("5.3 Nine factors highest factorial Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-highest-factorial-regression-equation-in-coded-units")
})

test_that("5.4 Nine factors highest factorial Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-highest-factorial-model-summary")
})

### Nine factors smallest fractional factorial ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E", "F", "G", "H", "J"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = "H"),
  list(components = "J"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("A", "F")),
  list(components = c("A", "G")),
  list(components = c("A", "H")),
  list(components = c("A", "J")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("B", "F")),
  list(components = c("B", "G")),
  list(components = c("B", "H")),
  list(components = c("B", "J")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("C", "F")),
  list(components = c("C", "G")),
  list(components = c("C", "H")),
  list(components = c("C", "J")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("D", "H")),
  list(components = c("D", "J")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("E", "H")),
  list(components = c("E", "J")),
  list(components = c("F", "G")),
  list(components = c("F", "H")),
  list(components = c("F", "J")),
  list(components = c("G", "H")),
  list(components = c("G", "J")),
  list(components = c("H", "J"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level9facPart.csv", options)

test_that("6.1 Nine factors smallest fractional ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-smallest-fractional-anova")
})

test_that("6.2 Nine factors smallest fractional Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-smallest-fractional-coded-coefficients")
})

test_that("6.3 Nine factors smallest fractional Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-smallest-fractional-regression-equation-in-coded-units")
})

test_that("6.4 Nine factors smallest fractional Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "nine-factors-smallest-fractional-model-summary")
})

### One center point (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/oneCenterPointFactorial.csv", options)

test_that("7.1 One center point ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-anova")
})

test_that("7.2 One center point Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-coded-coefficients")
})

test_that("7.3 One center point Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-regression-equation-in-coded-units")
})

test_that("7.4 One center point Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-model-summary")
})


### Two center points (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/twoCenterPointFactorial.csv", options)

test_that("8.1 Two center points ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "two-center-points-anova")
})

test_that("8.2 Two center points Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "two-center-points-coded-coefficients")
})

test_that("8.3 Two center points Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "two-center-points-regression-equation-in-coded-units")
})

test_that("8.4 Two center points Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "two-center-points-model-summary")
})

### Four center points (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/fourCenterPointFactorial.csv", options)

test_that("9.1 Four center points ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "four-center-points-anova")
})

test_that("9.2 Four center points Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "four-center-points-coded-coefficients")
})

test_that("9.3 Four center points Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "four-center-points-regression-equation-in-coded-units")
})

test_that("9.4 Four center points Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "four-center-points-model-summary")
})

### Two blocks (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"), blocks = "Blocks")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/twoBlocksFactorial.csv", options)

test_that("10.1 Two blocks ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-anova")
})

test_that("10.2 Two blocks Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-coded-coefficients")
})

test_that("10.3 Two blocks Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-regression-equation-in-coded-units")
})

test_that("10.4 Two blocks Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-model-summary")
})

### Four blocks (verified with Minitab) ####
#
# options <- analysisOptions("doeAnalysis")
# options$dependentFactorial <- "Result"
# options$continuousFactorsFactorial <- c("A", "B", "C")
# options$blocksFactorial <- "Blocks"
# options$codeFactors <- TRUE
# options$codeFactorsMethod <- "automatic"
# options$tableEquation <- TRUE
# options$tableAlias <- TRUE
# options$highestOrder <- FALSE
# options$histogramBinWidthType <- "doane"
# options$modelTerms <- list(
#   list(components = "A"),
#   list(components = "B"),
#   list(components = "C"),
#   list(components = c("A", "B")),
#   list(components = c("B", "C")),
#   list(components = c("A", "C")),
#   list(components = c("A", "B", "C"))
# )
# set.seed(123)
# results <- doeRun("datasets/doeAnalysis/fourBlocksFactorial.csv", options, makeTests = T)

### Eight blocks (verified with Minitab) ####
#
# options <- analysisOptions("doeAnalysis")
# options$dependentFactorial <- "Result"
# options$continuousFactorsFactorial <- c("A", "B", "C", "D")
# options$blocksFactorial <- "Blocks"
# options$codeFactors <- TRUE
# options$codeFactorsMethod <- "automatic"
# options$tableEquation <- TRUE
# options$tableAlias <- TRUE
# options$highestOrder <- FALSE
# options$histogramBinWidthType <- "doane"
# options$modelTerms <- list(
#   list(components = "A"),
#   list(components = "B"),
#   list(components = "C"),
#   list(components = "D"),
#   list(components = c("A", "B")),
#   list(components = c("A", "C")),
#   list(components = c("A", "D")),
#   list(components = c("B", "C")),
#   list(components = c("B", "D")),
#   list(components = c("D", "C"))
# )
# set.seed(123)
# results <- doeRun("datasets/doeAnalysis/eightBlocksFactorial.csv", options)


### Two factor one HTC (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("AHTC", "B"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "B"),
  list(components = c("AHTC", "B"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2fac1htc.csv", options)

test_that("13.1 Two factor one HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-anova")
})

test_that("13.2 Two factor one HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-coded-coefficients")
})

test_that("13.3 Two factor one HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-regression-equation-in-coded-units")
})

test_that("13.4 Two factor one HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-model-summary")
})

### Five factor two HTC (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("AHTC", "BHTC", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "BHTC"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("AHTC", "BHTC")),
  list(components = c("AHTC", "C")),
  list(components = c("AHTC", "D")),
  list(components = c("AHTC", "E")),
  list(components = c("BHTC", "C")),
  list(components = c("BHTC", "D")),
  list(components = c("BHTC", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/5fac2htc.csv", options)


test_that("14.1 Five factor two HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-anova")
})

test_that("14.2 Five factor two HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-coded-coefficients")
})

test_that("14.3 Five factor two HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-regression-equation-in-coded-units")
})

test_that("14.4 Five factor two HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-model-summary")
})

### Seven factor three HTC (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("AHTC", "BHTC", "CHTC", "D", "E", "F", "G"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "AHTC"),
  list(components = "BHTC"),
  list(components = "CHTC"),
  list(components = "D"),
  list(components = "E"),
  list(components = "F"),
  list(components = "G"),
  list(components = c("AHTC", "BHTC")),
  list(components = c("AHTC", "CHTC")),
  list(components = c("AHTC", "D")),
  list(components = c("AHTC", "E")),
  list(components = c("AHTC", "F")),
  list(components = c("AHTC", "G")),
  list(components = c("BHTC", "CHTC")),
  list(components = c("BHTC", "D")),
  list(components = c("BHTC", "E")),
  list(components = c("BHTC", "F")),
  list(components = c("BHTC", "G")),
  list(components = c("CHTC", "D")),
  list(components = c("CHTC", "E")),
  list(components = c("CHTC", "F")),
  list(components = c("CHTC", "G")),
  list(components = c("D", "E")),
  list(components = c("D", "F")),
  list(components = c("D", "G")),
  list(components = c("E", "F")),
  list(components = c("E", "G")),
  list(components = c("G", "F"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/7fac3htc.csv", options)

test_that("15.1 Seven factor three HTC ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-anova")
})

test_that("15.2 Seven factor three HTC Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-coded-coefficients")
})

test_that("15.3 Seven factor three HTC Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-regression-equation-in-coded-units")
})

test_that("15.4 Seven factor three HTC Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-model-summary")
})

### Three factors three levels (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/3level3facFull.csv", options)

test_that("16.1 Three factors three levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "three-factors-three-levels-anova")
})

test_that("16.2 Three factors three levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "three-factors-three-levels-uncoded-coefficients")
})

test_that("16.3 Three factors three levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "three-factors-three-levels-discrete-predictor-levels")
})

test_that("16.4 Three factors three levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "three-factors-three-levels-regression-equation-in-uncoded-units")
})

test_that("16.5 Three factors three levelsModel Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "three-factors-three-levels-model-summary")
})

### Three factors 2*three and 1*four levels (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/4level3facFull.csv", options)

test_that("17.1 Three factors 2*three and 1*four levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "three-factors-2-three-and-1-four-levels-anova")
})

test_that("17.2 Three factors 2*three and 1*four levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "three-factors-2-three-and-1-four-levels-uncoded-coefficients")
})

test_that("17.3 Three factors 2*three and 1*four levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "three-factors-2-three-and-1-four-levels-discrete-predictor-levels")
})

test_that("17.4 Three factors 2*three and 1*four levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "three-factors-2-three-and-1-four-levels-regression-equation-in-uncoded-units")
})

test_that("17.5 Three factors 2*three and 1*four levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "three-factors-2-three-and-1-four-levels-model-summary")
})

### Four factors 1x three, 1*two, 1*five and 1*six levels  (verified with Minitab) ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("D", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/6level4facFull.csv", options)

test_that("18.1 Four factors 1x three, 1*two, 1*five and 1*six levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "four-factors-1x-three-1-two-1-five-and-1-six-levels-anova")
})

test_that("18.2 Four factors 1x three, 1*two, 1*five and 1*six levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "four-factors-1x-three-1-two-1-five-and-1-six-levels-uncoded-coefficients")
})

test_that("18.3 Four factors 1x three, 1*two, 1*five and 1*six levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "four-factors-1x-three-1-two-1-five-and-1-six-levels-discrete-predictor-levels")
})

test_that("18.4 Four factors 1x three, 1*two, 1*five and 1*six levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "four-factors-1x-three-1-two-1-1-six-levels-regression-equation-in-uncoded-units")
})

test_that("18.5 Four factors 1x three, 1*two, 1*five and 1*six levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "four-factors-1x-three-1-two-1-five-and-1-six-levels-model-summary")
})

## RSM designs ####

### Three continuous predictors CCD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options)

test_that("19.1 Three continuous predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-ccd-anova")
})

test_that("19.2 Three continuous predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-ccd-coded-coefficients")
})

test_that("19.3 Three continuous predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-ccd-regression-equation-in-coded-units")
})

test_that("19.4 Three continuous predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-ccd-model-summary")
})


### Five continuous predictors CCD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
set.seed(123)
options$sumOfSquaresType <- "type3"
results <- doeRun("datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("20.1 Five continuous predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-ccd-anova")
})

test_that("20.2 Five continuous predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-ccd-coded-coefficients")
})

test_that("20.3 Five continuous predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-ccd-regression-equation-in-coded-units")
})

test_that("20.4 Five continuous predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-ccd-model-summary")
})


### Three continuous and two categorical predictors CCD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", discrete = c("D", "E"), continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "1", highValue = "2"),
  list(predictors = "E", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3cont2discCCD.csv", options)

test_that("21.1 Three continuous and two categorical predictors CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-and-two-categorical-predictors-ccd-anova")
})

test_that("21.2 Three continuous and two categorical predictors CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-and-two-categorical-predictors-ccd-coded-coefficients")
})

test_that("21.3 Three continuous and two categorical predictors CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-and-two-categorical-ccd-regression-equation-in-coded-units")
})

test_that("21.4 Three continuous and two categorical predictors CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-and-two-categorical-predictors-ccd-model-summary")
})

### Four continuous and one categorical predictor CCD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", discrete = c("E"), continuous = c("A", "B", "C", "D"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM4cont1discCCD.csv", options)

test_that("22.1 Four continuous and one categorical predictor CCD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-and-one-categorical-predictor-ccd-anova")
})

test_that("22.2 Four continuous and one categorical predictor CCD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-and-one-categorical-predictor-ccd-coded-coefficients")
})

test_that("22.3 Four continuous and one categorical predictor CCD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-and-one-categorical-ccd-regression-equation-in-coded-units")
})

test_that("22.4 Four continuous and one categorical predictor CCD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-and-one-categorical-predictor-ccd-model-summary")
})

### Three continuous predictors BBD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3contBBD.csv", options)

test_that("23.1 Three continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-bbd-anova")
})

test_that("23.2 Three continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-bbd-coded-coefficients")
})

test_that("23.3 Three continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-bbd-regression-equation-in-coded-units")
})

test_that("23.4 Three continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "three-continuous-predictors-bbd-model-summary")
})

### Four continuous predictors BBD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM4contBBD.csv", options)

test_that("24.1 Four continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-predictors-bbd-anova")
})

test_that("24.2 Four continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-predictors-bbd-coded-coefficients")
})

test_that("24.3 Four continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-predictors-bbd-regression-equation-in-coded-units")
})

test_that("24.4 Four continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "four-continuous-predictors-bbd-model-summary")
})

### Five continuous predictors BBD (verified with Minitab) ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM5contBBD.csv", options)

test_that("25.1 Five continuous predictors BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-bbd-anova")
})

test_that("25.2 Five continuous predictors BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-bbd-coded-coefficients")
})

test_that("25.3 Five continuous predictors BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-bbd-regression-equation-in-coded-units")
})

test_that("25.4 Five continuous predictors BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "five-continuous-predictors-bbd-model-summary")
})

### Six continuous predictors one discrete predictor BBD (verified with Minitab) ####

options <- doeOptions("responseSurface",
                      response = "Result",
                      discrete = c("G"),
                      continuous = c("A", "B", "C", "D", "E", "F"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1"),
  list(predictors = "F", lowValue = "-1", highValue = "1"),
  list(predictors = "G", lowValue = "1", highValue = "2")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM6cont1discreteBBD.csv", options)

test_that("26.1 Six continuous predictors one discrete predictor BBD ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "six-continuous-predictors-one-discrete-predictor-bbd-anova")
})

test_that("26.2 Six continuous predictors one discrete predictor BBD Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "six-continuous-predictors-one-discrete-predictor-bbd-coded-coefficients")
})

test_that("26.3 Six continuous predictors one discrete predictor BBD Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "six-continuous-predictors-one-discrete-bbd-regression-equation-in-coded-units")
})

test_that("26.4 Six continuous predictors one discrete predictor BBD Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "six-continuous-predictors-one-discrete-predictor-bbd-model-summary")
})

# Specific tests ####

## Plots ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$plotNorm <- TRUE
options$plotHist <- TRUE
options$plotFitted <- TRUE
options$plotRunOrder <- TRUE
options$fourInOneResidualPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = "D"),
  list(components = "E"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("A", "D")),
  list(components = c("A", "E")),
  list(components = c("B", "C")),
  list(components = c("B", "D")),
  list(components = c("B", "E")),
  list(components = c("C", "D")),
  list(components = c("C", "E")),
  list(components = c("D", "E"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level5facFull.csv", options)

test_that("27.1 Factorial design plots Matrix residual plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_fourInOneResidualPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "matrix-residual-plot27")
})

test_that("27.2 Factorial design plots Residuals versus Fitted Values plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotFitted"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-versus-fitted-values27")
})

test_that("27.3 Factorial design plots Histogram of Residuals plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotHist"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-of-residuals27")
})

test_that("27.4 Factorial design plotsNormal Probability Plot of Residuals matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotNorm"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "normal-probability-plot-of-residuals27")
})

test_that("27.5 Factorial design plotsPareto Chart of Standardized Effects plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "pareto-chart-of-standardized-effects27")
})

test_that("27.6 Factorial design plotsResiduals versus Run Order plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_plotRunOrder"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "residuals-versus-run-order27")
})

test_that("27.7 Factorial design plotsANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "factorial-design-plots-anova")
})

test_that("27.8 Factorial design plotsCoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "factorial-design-plots-coded-coefficients")
})

test_that("27.9 Factorial design plotsRegression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "factorial-design-plots-regression-equation-in-coded-units")
})

test_that("27.10 Factorial design plotsModel Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "factorial-design-plots-model-summary")
})

## Sums of squares types ####

### Type 1 ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$sumOfSquaresType <- "type1"
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("28.1 Type 1 SS ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "type-1-ss-anova")
})

test_that("28.2 Type 1 SS Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "type-1-ss-coded-coefficients")
})

test_that("28.3 Type 1 SS Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "type-1-ss-regression-equation-in-coded-units")
})

test_that("28.4 Type 1 SS Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "type-1-ss-model-summary")
})

### Type 2 ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D", "E"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1"),
  list(predictors = "E", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$sumOfSquaresType <- "type2"
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM5contCCD.csv", options)

test_that("29.1 Type 2 SS ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "type-2-ss-anova")
})

test_that("29.2 Type 2 SS Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "type-2-ss-coded-coefficients")
})

test_that("29.3 Type 2 SS Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "type-2-ss-regression-equation-in-coded-units")
})

test_that("29.4 Type 2 SS Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "type-2-ss-model-summary")
})

## Coding squared terms ####

### Coded squared terms ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "0", highValue = "30"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM4contCCD_uncoded.csv", options)

test_that("30.1 Coded Squared Terms ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "coded-squared-terms-anova")
})

test_that("30.2 Coded Squared Terms Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "coded-squared-terms-coded-coefficients")
})

test_that("30.3 Coded Squared Terms Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "coded-squared-terms-regression-equation-in-coded-units")
})

test_that("30.4 Coded Squared Terms Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "coded-squared-terms-model-summary")
})


### Uncoded squared terms ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C", "D"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "0", highValue = "30"),
  list(predictors = "C", lowValue = "-1", highValue = "1"),
  list(predictors = "D", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- FALSE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM4contCCD_uncoded.csv", options)

test_that("31.1 Uncoded display uses coded ANOVA term tests", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  data <- read.csv("datasets/doeAnalysis/RSM4contCCD_uncoded.csv")
  data$B <- (data$B - 15) / 15 # the manual low/high levels are 0 and 30; A, C and D already use -1/+1
  fit <- stats::lm(Result ~ A + B + C + D + I(A^2) + I(B^2) + I(C^2) + I(D^2), data)
  ref <- car::Anova(fit, type = 3)[-1, ]
  sources <- vapply(table, function(x) trimws(gsub("\u00a0", "", x$terms)), character(1))
  labels <- c("A", "B", "C", "D", "A^2", "B^2", "C^2", "D^2", "Error")
  rows <- table[match(labels, sources)]
  expect_equal(vapply(rows, function(x) x$adjss, numeric(1)), unname(ref[["Sum Sq"]]), tolerance = 1e-9)
  expect_equal(vapply(rows[1:8], function(x) x$pval, numeric(1)), unname(ref[["Pr(>F)"]][1:8]), tolerance = 1e-9)
  expect_equal(table[[which(sources == "Model")]]$adjss, sum((data$Result - mean(data$Result))^2) - sum(resid(fit)^2))
})

test_that("31.2 Uncoded Squared Terms Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "uncoded-squared-terms-coded-coefficients")
})

test_that("31.3 Uncoded Squared Terms Regression Equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "uncoded-squared-terms-regression-equation-in-coded-units")
})

test_that("31.4 Uncoded Squared Terms Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "uncoded-squared-terms-model-summary")
})

## Factorial analysis with nominal levels ####

options <- doeOptions("factorial", response = "Result", discrete = c("A", "B", "C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/2level3facFullText.csv", options)

test_that("32.1 Factorial analysis with nominal levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "factorial-analysis-with-nominal-levels-anova")
})

test_that("32.2 Factorial analysis with nominal levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "factorial-analysis-with-nominal-levels-uncoded-coefficients")
})

test_that("32.3 Factorial analysis with nominal levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "factorial-analysis-with-nominal-levels-discrete-predictor-levels")
})

test_that("32.4 Factorial analysis with nominal levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "factorial-analysis-with-nominal-levels-regression-equation-in-uncoded-units")
})

test_that("32.5 Factorial analysis with nominal levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "factorial-analysis-with-nominal-levels-model-summary")
})

## RSM analysis with nominal levels ####

options <- doeOptions("responseSurface", response = "Result", discrete = c("C", "D"), continuous = c("A", "B"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "LevelA", highValue = "LevelB"),
  list(predictors = "D", lowValue = "WhateverLow", highValue = "WhateverHigh")
)
options$squaredTermsCoded <- TRUE
options$tableEquation <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$sumOfSquaresType <- "type3"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM2cont2discreteCCDText.csv", options)

test_that("33.1 RSM analysis with nominal levels ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "rsm-analysis-with-nominal-levels-anova")
})

test_that("33.2 RSM analysis with nominal levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "rsm-analysis-with-nominal-levels-uncoded-coefficients")
})

test_that("33.3 RSM analysis with nominal levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "rsm-analysis-with-nominal-levels-discrete-predictor-levels")
})

test_that("33.4 RSM analysis with nominal levels Regression Equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "rsm-analysis-with-nominal-levels-regression-equation-in-uncoded-units")
})

test_that("33.5 RSM analysis with nominal levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "rsm-analysis-with-nominal-levels-model-summary")
})

## Data Examples to verify output, Sums of squares and p-value match ####

### Data example 1 ####

#### Coded, factorial design ####
options <- doeOptions("factorial",
                      response = c("Strength"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)


test_that("34.1 Data example 1 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-coded-anova")
})

test_that("34.2 Data example 1 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-coded-coded-coefficients")
})

test_that("34.3 Data example 1 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-coded-regression-equation-in-coded-units")
})

test_that("34.4 Data example 1 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-coded-model-summary")
})

#### Uncoded, factorial design ####
options <- doeOptions("factorial",
                      response = c("Strength"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("35.1 Data example 1 (factorial, uncoded) - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-uncoded-anova")
})

test_that("35.2 Data example 1 (factorial, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-uncoded-uncoded-coefficients")
})

test_that("35.3 Data example 1 (factorial, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-uncoded-discrete-predictor-levels")
})

test_that("35.4 Data example 1 (factorial, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-uncoded-regression-equation-in-uncoded-units")
})

test_that("35.5 Data example 1 (factorial, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-1-factorial-uncoded-model-summary")
})

### Data example 2 ####

#### Coded, factorial design ####
options <- doeOptions("factorial", response = c("Distance"), discrete = c("Ball"), continuous = c("Angle", "Vertical"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("36.1 Data example 2 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-coded-anova")
})

test_that("36.2 Data example 2 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-coded-coded-coefficients")
})

test_that("36.3 Data example 2 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]]
  # The exact BC coefficient is 4.1875. Both adjacent renderings occur at this display tie.
  table[["data"]][[1]][["formula"]] <- sub(" + 4.187 BC + ", " + 4.188 BC + ",
                                           table[["data"]][[1]][["formula"]], fixed = TRUE)
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-coded-regression-equation-in-coded-units")
})

test_that("36.4 Data example 2 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-coded-model-summary")
})

#### Uncoded, factorial design ####
options <- doeOptions("factorial", response = c("Distance"), discrete = c("Ball"), continuous = c("Angle", "Vertical"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("37.1 Data example 2 (factorial, uncoded) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-uncoded-anova")
})

test_that("37.2 Data example 2 (factorial, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-uncoded-uncoded-coefficients")
})

test_that("37.3 Data example 2 (factorial, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-uncoded-discrete-predictor-levels")
})

test_that("37.4 Data example 2 (factorial, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]]
  # The exact A1 coefficient is -1.5625. Both adjacent renderings occur at this display tie.
  table[["data"]][[1]][["formula"]] <- sub(" \u2013 1.563 A1 + ", " \u2013 1.562 A1 + ",
                                           table[["data"]][[1]][["formula"]], fixed = TRUE)
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-uncoded-regression-equation-in-uncoded-units")
})

test_that("37.5 Data example 2 (factorial, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-2-factorial-uncoded-model-summary")
})


### Data example 3 ####

#### Coded, factorial design ####
options <- doeOptions("factorial", response = c("Syruploss"), continuous = c("Nozzle", "Speed", "Pressure"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Nozzle"),
  list(components = "Speed"),
  list(components = "Pressure"),
  list(components = c("Nozzle", "Speed")),
  list(components = c("Nozzle", "Pressure")),
  list(components = c("Speed", "Pressure"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("38.1 Data example 3 (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-factorial-coded-anova")
})

test_that("38.2 Data example 3 (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-factorial-coded-coded-coefficients")
})

test_that("38.3 Data example 3 (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-factorial-coded-regression-equation-in-coded-units")
})

test_that("38.4 Data example 3 (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-factorial-coded-model-summary")
})

#### Coded, Response Surface design ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("39.1 Data example 3 (response surface, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-coded-coded-coefficients")
})

test_that("39.2 Data example 3 (response surface, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  # exact comparison: expect_equal_tables() skips cells with non-ASCII characters such as the minus sign "\u2013"
  expect_identical(table[[1]][["formula"]],
                   "Syruploss = 6.444 + 6.25 B + 3.333 C + 70.583 B^2 \u2013 75.667 C^2 + 5.556 A1 \u2013 4.889 A2")
})

test_that("39.3 Data example 3 (response surface, coded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-coded-model-summary")
})

test_that("39.4 Data example 3 (response surface, coded) - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-coded-anova")
})

test_that("39.5 Data example 3 (response surface, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-coded-discrete-predictor-levels")
})



#### Uncoded, Response Surface design ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("40.1 Data example 3 (response surface, uncoded) - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-uncoded-uncoded-coefficients")
})

test_that("40.2 Data example 3 (response surface, uncoded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-uncoded-discrete-predictor-levels")
})

test_that("40.3 Data example 3 (response surface, uncoded) - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-uncoded-regression-equation-in-uncoded-units")
})

test_that("40.4 Data example 3 (response surface, uncoded) - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "data-example-3-response-surface-uncoded-model-summary")
})


# Uncoded Residual Df = 0 handling ####
# The ANOVA used to treat the continuous predictors as factors in uncoded units, so the center point made it saturated.
# It now uses the predictors in coded units, like the coded analysis.

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/oneCenterPointFactorial.csv", options)

test_that("41.1 Saturated design handling - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-handling-anova")
})

test_that("41.2 Saturated design handling - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-handling-uncoded-coefficients")
})

test_that("41.3 Saturated design handling - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-handling-regression-equation-in-uncoded-units")
})

test_that("41.4 Saturated design handling - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-handling-model-summary")
})

# Uncoded aliased terms handling ####
# With the continuous predictors as factors, the ANOVA used to drop all terms but A here (jasp-stats/INTERNAL-jasp#3377).
# It now uses the predictors in coded units, so its p-values for these 1-df terms equal those of the coefficients.

options <- doeOptions("factorial", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$histogramBinWidthType <- "doane"
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("B", "C")),
  list(components = c("A", "C")),
  list(components = c("A", "B", "C"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/twoCenterPointFactorial.csv", options)

test_that("42.1 Aliased terms handling - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "aliased-terms-handling-anova")
})

test_that("42.2 Aliased terms handling - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "aliased-terms-handling-uncoded-coefficients")
})

test_that("42.3 Aliased terms handling - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "aliased-terms-handling-regression-equation-in-uncoded-units")
})

test_that("42.4 Aliased terms handling - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "aliased-terms-handling-model-summary")
})

# Response Optimizer ####

## Factorial design, basic example ####
options <- doeOptions("factorial",
                      response = c("Strength"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("43.1 Response Optimizer Factorial Basic Test - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-anova")
})

test_that("43.2 Response Optimizer Factorial Basic Test - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-uncoded-coefficients")
})

test_that("43.3 Response Optimizer Factorial Basic Test - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-discrete-predictor-levels")
})

test_that("43.4 Response Optimizer Factorial Basic Test - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-regression-equation-in-uncoded-units")
})

test_that("43.5 Response Optimizer Factorial Basic Test - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-model-summary")
})

test_that("43.6 Response Optimizer Factorial Basic Test - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot43")
})

test_that("43.7 Response Optimizer Factorial Basic Test - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-optimization-plot-summary")
})

test_that("43.8 Response Optimizer Factorial Basic Test - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-response-optimizer-settings")
})

test_that("43.9 Response Optimizer Factorial Basic Test - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-basic-test-response-optimizer-solution")
})

## Factorial design, multiple discrete levels example ####
options <- doeOptions("factorial", response = c("Result"), discrete = c("A", "B"), continuous = c("C"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "A"),
  list(components = "B"),
  list(components = "C"),
  list(components = c("A", "B")),
  list(components = c("A", "C")),
  list(components = c("C", "B"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Result"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/3level3facFullMixed.csv", options)

test_that("44.1 Response Optimizer Factorial Multiple Discrete Levels - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 # continuous C (3 levels) has 1 df, as in coded units
                                 list(89.091802062636, 1158.19342681427, 13, 0.750858448131374, 0.693532671525834,
                                      "Model", 56.0321731781358, 280.160865890679, 5, 0.472234589759275,
                                      0.790524002337208, "<unicode> Linear terms", 132.136684132621, 264.273368265242, 2,
                                      1.1136372067016, 0.357756602072616, "<unicode> <unicode> A", 5.81490099225334, 11.6298019845067,
                                      2, 0.0490075117350449, 0.952349027172044, "<unicode> <unicode> B", 4.2576956409298,
                                      4.2576956409298, 1, 0.035883511923091, 0.852681849700622, "<unicode> <unicode> C",
                                      109.754070115449, 878.032560923589, 8, 0.924998359613937, 0.527213439001029,
                                      "<unicode> Interaction terms", 61.064862061605, 244.25944824642, 4, 0.514649681580103,
                                      0.726389230000811, "<unicode> <unicode> A<unicode><unicode><unicode>B", 167.514032466005, 335.028064932009, 2,
                                      1.41179461572933, 0.278707905220284, "<unicode> <unicode> A<unicode><unicode><unicode>C", 149.37252387258, 298.74504774516,
                                      2, 1.25889945956621, 0.316399661607651, "<unicode> <unicode> B<unicode><unicode><unicode>C", 118.653259192002,
                                      1542.49236949602, 13, "", "", "Error",
                                      "", 2700.68579631029, 26, "", "",
                                      "Total"))
})

test_that("44.2 Response Optimizer Factorial Multiple Discrete Levels Uncoded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-discrete-levels-uncoded-coefficients")
})

test_that("44.3 Response Optimizer Factorial Multiple Discrete Levels Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-discrete-levels-discrete-predictor-levels")
})

test_that("44.4 Response Optimizer Factorial Multiple Discrete Levels Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-regression-equation-in-uncoded-units")
})

test_that("44.5 Response Optimizer Factorial Multiple Discrete Levels Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-discrete-levels-model-summary")
})

test_that("44.6 Response Optimizer Factorial Multiple Discrete Levels Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot44")
})

test_that("44.7 Response Optimizer Factorial Multiple Discrete Levels Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-discrete-levels-optimization-plot-summary")
})

test_that("44.8 Response Optimizer Factorial Multiple Discrete Levels Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-levels-response-optimizer-settings")
})

test_that("44.9 Response Optimizer Factorial Multiple Discrete Levels Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multiple-levels-response-optimizer-solution")
})

## Factorial design, multivariate outcome ####
options <- doeOptions("factorial",
                      response = c("Strength", "Density"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Density"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("45.1 Response Optimizer Factorial Multivariate Outcome - ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-anova")
})

test_that("45.2 Response Optimizer Factorial Multivariate Outcome - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-uncoded-coefficients")
})

test_that("45.3 Response Optimizer Factorial Multivariate Outcome - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-discrete-predictor-levels")
})

test_that("45.4 Response Optimizer Factorial Multivariate Outcome - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-regression-equation-in-uncoded-units")
})

test_that("45.5 Response Optimizer Factorial Multivariate Outcome - Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-model-summary")
})

test_that("45.6 Response Optimizer Factorial Multivariate Outcome - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-anova-2")
})

test_that("45.7 Response Optimizer Factorial Multivariate Outcome - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-uncoded-coefficients-2")
})

test_that("45.8 Response Optimizer Factorial Multivariate Outcome - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-discrete-predictor-levels-2")
})

test_that("45.9 Response Optimizer Factorial Multivariate Outcome - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-regression-equation-in-uncoded-units-2")
})

test_that("45.10 Response Optimizer Factorial Multivariate Outcome - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-model-summary-2")
})

test_that("45.11 Response Optimizer Factorial Multivariate Outcome - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot45")
})

test_that("45.12 Response Optimizer Factorial Multivariate Outcome - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-optimization-plot-summary")
})

test_that("45.13 Response Optimizer Factorial Multivariate Outcome - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-multivariate-outcome-response-optimizer-settings")
})

test_that("45.14 Response Optimizer Factorial Multivariate Outcome - Response Optimizer Solution table results match", {
  expectOptimizerSolutionSnapshot(results, "response-optimizer-factorial-multivariate-outcome-response-optimizer-solution")
})


## Factorial design, Manual Input Parameters ####
options <- doeOptions("factorial",
                      response = c("Strength"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  )
)
options$optimizationPlotCustomParameters <- TRUE
options$optimizationPlotCustomParameterValues <- list(
  list(value = 100, variable = c("InjPress")),
    list(value = 90, variable = c("InjTemp")),
    list(value = "Formula1", variable = c("Material"))
  )
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("46.1 Response Optimizer Factorial Manual Input - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-anova")
})

test_that("46.2 Response Optimizer Factorial Manual Input - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-uncoded-coefficients")
})

test_that("46.3 Response Optimizer Factorial Manual Input - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-discrete-predictor-levels")
})

test_that("46.4 Response Optimizer Factorial Manual Input - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-regression-equation-in-uncoded-units")
})

test_that("46.5 Response Optimizer Factorial Manual Input - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-model-summary")
})

test_that("46.6 Response Optimizer Factorial Manual Input - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot46")
})

test_that("46.7 Response Optimizer Factorial Manual Input - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-optimization-plot-summary")
})

test_that("46.8 Response Optimizer Factorial Manual Input - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-response-optimizer-settings")
})

test_that("46.9 Response Optimizer Factorial Manual Input - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-manual-input-response-optimizer-solution")
})

## Factorial design, changing all options ####
options <- doeOptions("factorial",
                      response = c("Strength", "Density"),
                      discrete = c("Material"),
                      continuous = c("InjPress", "InjTemp"))
options$codeFactors <- FALSE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$responseOptimizerManualBounds <- TRUE
options$responseOptimizerManualTarget <- TRUE
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "maximize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 18,
    responseOptimizerTarget = 37,
    responseOptimizerUpperBound = 37,
    responseOptimizerWeight = 1.0,
    variable = "Strength"
  ),
  list(
    responseOptimizerGoal = "target",
    responseOptimizerImportance = 3,
    responseOptimizerLowerBound = 0.4,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.5,
    responseOptimizerWeight = 0.8,
    variable = "Density"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("47.1 Response Optimizer Factorial Changing All Options - ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-anova")
})

test_that("47.2 Response Optimizer Factorial Changing All Options - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-uncoded-coefficients")
})

test_that("47.3 Response Optimizer Factorial Changing All Options - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-discrete-predictor-levels")
})

test_that("47.4 Response Optimizer Factorial Changing All Options - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-regression-equation-in-uncoded-units")
})

test_that("47.5 Response Optimizer Factorial Changing All Options - Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-model-summary")
})

test_that("47.6 Response Optimizer Factorial Changing All Options - ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-anova-2")
})

test_that("47.7 Response Optimizer Factorial Changing All Options - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-uncoded-coefficients-2")
})

test_that("47.8 Response Optimizer Factorial Changing All Options - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-discrete-predictor-levels-2")
})

test_that("47.9 Response Optimizer Factorial Changing All Options - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-regression-equation-in-uncoded-units-2")
})

test_that("47.10 Response Optimizer Factorial Changing All Options - Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-model-summary-2")
})

test_that("47.11 Response Optimizer Factorial Changing All Options - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot47")
})

test_that("47.12 Response Optimizer Factorial Changing All Options - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-optimization-plot-summary")
})

test_that("47.13 Response Optimizer Factorial Changing All Options - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-response-optimizer-settings")
})

test_that("47.14 Response Optimizer Factorial Changing All Options - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-factorial-changing-all-options-response-optimizer-solution")
})

## Response Surface design, basic example, no squared terms ####
options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 6), digits = 6))
options <- doeOptions("responseSurface",
                      response = c("Syruploss"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndInteractions"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("48.1 Response Optimizer Response Surface No Squares - ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-anova")
})

test_that("48.2 Response Optimizer Response Surface No Squares - Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-uncoded-coefficients")
})

test_that("48.3 Response Optimizer Response Surface No Squares - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-discrete-predictor-levels")
})

test_that("48.4 Response Optimizer Response Surface No Squares - Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]]
  # The exact BA1 coefficient is -0.1375, on the boundary of these two displays.
  table[["data"]][[1]][["formula"]] <- sub(" \u2013 0.138 BA1 \u2013 ", " \u2013 0.137 BA1 \u2013 ",
                                            table[["data"]][[1]][["formula"]], fixed = TRUE)
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-regression-equation-in-uncoded-units")
})

test_that("48.5 Response Optimizer Response Surface No Squares - Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-model-summary")
})

test_that("48.6 Response Optimizer Response Surface No Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot48")
})

test_that("48.7 Response Optimizer Response Surface No Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-optimization-plot-summary")
})

test_that("48.8 Response Optimizer Response Surface No Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-response-optimizer-settings")
})

test_that("48.9 Response Optimizer Response Surface No Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-response-optimizer-solution")
})

options("jaspRoundToPrecision" = NULL) # reset default

## Response Surface design, basic example, squared terms ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("49.1 Response Optimizer Response Surface With Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot49")
})

test_that("49.2 Response Optimizer Response Surface With Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-with-squares-optimization-plot-summary")
})

test_that("49.3 Response Optimizer Response Surface With Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-with-squares-response-optimizer-settings")
})

test_that("49.4 Response Optimizer Response Surface With Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-with-squares-response-optimizer-solution")
})


## Response Surface design, multivariate example, no squared terms ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss", "Cost"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndInteractions"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("50.1 Response Optimizer Response Surface Multivariate No Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot50")
})

test_that("50.2 Response Optimizer Response Surface Multivariate No Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-optimization-plot-summary-2")
})

test_that("50.3 Response Optimizer Response Surface Multivariate No Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-response-optimizer-settings-2")
})

test_that("50.4 Response Optimizer Response Surface Multivariate No Squares - Response Optimizer Solution table results match", {
  table <- results[["results"]][["tableRoSolution"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-no-squares-response-optimizer-solution-2")
})



## Response Surface design, multivariate example, with squared terms ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss", "Cost"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("51.1 Response Optimizer Response Surface Multivariate With Squares - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot51")
})

test_that("51.2 Response Optimizer Response Surface Multivariate With Squares - Optimization Plot Summary table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-with-squares-optimization-plot-summary-2")
})

test_that("51.3 Response Optimizer Response Surface Multivariate With Squares - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-with-squares-response-optimizer-settings-2")
})

test_that("51.4 Response Optimizer Response Surface Multivariate With Squares - Response Optimizer Solution table results match", {
  expectOptimizerSolutionSnapshot(results, "response-optimizer-response-surface-with-squares-response-optimizer-solution-2")
})


## Response Surface design, manual input parameters ####
options <- doeOptions("responseSurface",
                      response = c("Syruploss", "Cost"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = 0.5,
    responseOptimizerUpperBound = 1.0,
    responseOptimizerWeight = 1.0,
    variable = "Cost"
  )
)
options$optimizationPlotCustomParameters <- TRUE
options$optimizationPlotCustomParameterValues <- list(
  list(value = 100, variable = c("Speed")),
  list(value = 15, variable = c("Pressure")),
  list(value = "2", variable = c("Nozzle"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("52.1 Response Optimizer Response Surface Manual Input Parameters - Summary Plot matches", {
  plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "summary-plot52")
})

test_that("52.2 Response Optimizer Response Surface Manual Input Parameters - Optimization Plot Summary (Manual Predictor Values) table results match", {
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-manual-plot-summary-manual-predictor-values")
})

test_that("52.3 Response Optimizer Response Surface Manual Input Parameters - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-input-parameters-response-optimizer-settings")
})

test_that("52.4 Response Optimizer Response Surface Manual Input Parameters - Response Optimizer Solution table results match", {
  expectOptimizerSolutionSnapshot(results, "response-optimizer-response-surface-input-parameters-response-optimizer-solution")
})

## Response Surface design, changing all options ####
options("jaspRoundToPrecision" = function(x) signif(round(x, digits = 6), digits = 6))
options <- doeOptions("responseSurface",
                      response = c("Syruploss", "Cost"),
                      discrete = c("Nozzle"),
                      continuous = c("Speed", "Pressure"))
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linearAndSquared"
options$responseOptimizerManualBounds <- TRUE
options$responseOptimizerManualTarget <- TRUE
options$responsesResponseOptimizer <- list(
  list(
    responseOptimizerGoal = "minimize",
    responseOptimizerImportance = 1.0,
    responseOptimizerLowerBound = 0.0,
    responseOptimizerTarget = -67,
    responseOptimizerUpperBound = 50,
    responseOptimizerWeight = 1.0,
    variable = "Syruploss"
  ),
  list(
    responseOptimizerGoal = "target",
    responseOptimizerImportance = 3,
    responseOptimizerLowerBound = 50,
    responseOptimizerTarget = 100,
    responseOptimizerUpperBound = 150,
    responseOptimizerWeight = 2,
    variable = "Cost"
  )
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExample3.csv", options)

if (jaspTools:::getOS() == "windows") { # randomly fails on linux and mac
  test_that("53.1 Response Optimizer Response Surface Change All Options - Summary Plot matches", {
    plotName <- results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "summary-plot53")
  })
}

test_that("53.2 Response Optimizer Response Surface Change All Options - Optimization Plot Summary table results match", {
  # the location of the optimum is only determined to about 3 digits (Speed 126.884 to 126.895), the desirability to 6
  row <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(row[["Cost fit"]], 100, tolerance = 1e-3)
  expect_identical(as.character(row[["Nozzle"]]), "2")
  expect_equal(row[["Pressure"]], 19.219, tolerance = 1e-3)
  expect_equal(row[["Speed"]], 126.89, tolerance = 1e-3)
  expect_equal(row[["Syruploss fit"]], -38.968, tolerance = 1e-3)
  expect_equal(row[["desi"]], 0.933817, tolerance = 1e-5)
})

test_that("53.3 Response Optimizer Response Surface Change All Options - Response Optimizer Settings table results match", {
  table <- results[["results"]][["tableRoSettings"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-response-surface-all-options-response-optimizer-settings")
})

test_that("53.4 Response Optimizer Response Surface Change All Options - Response Optimizer Solution table results match", {
  row <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  expect_equal(row[["Cost_fit"]], 100, tolerance = 1e-3)
  expect_identical(as.character(row[["Nozzle"]]), "2")
  expect_equal(row[["Pressure"]], 19.219, tolerance = 1e-3)
  expect_equal(row[["Speed"]], 126.89, tolerance = 1e-3)
  expect_equal(row[["Syruploss_fit"]], -38.968, tolerance = 1e-3)
  expect_equal(row[["desi"]], 0.933817, tolerance = 1e-5)
})

test_that("Stepwise marginality works without explicit data and preserves keep", {
  set.seed(1)
  model <- local({
    A <- runif(40, -1, 1)
    B <- runif(40, -1, 1)
    y <- 2 * A^2 + 0.5 * B + rnorm(40, sd = 0.3)

    stats::lm(y ~ I(A^2) + B)
  })
  model$keep <- list(aic = 1)

  out   <- jaspQualityControl:::.enforceSquaredTermMarginality(model)
  terms <- attr(stats::terms(out[["model"]]), "term.labels")

  expect_equal(out[["forcedMainEffects"]], "A")
  expect_true("A" %in% terms)
  expect_identical(out[["model"]][["keep"]], model[["keep"]])
})

test_that("Stepwise marginality leaves compliant models untouched", {
  set.seed(1)
  d <- data.frame(A = runif(40, -1, 1))
  d$y <- d$A + 2 * d$A^2 + rnorm(40, sd = 0.3)

  model <- stats::lm(y ~ A + I(A^2), data = d)
  out   <- jaspQualityControl:::.enforceSquaredTermMarginality(model)

  expect_length(out[["forcedMainEffects"]], 0)
  expect_identical(stats::coef(out[["model"]]), stats::coef(model))
})

## ANOVA group rows and Model row against independent references ####

# car::Anova table in the format used by doeAnalysis before the header rows are added
.doeTestCarAnova <- function(fit, type) {
  tab <- car::Anova(fit, type = type)
  if (type == 3)
    tab <- tab[-1, ]
  tab[["Mean Sq"]] <- tab[["Sum Sq"]] / tab[["Df"]]
  tab[c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")]
}

.doeTestRow <- function(anovaTable, label) {
  anovaTable[trimws(gsub(" ", " ", rownames(anovaTable))) == label, ]
}

# unbalanced 2^3 factorial (runs dropped) with a covariate
.doeTestUnbalancedFit <- local({
  set.seed(1)
  d <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1), rep = 1:3)
  d <- d[-c(2, 7, 13, 20), ]
  d$X <- rnorm(nrow(d))
  d$y <- 5 + d$A + 0.5 * d$B - 0.3 * d$C + 0.8 * d$A * d$B + 0.4 * d$X + rnorm(nrow(d))
  stats::lm(y ~ A + B + C + A:B + A:C + X, data = d)
})

test_that("ANOVA group SS for single terms match car::Anova type II and III", {
  fit <- .doeTestUnbalancedFit
  for (type in 2:3) {
    tab <- .doeTestCarAnova(fit, type)
    for (i in seq_len(nrow(tab) - 1)) {
      group <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab, i, fit, paste0("type", type))
      expect_equal(group[["ss"]], tab[["Sum Sq"]][i], tolerance = 1e-10, info = paste(type, rownames(tab)[i]))
      expect_equal(group[["df"]], tab[["Df"]][i], info = paste(type, rownames(tab)[i]))
    }
  }
})

test_that("ANOVA linear and interaction group rows match joint tests for type II and III", {
  fit  <- .doeTestUnbalancedFit
  d    <- stats::model.frame(fit)
  rows <- list(linear = c("A", "B", "C"), interaction = c("A:B", "A:C"))

  # type III: joint Wald test of all coefficients in the group
  tab3 <- .doeTestCarAnova(fit, 3)
  for (group in rows) {
    reference <- car::linearHypothesis(fit, paste(group, "= 0"))
    out       <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab3, match(group, rownames(tab3)), fit, "type3")
    expect_equal(out[["ss"]], reference[["Sum of Sq"]][2], tolerance = 1e-10)
    expect_equal(out[["df"]], length(group))
  }

  # type II: linear terms are adjusted for X only (interactions contain them); interactions for all other terms
  tab2      <- .doeTestCarAnova(fit, 2)
  linearRef <- stats::anova(stats::lm(y ~ X, data = d), stats::lm(y ~ A + B + C + X, data = d))
  interRef  <- stats::anova(stats::lm(y ~ A + B + C + X, data = d), fit)
  linear    <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab2, match(rows$linear, rownames(tab2)), fit, "type2")
  inter     <- jaspQualityControl:::.doeAnovaGroupSumOfSquares(tab2, match(rows$interaction, rownames(tab2)), fit, "type2")
  expect_equal(linear[["ss"]], linearRef[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(inter[["ss"]], interRef[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(c(linear[["df"]], inter[["df"]]), c(3, 2))
})

test_that("ANOVA Model and Total rows match the overall regression test for all SS types", {
  fit   <- .doeTestUnbalancedFit
  fstat <- summary(fit)$fstatistic
  y     <- stats::model.response(stats::model.frame(fit))
  for (type in 1:3) {
    tab <- if (type == 1) {
      a <- stats::anova(fit)
      a[["Mean Sq"]] <- a[["Sum Sq"]] / a[["Df"]]
      a[c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")]
    } else {
      .doeTestCarAnova(fit, type)
    }
    out   <- jaspQualityControl:::.addModelHeaderTerms(tab, fit, paste0("type", type), "X")
    model <- .doeTestRow(out, "Model")
    total <- .doeTestRow(out, "Total")
    expect_equal(model[["Df"]], unname(fstat["numdf"]))
    expect_equal(model[["F value"]], unname(fstat["value"]), tolerance = 1e-10)
    expect_equal(total[["Sum Sq"]], sum((y - mean(y))^2), tolerance = 1e-10)
    expect_equal(total[["Df"]], length(y) - 1)
  }
})

test_that("ANOVA Model and group df follow the fit rank when coding aliases terms", {
  # coded squares of A and B coincide, so one squared term is aliased although the uncoded terms are not
  set.seed(1)
  d    <- data.frame(A = rep(0:4, 3), B = rep(c(8, 11, 10, 11, 12), 3), C = rnorm(15))
  d$y  <- 3 + d$C + d$A^2 + rnorm(15)
  d$Ac <- (d$A - 2) / 2
  d$Bc <- (d$B - 10) / 2
  fit  <- stats::lm(y ~ C + I(Ac^2) + I(Bc^2), data = d)

  # type II only: car::Anova refuses type III for aliased fits
  out     <- jaspQualityControl:::.addModelHeaderTerms(.doeTestCarAnova(fit, 2), fit, "type2", "")
  model   <- .doeTestRow(out, "Model")
  squared <- .doeTestRow(out, "Squared terms")
  expect_equal(model[["Df"]], fit$rank - 1)
  expect_equal(model[["F value"]], unname(summary(fit)$fstatistic["value"]), tolerance = 1e-10)
  expect_equal(squared[["Df"]], 1)
  expect_equal(squared[["Sum Sq"]], stats::anova(stats::lm(y ~ C, data = d), fit)[["Sum of Sq"]][2], tolerance = 1e-10)
  expect_equal(.doeTestRow(out, "Total")[["Df"]], nrow(d) - 1)
})

options("jaspRoundToPrecision" = NULL) # reset default

## Response optimizer bounds and targets ####

.doeTestOptimizerRow <- function(goal, lowerBound = 0, target = 0.5, upperBound = 1) {
  data.frame(
    variable                    = "y",
    responseOptimizerGoal       = goal,
    responseOptimizerTarget     = target,
    responseOptimizerLowerBound = lowerBound,
    responseOptimizerUpperBound = upperBound,
    responseOptimizerWeight     = 1,
    responseOptimizerImportance = 1
  )
}

.doeTestResolve <- function(dataset, roOptionsDf, manualBounds, manualTarget) {
  jaspQualityControl:::.doeResolveOptimizerSettings(roOptionsDf, dataset, manualBounds, manualTarget)
}

.doeTestDesirability <- function(values, roOptionsDf) {
  vapply(values, function(v) jaspQualityControl:::.calculateDesirability(c(y = v), roOptionsDf), numeric(1))
}

test_that("Optimizer target defaults to observed max/min, also with manual bounds", {
  # nothing manual: linear between observed min and max
  ro <- .doeTestResolve(data.frame(y = c(0, 10)), .doeTestOptimizerRow("maximize"), FALSE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 5, 9), ro), c(0.3, 0.5, 0.9))

  # maximize, manual lower bound: the disabled Upper field (default 1) must not become the target
  ro <- .doeTestResolve(data.frame(y = c(0, 10)), .doeTestOptimizerRow("maximize", lowerBound = 2), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(1, 3, 5, 9, 10), ro), c(0, 0.125, 0.375, 0.875, 1))

  # minimize, manual upper bound: the disabled Lower field (default 0) must not become the target
  ro <- .doeTestResolve(data.frame(y = c(3, 13)), .doeTestOptimizerRow("minimize", upperBound = 12), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 5, 8, 12), ro), c(1, 7 / 9, 4 / 9, 0))
})

test_that("Optimizer desirability is defined when a bound equals the target", {
  y <- data.frame(y = c(0, 10))
  # maximize, lower bound = observed max (= default target): step at 10, no 0/0
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(9, 10, 11), ro), c(0, 1, 1))
  # minimize, upper bound = target
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("minimize", target = 4, upperBound = 4), TRUE, TRUE)
  expect_equal(.doeTestDesirability(c(3, 4, 5), ro), c(1, 1, 0))
  # target goal, one-sided: target = lower bound
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 0, target = 0, upperBound = 5), TRUE, FALSE)
  expect_equal(.doeTestDesirability(c(0, 2, 5, 6), ro), c(1, 0.6, 0, 0))
  # constant response, nothing manual
  ro <- .doeTestResolve(data.frame(y = c(4, 4)), .doeTestOptimizerRow("maximize"), FALSE, FALSE)
  expect_equal(.doeTestDesirability(c(3, 4, 5), ro), c(0, 1, 1))
})

test_that("Optimizer settings without a defined desirability give errors, a target outside the data range a footnote", {
  y <- data.frame(y = c(0, 10))
  errors <- function(ro, manualBounds) jaspQualityControl:::.doeOptimizerSettingsErrors(ro, manualBounds)
  notes  <- function(ro, manualBounds) jaspQualityControl:::.doeOptimizerTargetOutsideRangeNotes(ro, manualBounds)

  # maximize, manual lower bound above the observed max (default target)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 12), TRUE, FALSE), TRUE), 1)
  # minimize, manual target above the observed max (bounds from data)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("minimize", target = 11), FALSE, TRUE), FALSE), 1)
  # target goal: lower above upper, and target outside manual bounds
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 6, target = 7, upperBound = 5), TRUE, FALSE), TRUE), 1)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 0, target = 7, upperBound = 5), TRUE, FALSE), TRUE), 1)
  # equality is allowed
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10), TRUE, FALSE), TRUE), 0)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("minimize", upperBound = 0), TRUE, FALSE), TRUE), 0)
  expect_length(errors(.doeTestResolve(y, .doeTestOptimizerRow("target", lowerBound = 5, target = 5, upperBound = 5), TRUE, FALSE), TRUE), 0)
  # close values stay distinguishable in the message
  expect_match(errors(.doeTestResolve(y, .doeTestOptimizerRow("maximize", lowerBound = 10.004), TRUE, FALSE), TRUE), "(10.004)", fixed = TRUE)

  # target goal outside bounds from the data: no error, a footnote, and the optimizer moves towards the target
  ro <- .doeTestResolve(y, .doeTestOptimizerRow("target", target = 15), FALSE, FALSE)
  expect_length(errors(ro, FALSE), 0)
  expect_length(notes(ro, FALSE), 1)
  expect_equal(.doeTestDesirability(c(5, 10, 11), ro), c(1 / 3, 2 / 3, 0))
  expect_length(notes(.doeTestResolve(y, .doeTestOptimizerRow("target", target = 5), FALSE, FALSE), FALSE), 0)
})

test_that("Response optimizer shows an error for a lower bound above the target", {
  options <- doeOptions("factorial",
                        response = c("Strength"),
                        discrete = c("Material"),
                        continuous = c("InjPress", "InjTemp"))
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(
    list(components = "Material"),
    list(components = "InjTemp"),
    list(components = "InjPress")
  )
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 100,
      responseOptimizerTarget     = 0.5,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- FALSE
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)

  expect_identical(results[["status"]], "complete")
  settings <- results[["results"]][["tableRoSettings"]]
  expect_identical(settings[["status"]], "error")
  expect_match(settings[["error"]][["errorMessage"]], "lower bound")
  expect_null(results[["results"]][["tableRoSolution"]])
  expect_null(results[["results"]][["plotRo"]])
})

.doeTestOptimizerSolution <- function(lowerBound, target) {
  options <- doeOptions("factorial",
                        response = c("Strength"),
                        discrete = c("Material"),
                        continuous = c("InjPress", "InjTemp"))
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(
    list(components = "Material"),
    list(components = "InjTemp"),
    list(components = "InjPress")
  )
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = lowerBound,
      responseOptimizerTarget     = target,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- FALSE
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)
  results[["results"]][["tableRoSolution"]]
}

test_that("Response optimizer leaves a flat desirability region around the first run", {
  # the first run predicts 21.5, far below the lower bound; a single start there stalled at desirability 0
  table <- .doeTestOptimizerSolution(lowerBound = 36.8, target = 37.8)
  jaspTools::expect_snapshot_table(table, "response-optimizer-leaves-a-flat-desirability-region-around-the-first-run")
  notes <- vapply(table[["footnotes"]], function(note) note[["text"]], character(1))
  expect_false(any(grepl("No acceptable setting was found|optimization runs failed", notes)))
})

test_that("Response optimizer flags a solution with desirability 0", {
  table <- .doeTestOptimizerSolution(lowerBound = 50, target = 60)
  jaspTools::expect_snapshot_table(table, "response-optimizer-flags-a-solution-with-desirability-0")
  notes <- vapply(table[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("No acceptable setting was found", notes, fixed = TRUE)))
})

.doeTestOptimizerOneDesign <- function(continuous, discrete, goal, target = 0.5, custom = NULL) {
  options <- doeOptions("factorial", response = "Strength")
  if (length(continuous)) options <- doeSet(options, continuous = continuous)
  if (length(discrete)) options <- doeSet(options, discrete = discrete)
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- lapply(c(continuous, discrete), function(v) list(components = v))
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = goal,
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = target,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  options$optimizationIntervals <- TRUE
  if (!is.null(custom)) {
    options$optimizationPlotCustomParameters <- TRUE
    options$optimizationPlotCustomParameterValues <- custom
  }
  set.seed(123)
  doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)
}

test_that("Response optimizer works with a single continuous predictor", {
  results <- .doeTestOptimizerOneDesign("InjPress", character(0), "maximize")
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_snapshot_table(results[["results"]][["tableRoSolution"]], "response-optimizer-works-with-a-single-continuous-predictor-table-ro-solution")
  jaspTools::expect_snapshot_table(results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]], "response-optimizer-works-with-a-single-continuous-predictor-plot-ro")
  expect_length(results[["results"]][["tableRoPrediction"]][["data"]], 1)

  results <- .doeTestOptimizerOneDesign("InjPress", character(0), "maximize", custom = list(list(value = 100, variable = "InjPress")))
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_snapshot_table(results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]], "response-optimizer-works-with-a-single-continuous-predictor-plot-ro-2")
})

test_that("Response optimizer works with a single discrete predictor", {
  results <- .doeTestOptimizerOneDesign(character(0), "Material", "minimize")
  expect_identical(results[["status"]], "complete")
  jaspTools::expect_snapshot_table(results[["results"]][["tableRoSolution"]], "response-optimizer-works-with-a-single-discrete-predictor")
  expect_length(results[["results"]][["tableRoPrediction"]][["data"]], 1)
})

test_that("Response optimizer settings footnote does not call an entered target estimated", {
  results <- .doeTestOptimizerOneDesign(c("InjPress", "InjTemp"), "Material", "target", target = 30)
  footnotes <- vapply(results[["results"]][["tableRoSettings"]][["footnotes"]], function(f) f[["text"]], character(1))
  expect_identical(footnotes, "The lower and upper bounds are estimated from data.")
})

test_that("Response optimizer error names data-derived values only when some are", {
  options <- doeOptions("factorial",
                        response = "Strength",
                        discrete = "Material",
                        continuous = c("InjPress", "InjTemp"))
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(list(components = "Material"), list(components = "InjTemp"), list(components = "InjPress"))
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- FALSE
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "target",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = 7,
      responseOptimizerUpperBound = 5,
      responseOptimizerWeight     = 1.0,
      variable                    = "Strength"
    )
  )
  # goal target with manual bounds: every value is entered
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)
  expect_identical(results[["results"]][["tableRoSettings"]][["error"]][["errorMessage"]],
                   "Strength: the target (7) is outside the bounds (0 to 5).")

  # maximize: the target comes from the data
  options$responsesResponseOptimizer[[1]]$responseOptimizerGoal       <- "maximize"
  options$responsesResponseOptimizer[[1]]$responseOptimizerLowerBound <- 100
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/doe_realDataExample1.csv", options)
  expect_match(results[["results"]][["tableRoSettings"]][["error"]][["errorMessage"]], "not set manually are the observed", fixed = TRUE)
})

test_that("Response optimizer optimum on the design boundary is not flagged as extrapolation", {
  # L-BFGS-B returned A = 1 + 2e-16 here, which the plot summary reported as outside the design space
  options <- doeOptions("factorial", response = "Result", continuous = "A", covariates = "Covariate")
  options$codeFactors <- FALSE
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- list(list(components = "A"))
  options$responsesResponseOptimizer <- list(
    list(
      responseOptimizerGoal       = "maximize",
      responseOptimizerImportance = 1.0,
      responseOptimizerLowerBound = 0.0,
      responseOptimizerTarget     = 0.5,
      responseOptimizerUpperBound = 1.0,
      responseOptimizerWeight     = 1.0,
      variable                    = "Result"
    )
  )
  options$optimizationSolutionTable <- TRUE
  options$optimizationPlot <- TRUE
  set.seed(123)
  results <- doeRun("datasets/doeAnalysis/2level5facFullCovariate.csv", options)
  table <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]]
  jaspTools::expect_snapshot_table(table, "response-optimizer-optimum-on-the-boundary-is-not-flagged-as-extrapolation")
  expect_length(table[["footnotes"]], 0)
})

### Factorial plots ####

#### Data example 1 (factorial plots, two outcomes) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "factorialDesign"
options$dependentFactorial <- c("Density", "Strength")
options$fixedFactorsFactorial <- c("Material")
options$continuousFactorsFactorial <- c("InjPress", "InjTemp")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Material"),
  list(components = "InjTemp"),
  list(components = "InjPress"),
  list(components = c("Material", "InjTemp")),
  list(components = c("Material", "InjPress")),
  list(components = c("InjPress", "InjTemp"))
)
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample1.csv", options)

test_that("54.1 Data example 1 (factorial plots, two outcomes) - Density ANOVA table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.282635417212939, 1.69581250327764, 6, 29.2340255777469, 2.06537456883309e-05,
                                      "Model", 0.549142488647137, 1.64742746594141, 3, 56.7998367552183,
                                      3.59393889660403e-06, "<unicode> Linear terms", 0.669433085778748,
                                      0.669433085778748, 1, 69.2419377062769, 1.61404212637588e-05,
                                      "<unicode> <unicode> Material", 0.0216428384881839, 0.0216428384881839,
                                      1, 2.23859875799617, 0.168820796228592, "<unicode> <unicode> InjTemp",
                                      0.956351541674477, 0.956351541674477, 1, 98.9189738013817, 3.74374736566881e-06,
                                      "<unicode> <unicode> InjPress", 0.0161283457787417, 0.0483850373362251,
                                      3, 1.66821440027543, 0.242389251650904, "<unicode> Interaction terms",
                                      0.0438625219544171, 0.0438625219544171, 1, 4.53686272359078,
                                      0.0620223667487927, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.0018167435738568, 0.0018167435738568, 1, 0.187912500952855,
                                      0.674864178734996, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.0027057718079512, 0.0027057718079512, 1, 0.279867976282664,
                                      0.609585425025631, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      0.0096680293468746, 0.0870122641218714, 9, "", "", "Error",
                                      0.0011443711925881, 0.0011443711925881, 1, 0.106616911495015,
                                      0.752407691342653, "<unicode> Lack of fit", 0.0107334866161604,
                                      0.0858678929292833, 8, "", "", "<unicode> Pure error", "", 1.78282476739951,
                                      15, "", "", "Total"))
})

test_that("54.2 Data example 1 (factorial plots, two outcomes) - Density Coded Coefficients table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 1.03348149084375, "", 1.21507749788964e-11, 0.0245815344146712,
                                      "(Intercept)", 42.0430016047709, "", "A", -0.20454722648125,
                                      -0.4090944529625, 1.61404212637588e-05, 0.0245815344146712,
                                      "Material", -8.32117405816492, 1, "C", -0.03677876296875, -0.0735575259375,
                                      0.168820796228592, 0.0245815344146712, "InjTemp", -1.49619475938,
                                      1, "B", 0.24448306966875, 0.4889661393375, 3.74374736566881e-06,
                                      0.0245815344146712, "InjPress", 9.94580181792206, 1, "AC", 0.05235845320625,
                                      0.1047169064125, 0.0620223667487927, 0.0245815344146712, "Material<unicode>InjTemp",
                                      2.12999124965122, 1, "AB", -0.01065581875625, -0.0213116375125001,
                                      0.674864178734996, 0.0245815344146712, "Material<unicode>InjPress",
                                      -0.433488755278444, 1, "CB", 0.01300425845625, 0.0260085169125,
                                      0.609585425025631, 0.0245815344146712, "InjTemp<unicode>InjPress",
                                      0.52902549681718, 1))
})

test_that("54.3 Data example 1 (factorial plots, two outcomes) - Density Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Density = 1.03 <unicode> 0.2 A <unicode> 0.037 C + 0.24 B + 0.052 AC <unicode> 0.011 AB + 0.013 CB"
                                 ))
})

test_that("54.4 Data example 1 (factorial plots, two outcomes) - Density Model Summary table results match", {
  table <- results[["results"]][["Density"]][["collection"]][["Density_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.91865692980323, 0.845749437256495, 0.951194157881938, 0.0983261376586846
                                 ))
})

test_that("54.11 Data example 1 (factorial plots, two outcomes) - Strength ANOVA table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(61.4412169760555, 368.647301856333, 6, 6.02163462145317, 0.00885308674084683,
                                      "Model", 122.50830510662, 367.52491531986, 3, 12.0066022086292,
                                      0.00168927803159425, "<unicode> Linear terms", 181.151435260225,
                                      181.151435260225, 1, 17.7540063165417, 0.00226090333532432,
                                      "<unicode> <unicode> Material", 73.7250318293204, 73.7250318293204,
                                      1, 7.22552752013659, 0.024876494295309, "<unicode> <unicode> InjTemp",
                                      112.648448230315, 112.648448230315, 1, 11.0402727892092, 0.00890208646409138,
                                      "<unicode> <unicode> InjPress", 0.374128845490906, 1.12238653647272,
                                      3, 0.0366670342771745, 0.98996111449631, "<unicode> Interaction terms",
                                      0.778094866011372, 0.778094866011372, 1, 0.0762583037014878,
                                      0.788670012907783, "<unicode> <unicode> Material<unicode><unicode><unicode>InjTemp",
                                      0.342200526962543, 0.342200526962543, 1, 0.033537853611204,
                                      0.858752480786647, "<unicode> <unicode> Material<unicode><unicode><unicode>InjPress",
                                      0.00209114349880224, 0.00209114349880224, 1, 0.00020494551883179,
                                      0.988890269483188, "<unicode> <unicode> InjTemp<unicode><unicode><unicode>InjPress",
                                      10.2034116711698, 91.8307050405283, 9, "", "", "Error", 1.76791075799488,
                                      1.76791075799488, 1, 0.157038055243884, 0.702258218866735, "<unicode> Lack of fit",
                                      11.2578492853167, 90.0627942825334, 8, "", "", "<unicode> Pure error",
                                      "", 460.478006896861, 15, "", "", "Total"))
})

test_that("54.12 Data example 1 (factorial plots, two outcomes) - Strength Coded Coefficients table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 29.633570586875, "", 3.71582056009637e-11, 0.798569489429763,
                                      "(Intercept)", 37.1083180350849, "", "A", 3.364812729375, 6.72962545875,
                                      0.00226090333532432, 0.798569489429763, "Material", 4.21355032206116,
                                      1, "C", 2.146582048125, 4.29316409625, 0.024876494295309, 0.798569489429763,
                                      "InjTemp", 2.68803413671341, 1, "B", 2.653399331875, 5.30679866375,
                                      0.00890208646409137, 0.798569489429763, "InjPress", 3.32269059486573,
                                      1, "AC", -0.220524214375001, -0.441048428750001, 0.788670012907782,
                                      0.798569489429764, "Material<unicode>InjTemp", -0.276149060656538,
                                      1, "AB", -0.146244770625, -0.29248954125, 0.858752480786647,
                                      0.798569489429763, "Material<unicode>InjPress", -0.183133431167561,
                                      1, "CB", 0.0114322556249987, 0.0228645112499974, 0.98889026948318,
                                      0.798569489429763, "InjTemp<unicode>InjPress", 0.0143159183719405,
                                      1))
})

test_that("54.13 Data example 1 (factorial plots, two outcomes) - Strength Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Strength = 29.63 + 3.36 A + 2.15 C + 2.65 B <unicode> 0.22 AC <unicode> 0.15 AB + 0.011 CB"
                                 ))
})

test_that("54.14 Data example 1 (factorial plots, two outcomes) - Strength Model Summary table results match", {
  table <- results[["results"]][["Strength"]][["collection"]][["Strength_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.667625439705684, 0.369719352330779, 0.80057526382341, 3.19427795771905
                                 ))
})

test_that("54.5 Data example 1 (factorial plots, two outcomes) - Density Interaction: InjPress x InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjPress_x_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-injpress-x-injtemp-54-05")
})

test_that("54.6 Data example 1 (factorial plots, two outcomes) - Density Interaction: Material x InjPress plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjPress_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injpress-54-06")
})

test_that("54.7 Data example 1 (factorial plots, two outcomes) - Density Interaction: Material x InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_interactionEffect"]][["collection"]][["Density_factorialPlots_interactionEffect_interaction_InjTemp_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injtemp-54-07")
})

test_that("54.8 Data example 1 (factorial plots, two outcomes) - Density Main Effect: InjPress plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_InjPress"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injpress-54-08")
})

test_that("54.9 Data example 1 (factorial plots, two outcomes) - Density Main Effect: InjTemp plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injtemp-54-09")
})

test_that("54.10 Data example 1 (factorial plots, two outcomes) - Density Main Effect: Material plot matches", {
  plotName <- results[["results"]][["Density"]][["collection"]][["Density_factorialPlots"]][["collection"]][["Density_factorialPlots_mainEffect"]][["collection"]][["Density_factorialPlots_mainEffect_mainEffect_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-material-54-10")
})

test_that("54.15 Data example 1 (factorial plots, two outcomes) - Strength Interaction: InjPress x InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjPress_x_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-injpress-x-injtemp-54-15")
})

test_that("54.16 Data example 1 (factorial plots, two outcomes) - Strength Interaction: Material x InjPress plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjPress_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injpress-54-16")
})

test_that("54.17 Data example 1 (factorial plots, two outcomes) - Strength Interaction: Material x InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_interactionEffect"]][["collection"]][["Strength_factorialPlots_interactionEffect_interaction_InjTemp_x_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-material-x-injtemp-54-17")
})

test_that("54.18 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: InjPress plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_InjPress"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injpress-54-18")
})

test_that("54.19 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: InjTemp plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_InjTemp"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-injtemp-54-19")
})

test_that("54.20 Data example 1 (factorial plots, two outcomes) - Strength Main Effect: Material plot matches", {
  plotName <- results[["results"]][["Strength"]][["collection"]][["Strength_factorialPlots"]][["collection"]][["Strength_factorialPlots_mainEffect"]][["collection"]][["Strength_factorialPlots_mainEffect_mainEffect_Material"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-material-54-20")
})

#### Data example 2 (factorial plots, one outcome) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "factorialDesign"
options$dependentFactorial <- c("Distance")
options$fixedFactorsFactorial <- c("Ball")
options$continuousFactorsFactorial <- c("Angle", "Vertical")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Ball"),
  list(components = "Angle"),
  list(components = "Vertical"),
  list(components = c("Ball", "Angle")),
  list(components = c("Angle", "Vertical")),
  list(components = c("Ball", "Vertical"))
)
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample2.csv", options)

test_that("55.1 Data example 2 (factorial plots, one outcome) - ANOVA table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3442.47916666667, 20654.875, 6, 28.3445022585625, 2.35137006826626e-05,
                                      "Model", 6758.22916666667, 20274.6875, 3, 55.6455486305678,
                                      3.9217489127851e-06, "<unicode> Linear terms", 826.5625, 826.5625,
                                      1, 6.80570644405055, 0.0283276128893302, "<unicode> <unicode> Ball",
                                      4257.5625, 4257.5625, 1, 35.055692149351, 0.000223251267369552,
                                      "<unicode> <unicode> Angle", 15190.5625, 15190.5625, 1, 125.075247298302,
                                      1.39986713911565e-06, "<unicode> <unicode> Vertical", 126.729166666667,
                                      380.1875, 3, 1.04345588655727, 0.419334533008106, "<unicode> Interaction terms",
                                      85.5624999999998, 85.5624999999998, 1, 0.704499971410599, 0.423009692024339,
                                      "<unicode> <unicode> Ball<unicode><unicode><unicode>Angle",
                                      280.5625, 280.5625, 1, 2.31008062210533, 0.162858010109754,
                                      "<unicode> <unicode> Angle<unicode><unicode><unicode>Vertical",
                                      14.0625, 14.0625, 1, 0.115787066155869, 0.741456839635441, "<unicode> <unicode> Ball<unicode><unicode><unicode>Vertical",
                                      121.451388888889, 1093.0625, 9, "", "", "Error", 162.5625, 162.5625,
                                      1, 1.39763567974207, 0.271064359803789, "<unicode> Lack of fit",
                                      116.3125, 930.5, 8, "", "", "<unicode> Pure error", "", 21747.9375,
                                      15, "", "", "Total"))
})

test_that("55.2 Data example 2 (factorial plots, one outcome) - Coded Coefficients table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("(Intercept)", 260.4375, "", 8.41437497943459e-15, 2.75512464428663,
                                      "(Intercept)", 94.5283911347079, "", "A", -7.1875, -14.375,
                                      0.0283276128893302, 2.75512464428663, "Ball", -2.60877489332647,
                                      1, "B", 16.3125, 32.625, 0.000223251267369552, 2.75512464428663,
                                      "Angle", 5.92078475789747, 1, "C", 30.8125, 61.625, 1.39986713911565e-06,
                                      2.75512464428663, "Vertical", 11.1837045426952, 1, "AB", -2.3125,
                                      -4.62499999999999, 0.42300969202434, 2.75512464428663, "Ball<unicode>Angle",
                                      -0.839344965678951, 1, "BC", 4.1875, 8.37500000000001, 0.162858010109754,
                                      2.75512464428664, "Angle<unicode>Vertical", 1.51989493785108,
                                      1, "AC", 0.937500000000003, 1.87500000000001, 0.74145683963544,
                                      2.75512464428663, "Ball<unicode>Vertical", 0.340274986086063,
                                      1))
})

test_that("55.3 Data example 2 (factorial plots, one outcome) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Distance = 260.44 <unicode> 7.19 A + 16.31 B + 30.81 C <unicode> 2.31 AB + 4.19 BC + 0.94 AC"
                                 ))
})

test_that("55.4 Data example 2 (factorial plots, one outcome) - Model Summary table results match", {
  table <- results[["results"]][["Distance"]][["collection"]][["Distance_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.916232477984023, 0.841151958251185, 0.949739486790414, 11.0204985771465
                                 ))
})

test_that("55.5 Data example 2 (factorial plots, one outcome) - Interaction: Angle x Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Angle_x_Vertical"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-angle-x-vertical-55-05")
})

test_that("55.6 Data example 2 (factorial plots, one outcome) - Interaction: Ball x Angle plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Angle_x_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-angle-x-ball-55-06")
})

test_that("55.7 Data example 2 (factorial plots, one outcome) - Interaction: Ball x Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_interactionEffect"]][["collection"]][["Distance_factorialPlots_interactionEffect_interaction_Vertical_x_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-vertical-x-ball-55-07")
})

test_that("55.8 Data example 2 (factorial plots, one outcome) - Main Effect: Angle plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Angle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-angle-55-08")
})

test_that("55.9 Data example 2 (factorial plots, one outcome) - Main Effect: Ball plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Ball"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-ball-55-09")
})

test_that("55.10 Data example 2 (factorial plots, one outcome) - Main Effect: Vertical plot matches", {
  plotName <- results[["results"]][["Distance"]][["collection"]][["Distance_factorialPlots"]][["collection"]][["Distance_factorialPlots_mainEffect"]][["collection"]][["Distance_factorialPlots_mainEffect_mainEffect_Vertical"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-vertical-55-10")
})

#### Data example 3 (response surface, two outcomes, factorial plots) ####
options <- analysisOptions("doeAnalysis")
options$designType <- "responseSurfaceDesign"
options$dependentResponseSurface <- c("Syruploss", "Cost")
options$fixedFactorsResponseSurface <- c("Nozzle")
options$continuousFactorsResponseSurface <- c("Speed", "Pressure")
options$codeFactors <- FALSE
options$squaredTermsCoded <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$mainEffectsPlot <- TRUE
options$mainEffectsPlotCi <- TRUE
options$interactionPlot <- TRUE
options$interactionPlotCi <- TRUE
set.seed(123)
results <- runAnalysis("doeAnalysis", "datasets/doeAnalysis/doe_realDataExample3.csv", options)

test_that("56.1 Data example 3 (response surface, two outcomes) - Cost ANOVA table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3125.91414141414, 34385.0555555555, 11, 6.11326630415483, 7.23467695403443e-06,
                                      "Model", 2325.06481481481, 9300.25925925924, 4, 4.54706679210107,
                                      0.00384181340693249, "<unicode> Linear terms", 6833.77777777778,
                                      6833.77777777778, 1, 13.3646356006667, 0.000707563847967094,
                                      "<unicode> <unicode> Speed", 2116, 2116, 1, 4.13820435059667,
                                      0.0482724014451911, "<unicode> <unicode> Pressure", 175.240740740741,
                                      350.481481481482, 2, 0.34271360857047, 0.711807922788335, "<unicode> <unicode> Nozzle",
                                      12021.8703703704, 24043.7407407407, 2, 23.5108488983817, 1.40871056018262e-07,
                                      "<unicode> Squared terms", 4306.7037037037, 4306.7037037037,
                                      1, 8.4225047275035, 0.00587968269999727, "<unicode> <unicode> Speed^2",
                                      19737.037037037, 19737.037037037, 1, 38.59919306926, 1.96212230408649e-07,
                                      "<unicode> <unicode> Pressure^2", 208.211111111111, 1041.05555555555,
                                      5, 0.407192876107072, 0.84107276526268, "<unicode> Interaction terms",
                                      0.166666666667879, 0.166666666667879, 1, 0.000325945522261088,
                                      0.985681300491247, "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      130.361111111111, 260.722222222223, 2, 0.254943722660026, 0.776150679069542,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Nozzle",
                                      390.083333333334, 780.166666666668, 2, 0.762875494846526, 0.472675794131356,
                                      "<unicode> <unicode> Pressure<unicode><unicode><unicode>Nozzle",
                                      511.332892416226, 21475.9814814815, 42, "", "", "Error", 784.998765432099,
                                      11774.9814814815, 15, 2.18482287049445, 0.0373729716277226,
                                      "<unicode> Lack of fit", 359.296296296296, 9701, 27, "", "",
                                      "<unicode> Pure error", "", 55861.037037037, 53, "", "", "Total"
                                 ))
})

test_that("56.2 Data example 3 (response surface, two outcomes) - Cost Uncoded Coefficients table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 325.648148148162, "", 0.204046185282406, 252.405013309973,
                                      "(Intercept)", 1.29018098284855, "", "B", -10.690277777778,
                                      27.5555555555556, 0.0103445869391715, 3.98181749804874, "Speed",
                                      -2.68477341892657, 446.499999999983, "C", 50.0999999999997,
                                      15.3333333333333, 5.43884056833538e-06, 9.62330859388601, "Pressure",
                                      5.20610967747931, 162.999999999999, "A1", -45.0462962962947,
                                      "", 0.217976561749922, 36.0176413208199, "Nozzle1", -1.25067313250898,
                                      91.3333333333335, "A2", 28.5092592592587, "", 0.433078949880629,
                                      36.0176413208199, "Nozzle2", 0.791535986638275, 91.3333333333334,
                                      "B^2", 0.0473611111111117, "", 0.00587968269999673, 0.016319289653662,
                                      "Speed^2", 2.90215518666795, 432.999999999985, "C^2", -1.62222222222222,
                                      "", 1.96212230408646e-07, 0.26110863445859, "Pressure^2", -6.2128248864152,
                                      109.000000000001, "BC", 0.000833333333334677, 0.166666666666667,
                                      0.985681300491276, 0.0461579215130072, "Speed<unicode>Pressure",
                                      0.0180539614007499, 68.499999999998, "BA1", 0.19027777777777,
                                      "", 0.479172295252194, 0.266492884107683, "Speed<unicode>Nozzle1",
                                      0.714006974013173, 73.3333333333335, "BA2", -0.0930555555555526,
                                      "", 0.728694435426281, 0.266492884107683, "Speed<unicode>Nozzle2",
                                      -0.349185892400606, 73.3333333333335, "CA1", 1.24999999999997,
                                      "", 0.247548766895022, 1.06597153643073, "Pressure<unicode>Nozzle1",
                                      1.17263919089756, 19.3333333333334, "CA2", -0.983333333333321,
                                      "", 0.361549407955619, 1.06597153643073, "Pressure<unicode>Nozzle2",
                                      -0.922476163506097, 19.3333333333334))
})

test_that("56.3 Data example 3 (response surface, two outcomes) - Cost Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("56.4 Data example 3 (response surface, two outcomes) - Cost Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Cost = 325.65 <unicode> 10.69 B + 50.1 C <unicode> 45.05 A1 + 28.51 A2 + 0.047 B^2 <unicode> 1.62 C^2 + 0.00083 BC + 0.19 BA1 <unicode> 0.093 BA2 + 1.25 CA1 <unicode> 0.98 CA2"
                                 ))
})

test_that("56.5 Data example 3 (response surface, two outcomes) - Cost Model Summary table results match", {
  table <- results[["results"]][["Cost"]][["collection"]][["Cost_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.514856065416552, 0.376163467067314, 0.615546315990475, 22.6126710588604
                                 ))
})

test_that("56.6 Data example 3 (response surface, two outcomes) - Syruploss ANOVA table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableAnova"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(12795.3472222222, 140748.819444444, 11, 16.1121412590272, 1.00856773498586e-11,
                                      "Model", 700.00694444444, 2800.02777777776, 4, 0.881461876360868,
                                      0.483254093111331, "<unicode> Linear terms", 1406.25, 1406.25,
                                      1, 1.7707763808204, 0.190465743220121, "<unicode> <unicode> Speed",
                                      400, 400, 1, 0.503687503877802, 0.481806138664332, "<unicode> <unicode> Pressure",
                                      496.888888888887, 993.777777777774, 2, 0.625691810372645, 0.539802621440337,
                                      "<unicode> <unicode> Nozzle", 64244.7083333333, 128489.416666667,
                                      2, 80.8981419444353, 3.93653054109426e-15, "<unicode> Squared terms",
                                      59784.0833333333, 59784.0833333333, 1, 75.281239264473, 6.50260075783081e-11,
                                      "<unicode> <unicode> Speed^2", 68705.3333333333, 68705.3333333333,
                                      1, 86.5150446243976, 9.31517935208926e-12, "<unicode> <unicode> Pressure^2",
                                      1891.875, 9459.375, 5, 2.38228449099704, 0.054479280277804,
                                      "<unicode> Interaction terms", 425.041666666664, 425.041666666664,
                                      1, 0.535220440318483, 0.468482798511171, "<unicode> <unicode> Speed<unicode><unicode><unicode>Pressure",
                                      2006.08333333333, 4012.16666666666, 2, 2.52609776684382, 0.0920571112118067,
                                      "<unicode> <unicode> Speed<unicode><unicode><unicode>Nozzle",
                                      2511.08333333333, 5022.16666666666, 2, 3.16200324048954, 0.0525791409765416,
                                      "<unicode> <unicode> Pressure<unicode><unicode><unicode>Nozzle",
                                      794.143187830688, 33354.0138888889, 42, "", "", "Error", 1455.90092592593,
                                      21838.5138888889, 15, 3.41360123312058, 0.00268930379712531,
                                      "<unicode> Lack of fit", 426.5, 11515.5, 27, "", "", "<unicode> Pure error",
                                      "", 174102.833333333, 53, "", "", "Total"))
})

test_that("56.7 Data example 3 (response surface, two outcomes) - Syruploss Uncoded Coefficients table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficients"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("", 1894.69444444448, "", 3.67539211300177e-07, 314.554222132801,
                                      "(Intercept)", 6.02342715859196, "", "B", -42.6687500000005,
                                      12.5, 8.30873548420183e-11, 4.96225288613952, "Speed", -8.59866495703636,
                                      446.499999999983, "C", 86.4166666666658, 6.66666666666668, 7.39436893500888e-09,
                                      11.9928376595922, "Pressure", 7.205689689091, 162.999999999999,
                                      "A1", -16.9444444444391, "", 0.707704590783008, 44.8861969901336,
                                      "Nozzle1", -0.377497885333517, 91.3333333333335, "A2", 109.861111111109,
                                      "", 0.0186453946980925, 44.8861969901337, "Nozzle2", 2.44754776474508,
                                      91.3333333333334, "B^2", 0.176458333333335, "", 6.50260075782852e-11,
                                      0.0203375574654827, "Speed^2", 8.67647620088218, 432.999999999985,
                                      "C^2", -3.02666666666666, "", 9.31517935208782e-12, 0.325400919447723,
                                      "Pressure^2", -9.30134638772251, 109.000000000001, "BC", 0.0420833333333381,
                                      8.41666666666667, 0.468482798511116, 0.0575232991864556, "Speed<unicode>Pressure",
                                      0.731587616296651, 68.499999999998, "BA1", -0.137500000000027,
                                      "", 0.680967457018566, 0.332110922699755, "Speed<unicode>Nozzle1",
                                      -0.414018301121443, 73.3333333333335, "BA2", -0.566666666666656,
                                      "", 0.0953454884663746, 0.332110922699755, "Speed<unicode>Nozzle2",
                                      -1.70625724098497, 73.3333333333335, "CA1", 2.59999999999989,
                                      "", 0.0569946813000773, 1.32844369079902, "Pressure<unicode>Nozzle1",
                                      1.95717742348271, 19.3333333333334, "CA2", -3.11666666666663,
                                      "", 0.0237654640924297, 1.32844369079902, "Pressure<unicode>Nozzle2",
                                      -2.34610370635434, 19.3333333333334))
})

test_that("56.8 Data example 3 (response surface, two outcomes) - Syruploss Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableCoefficientsLegend"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, "A1", 2, "A2"))
})

test_that("56.9 Data example 3 (response surface, two outcomes) - Syruploss Regression equation in Uncoded Units table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableEquation"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Syruploss = 1894.69 <unicode> 42.67 B + 86.42 C <unicode> 16.94 A1 + 109.86 A2 + 0.18 B^2 <unicode> 3.03 C^2 + 0.042 BC <unicode> 0.14 BA1 <unicode> 0.57 BA2 + 2.6 CA1 <unicode> 3.12 CA2"
                                 ))
})

test_that("56.10 Data example 3 (response surface, two outcomes) - Syruploss Model Summary table results match", {
  table <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_tableSummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.75824868470439, 0.698777409935859, 0.808423485992158, 28.1805462656542
                                 ))
})

test_that("56.11 Data example 3 (response surface, two outcomes) - Cost Interaction: Pressure x Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Pressure_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-pressure-x-nozzle-56-11")
})

test_that("56.12 Data example 3 (response surface, two outcomes) - Cost Interaction: Speed x Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Speed_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-nozzle-56-12")
})

test_that("56.13 Data example 3 (response surface, two outcomes) - Cost Interaction: Speed x Pressure plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_interactionEffect"]][["collection"]][["Cost_factorialPlots_interactionEffect_interaction_Speed_x_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-pressure-56-13")
})

test_that("56.14 Data example 3 (response surface, two outcomes) - Cost Main Effect: Nozzle plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-nozzle-56-14")
})

test_that("56.15 Data example 3 (response surface, two outcomes) - Cost Main Effect: Pressure plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-pressure-56-15")
})

test_that("56.16 Data example 3 (response surface, two outcomes) - Cost Main Effect: Speed plot matches", {
  plotName <- results[["results"]][["Cost"]][["collection"]][["Cost_factorialPlots"]][["collection"]][["Cost_factorialPlots_mainEffect"]][["collection"]][["Cost_factorialPlots_mainEffect_mainEffect_Speed"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-speed-56-16")
})

test_that("56.17 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Pressure x Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Pressure_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-pressure-x-nozzle-56-17")
})

test_that("56.18 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Speed x Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Speed_x_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-nozzle-56-18")
})

test_that("56.19 Data example 3 (response surface, two outcomes) - Syruploss Interaction: Speed x Pressure plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_interactionEffect"]][["collection"]][["Syruploss_factorialPlots_interactionEffect_interaction_Speed_x_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "interaction-speed-x-pressure-56-19")
})

test_that("56.20 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Nozzle plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Nozzle"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-nozzle-56-20")
})

test_that("56.21 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Pressure plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Pressure"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-pressure-56-21")
})

test_that("56.22 Data example 3 (response surface, two outcomes) - Syruploss Main Effect: Speed plot matches", {
  plotName <- results[["results"]][["Syruploss"]][["collection"]][["Syruploss_factorialPlots"]][["collection"]][["Syruploss_factorialPlots_mainEffect"]][["collection"]][["Syruploss_factorialPlots_mainEffect_mainEffect_Speed"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "main-effect-speed-56-22")
})


## Contour plot ####

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "A", lowValue = "-1", highValue = "1"),
  list(predictors = "B", lowValue = "-1", highValue = "1"),
  list(predictors = "C", lowValue = "-1", highValue = "1")
)
options$squaredTermsCoded <- TRUE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
options$modelTerms <- NULL
options$contourSurfacePlot <- TRUE
options$contourSurfacePlotType <- "contourPlot"
options$contourSurfacePlotVariables <- c("A", "B")
options$contourSurfacePlotResponseDivision <- 5
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options)

test_that("57.1 Contour plot matches", {
  plotName <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]][["Result_contourSurfacePlot_Contour plot of Result vs A and B"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "contour-plot57")
})

## Effects: 2 x coefficient for main effects and interactions of every order ####
# Data: plasma etch experiment, 2^4 design with 4 center points (Table 13.18) in
# Montgomery, D. C. (2020). Introduction to statistical quality control (8th ed.). John Wiley & Sons.
# Reference effects: Minitab output in the book for the model with main effects and two-way interactions
# (book reports them rounded to 2 decimals). Minitab also fits a center point term, which changes the constant
# and the standard errors, but not the effects and coefficients of the factorial terms.

etchTerms <- c("Gap", "Pressure", "Flow", "Power")
etchData <- data.frame(
  Gap      = c(rep(c(-1, 1), 8), 0, 0, 0, 0),
  Pressure = c(rep(rep(c(-1, 1), each = 2), 4), 0, 0, 0, 0),
  Flow     = c(rep(rep(c(-1, 1), each = 4), 2), 0, 0, 0, 0),
  Power    = c(rep(c(-1, 1), each = 8), 0, 0, 0, 0),
  EtchRate = c(550, 669, 604, 650, 633, 642, 601, 635, 1037, 749, 1052, 868, 1075, 860, 1063, 729, 706, 764, 780, 761)
)
# order: A, B, C, D, AB, AC, AD, BC, BD, CD
etchMinitabEffects <- c(-101.625, -1.625, 7.375, 306.125, -7.875, -24.875, -153.625, -43.875, -0.625, -2.125)

# same runs in physical units (levels chosen for this test)
etchDataUncoded <- transform(etchData, Gap = 1 + 0.2 * Gap, Pressure = 450 + 50 * Pressure, Flow = 162.5 + 37.5 * Flow, Power = 300 + 25 * Power)

# factorial runs with text labels (center points dropped): once with distinct labels per factor, once with the same labels for all factors
etchFactorial <- etchData[1:16, ]
etchDataDistinct <- data.frame(
  Gap      = ifelse(etchFactorial$Gap == 1, "wide", "narrow"),
  Pressure = ifelse(etchFactorial$Pressure == 1, "high", "low"),
  Flow     = ifelse(etchFactorial$Flow == 1, "fast", "slow"),
  Power    = ifelse(etchFactorial$Power == 1, "strong", "weak"),
  EtchRate = etchFactorial$EtchRate
)
etchDataShared <- data.frame(lapply(etchFactorial[etchTerms], function(x) ifelse(x == 1, "hi", "lo")), EtchRate = etchFactorial$EtchRate)

etchOptions <- function(continuous = character(0), discrete = character(0), coded) {
  options <- doeOptions("factorial", response = "EtchRate", discrete = discrete, continuous = continuous)
  options$codeFactors                <- coded
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms <- lapply(c(as.list(etchTerms), combn(etchTerms, 2, simplify = FALSE)), function(x) list(components = x))
  options
}

etchTableColumn <- function(results, column) {
  rows <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["data"]]
  vapply(rows[-1], function(row) as.numeric(row[[column]]), numeric(1)) # drop intercept
}

set.seed(123)
resultsEtchCoded    <- doeRun(etchData, etchOptions(continuous = etchTerms, coded = TRUE))
resultsEtchUncoded  <- doeRun(etchDataUncoded, etchOptions(continuous = etchTerms, coded = FALSE))
resultsEtchDistinct <- doeRun(etchDataDistinct, etchOptions(discrete = etchTerms, coded = FALSE))
resultsEtchShared   <- doeRun(etchDataShared, etchOptions(discrete = etchTerms, coded = FALSE))

test_that("Effects match Minitab for continuous predictors in coded units", {
  expect_equal(etchTableColumn(resultsEtchCoded, "effects"), etchMinitabEffects)
  expect_equal(etchTableColumn(resultsEtchCoded, "effects"), 2 * etchTableColumn(resultsEtchCoded, "coef"))
})

test_that("Effects match Minitab for continuous predictors in uncoded units", {
  expect_equal(etchTableColumn(resultsEtchUncoded, "effects"), etchMinitabEffects)
})

test_that("Effects match Minitab for 2-level discrete predictors", {
  # all factors have level "hi" as first level (+1 in sum-to-zero contrasts), so signs match Minitab
  expect_equal(etchTableColumn(resultsEtchShared, "effects"), etchMinitabEffects)
  expect_equal(etchTableColumn(resultsEtchShared, "effects"), 2 * etchTableColumn(resultsEtchShared, "coef"))
})

test_that("Effects do not depend on the labels of discrete predictor levels", {
  expect_equal(abs(etchTableColumn(resultsEtchDistinct, "effects")), abs(etchMinitabEffects))
  expect_equal(etchTableColumn(resultsEtchDistinct, "effects"), 2 * etchTableColumn(resultsEtchDistinct, "coef"))
})

test_that("Effects are 2 x coefficient for -1/+1 terms and missing for squared, multi-level and excluded terms", {
  set.seed(1)
  toy <- data.frame(F = factor(rep(c("a", "b", "c"), 8)), X = rep(c(-1, 0, 1), each = 8), Z = rep(c(-1, 1), 12), Cov = rnorm(24))
  contrasts(toy$F) <- "contr.sum"
  toy$y <- rnorm(24)
  fit <- stats::lm(y ~ X * Z + F + F:X + I(X^2) + Cov, data = toy)

  effects <- jaspQualityControl:::.doeCoefficientEffects(fit, excludeVars = "Cov")
  names(effects) <- names(stats::coef(fit))
  defined <- c("X", "Z", "X:Z")
  expect_equal(effects[defined], 2 * stats::coef(fit)[defined])
  expect_true(all(is.na(effects[setdiff(names(effects), defined)]))) # intercept, F1, F2, I(X^2), Cov, X:F1, X:F2

  expect_true(is.na(jaspQualityControl:::.doeCoefficientEffects(stats::lm(y ~ 1, data = toy))))
})


## Confidence intervals, lack of fit and prediction intervals (jasp-issues#4640) ####
# Plasma etch data from above. References come from independent lm() fits: confint() for the coefficients (effect
# intervals: 2 x the interval of the coefficient in coded units), predict() for fitted values with confidence and
# prediction intervals, and the F-test of the model against the cell-means model (one mean per distinct setting),
# which is the lack-of-fit test.

doeTableColumn <- function(table, column) {
  vapply(table[["data"]], function(row) {
    value <- row[[column]]
    if (is.null(value) || identical(value, "")) NA_real_ else as.numeric(value)
  }, numeric(1))
}
doeTableTerms <- function(table) vapply(table[["data"]], function(row) as.character(row[["terms"]]), character(1))
doeAnovaRow   <- function(table, label) table[["data"]][[which(doeTableTerms(table) == label)]]

etchCiOptions <- function(...) {
  options <- etchOptions(...)
  options$tableCoefficientsCi      <- TRUE
  options$tableCoefficientsCiLevel <- 0.9
  options
}

etchFitCoded   <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchData)
etchFitUncoded <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchDataUncoded)

set.seed(123)
resultsEtchCiCoded   <- doeRun(etchData, etchCiOptions(continuous = etchTerms, coded = TRUE))
resultsEtchCiUncoded <- doeRun(etchDataUncoded, etchCiOptions(continuous = etchTerms, coded = FALSE))

test_that("Coefficient and effect confidence intervals match confint() in coded units", {
  table <- resultsEtchCiCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  ref   <- stats::confint(etchFitCoded, level = 0.9)
  expect_equal(doeTableColumn(table, "coefLower"), unname(ref[, 1]))
  expect_equal(doeTableColumn(table, "coefUpper"), unname(ref[, 2]))
  expect_equal(doeTableColumn(table, "effectsLower")[-1], 2 * unname(ref[-1, 1]))
  expect_equal(doeTableColumn(table, "effectsUpper")[-1], 2 * unname(ref[-1, 2]))
  expect_true(is.na(doeTableColumn(table, "effectsLower")[1])) # no effect for the intercept
  overtitles <- vapply(table[["schema"]][["fields"]], function(field) if (is.null(field[["overTitle"]])) "" else field[["overTitle"]], character(1))
  expect_true(all(c("90% CI for effect", "90% CI for coefficient") %in% overtitles))
})

test_that("Coefficient and effect confidence intervals match confint() in uncoded units", {
  table <- resultsEtchCiUncoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  ref   <- stats::confint(etchFitUncoded, level = 0.9)
  expect_equal(doeTableColumn(table, "coefLower"), unname(ref[, 1]))
  expect_equal(doeTableColumn(table, "coefUpper"), unname(ref[, 2]))
  # effects are defined in coded units, and so are their intervals
  refCoded <- stats::confint(etchFitCoded, level = 0.9)
  expect_equal(doeTableColumn(table, "effectsLower")[-1], 2 * unname(refCoded[-1, 1]))
  expect_equal(doeTableColumn(table, "effectsUpper")[-1], 2 * unname(refCoded[-1, 2]))
})

test_that("No confidence interval columns by default", {
  fields <- resultsEtchCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["schema"]][["fields"]]
  expect_false(any(c("coefLower", "effectsLower") %in% vapply(fields, `[[`, character(1), "name")))
})

test_that("Lack of fit and pure error match the test against the cell-means model", {
  table <- resultsEtchCiCoded[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]
  ref   <- stats::anova(etchFitCoded, stats::lm(EtchRate ~ factor(paste(Gap, Pressure, Flow, Power)), data = etchData))
  lof   <- doeAnovaRow(table, "\u00A0 Lack of fit")
  pure  <- doeAnovaRow(table, "\u00A0 Pure error")
  error <- doeAnovaRow(table, "Error")
  expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
               c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
  expect_equal(c(pure[["df"]], pure[["adjss"]]), c(ref[["Res.Df"]][2], ref[["RSS"]][2]))
  centerRuns <- etchData$EtchRate[17:20]
  expect_equal(c(pure[["df"]], pure[["adjss"]]), c(3, sum((centerRuns - mean(centerRuns))^2))) # the 4 center points
  expect_equal(lof[["df"]] + pure[["df"]], error[["df"]])
  expect_equal(lof[["adjss"]] + pure[["adjss"]], error[["adjss"]])
})

test_that("Center point indicator: effect interval and lack of fit after the curvature term", {
  # 0/1 center point indicator as a discrete factor: its effect is the difference between center point and factorial mean
  etchDataCenter <- transform(etchData, Center = ifelse(Gap == 0, "1", "0"))
  options <- etchCiOptions(continuous = etchTerms, discrete = "Center", coded = TRUE)
  options$modelTerms <- c(options$modelTerms, list(list(components = "Center")))
  set.seed(123)
  results    <- doeRun(etchDataCenter, options)
  coefTable  <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  anovaTable <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]

  refData <- transform(etchDataCenter, Center = ifelse(Center == "1", 1, -1))
  refFit  <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2 + Center, data = refData)
  center  <- which(doeTableTerms(coefTable) == "Center")
  expect_equal(doeTableColumn(coefTable, "effects")[center], 2 * unname(stats::coef(refFit)["Center"]))
  expect_equal(c(doeTableColumn(coefTable, "effectsLower")[center], doeTableColumn(coefTable, "effectsUpper")[center]),
               2 * unname(stats::confint(refFit, level = 0.9)["Center", ]))

  ref <- stats::anova(refFit, stats::lm(EtchRate ~ factor(paste(Gap, Pressure, Flow, Power)), data = refData))
  lof <- doeAnovaRow(anovaTable, "\u00A0 Lack of fit")
  expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
               c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
})

test_that("No lack of fit split without replicates or without degrees of freedom for lack of fit", {
  colNames <- c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")
  set.seed(1)
  design     <- expand.grid(A = c(-1, 1), B = c(-1, 1))
  replicated <- transform(rbind(design, design), y = rnorm(8))
  single     <- transform(design, y = rnorm(4))
  expect_null(jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A + B, data = single), colNames))     # no replicates
  expect_null(jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A * B, data = replicated), colNames)) # one coefficient per setting
  rows <- jaspQualityControl:::.doeAnovaLackOfFitRows(stats::lm(y ~ A + B, data = replicated), colNames)
  expect_equal(rows[["Df"]], c(1, 4))
  expect_equal(rownames(rows), c("\u00A0 Lack of fit", "\u00A0 Pure error"))
})

test_that("Lack of fit groups the runs on the variables, not on the model terms", {
  # with I(A^2) but not A in the model, the runs at A = -a and A = +a are distinct settings, not replicates
  colNames <- c("Df", "Sum Sq", "Mean Sq", "F value", "Pr(>F)")
  squares  <- data.frame(A = rep(c(-2, -1, 1, 2), each = 2))
  squares$y <- squares$A + rep(c(-0.1, 0.1), 4)
  fit  <- stats::lm(y ~ I(A^2), data = squares)
  ref  <- stats::anova(fit, stats::lm(y ~ factor(A), data = squares))
  rows <- jaspQualityControl:::.doeAnovaLackOfFitRows(fit, colNames, squares)
  expect_equal(rows[["Df"]], c(ref[["Df"]][2], ref[["Res.Df"]][2]))
  expect_equal(c(rows[["Sum Sq"]][1], rows[["F value"]][1], rows[["Pr(>F)"]][1]),
               c(ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]))
})

test_that("Lack of fit in factorial designs does not depend on the coding", {
  # The factorial ANOVA uses the continuous predictors in coded units also when the results are shown in uncoded units,
  # so 3-level continuous predictors have 1 df each in both and the split of Error is the same.
  set.seed(1)
  grid    <- expand.grid(A = c(100, 150, 200), B = c(1, 2, 3))
  lofData <- rbind(grid, grid[c(1, 3, 5, 9), ])
  lofData$y <- round(10 + 0.02 * lofData$A + 3 * lofData$B - 2 * (lofData$B - 2)^2 + rnorm(nrow(lofData)), 2)
  lofOptions <- function(coded) {
    options <- doeOptions("factorial", response = "y", continuous = c("A", "B"))
    options$codeFactors                <- coded
    options$codeFactorsMethod          <- "automatic"
    options$highestOrder               <- FALSE
    options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
    options
  }
  cellMeans <- stats::lm(y ~ factor(paste(A, B)), data = lofData)
  ref <- stats::anova(stats::lm(y ~ A + B, data = lofData), cellMeans)
  for (coding in c("uncoded", "coded")) {
    set.seed(123)
    results <- doeRun(lofData, lofOptions(coded = coding == "coded"))
    table   <- results[["results"]][["y"]][["collection"]][["y_tableAnova"]]
    lof     <- doeAnovaRow(table, "  Lack of fit")
    pure    <- doeAnovaRow(table, "  Pure error")
    expect_equal(c(lof[["df"]], lof[["adjss"]], lof[["fval"]], lof[["pval"]]),
                 c(ref[["Df"]][2], ref[["Sum of Sq"]][2], ref[["F"]][2], ref[["Pr(>F)"]][2]), label = coding)
    expect_equal(c(pure[["df"]], pure[["adjss"]]), c(ref[["Res.Df"]][2], ref[["RSS"]][2]), label = coding)
  }
  expect_equal(ref[["Df"]][2], 6)
})

test_that("Squared terms without their linear terms are rejected", {
  # Uncoded, the effects come from a fit on coded continuous predictors. Here the coded A^2 and B^2 coincide, so that
  # fit has one coefficient less and one more error df than the uncoded fit: it is another model, so no effects.
  set.seed(3)
  sqData <- data.frame(A = c(0, 2, 1, 0, 2, 1, 0, 2, 1, 0),
                       B = c(10, 12, 11, 12, 10, 11, 10, 10, 11, 12),
                       C = c(-1, -1, -1, 1, 1, 1, 0, 0, 1, -1))
  sqData$y <- round(5 + sqData$C + 0.3 * sqData$A^2 + 0.01 * sqData$B^2 + rnorm(10, sd = 0.2), 2)
  options <- doeOptions("responseSurface", response = "y", continuous = c("A", "B", "C"))
  options$rsmPredefinedModel               <- FALSE
  options$modelTerms                       <- list(list(components = "C"))
  options$squaredTerms                     <- c("A", "B")
  options$codeFactors                      <- FALSE
  options$codeFactorsMethod                <- "automatic"
  options$tableCoefficientsCi              <- TRUE
  options$tableCoefficientsCiLevel         <- 0.95
  set.seed(123)
  results <- doeRun(sqData, options)
  summary <- results[["results"]][["y"]][["collection"]][["y_tableSummary"]]
  expect_match(summary[["error"]][["errorMessage"]], "omits lower-order terms")
  expect_length(summary[["data"]], 0)
})

etchOptimizerOptions <- function(...) {
  options <- etchOptions(...)
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "EtchRate"
  ))
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.9
  options
}

doePredictionReference <- function(fit, newdata, level) {
  ci <- stats::predict(fit, newdata, interval = "confidence", level = level)
  pi <- stats::predict(fit, newdata, interval = "prediction", level = level)
  c(fit = ci[1, "fit"], se = stats::predict(fit, newdata, se.fit = TRUE)[["se.fit"]][[1]],
    ciLower = ci[1, "lwr"], ciUpper = ci[1, "upr"], piLower = pi[1, "lwr"], piUpper = pi[1, "upr"])
}

doePredictionRow <- function(table) {
  row <- table[["data"]][[1]]
  vapply(c("fit", "se", "ciLower", "ciUpper", "piLower", "piUpper"), function(column) as.numeric(row[[column]]), numeric(1))
}

test_that("Prediction table at the optimal solution matches predict()", {
  # discrete predictors only, so the optimal settings are exact factor levels
  set.seed(123)
  results  <- doeRun(etchDataShared, etchOptimizerOptions(discrete = etchTerms, coded = FALSE))
  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  newdata  <- as.data.frame(lapply(stats::setNames(etchTerms, etchTerms), function(term) factor(solution[[term]], levels = c("hi", "lo"))))

  refData <- etchDataShared
  for (term in etchTerms) {
    refData[[term]] <- factor(refData[[term]], levels = c("hi", "lo"))
    contrasts(refData[[term]]) <- "contr.sum"
  }
  refFit <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = refData)

  prediction <- results[["results"]][["tableRoPrediction"]]
  expect_equal(prediction[["data"]][[1]][["response"]], "EtchRate")
  expect_equal(doePredictionRow(prediction), doePredictionReference(refFit, newdata, 0.9))
  expect_equal(doePredictionRow(prediction)[["fit"]], as.numeric(solution[["EtchRate_fit"]]), tolerance = 1e-3)
})

test_that("Prediction table at manually set factor levels matches predict()", {
  options <- etchOptimizerOptions(continuous = etchTerms, coded = FALSE)
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(
    list(value = 1.1, variable = "Gap"),
    list(value = 420, variable = "Pressure"),
    list(value = 150, variable = "Flow"),
    list(value = 310, variable = "Power")
  )
  set.seed(123)
  results    <- doeRun(etchDataUncoded, options)
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  newdata    <- data.frame(Gap = 1.1, Pressure = 420, Flow = 150, Power = 310)
  expect_equal(doePredictionRow(prediction), doePredictionReference(etchFitUncoded, newdata, 0.9))
  expect_false(is.null(results[["results"]][["tableRoPrediction"]])) # the table for the optimal solution is shown as well
})

test_that("Predictions average over blocks and hold covariates at their mean", {
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  blockData$Block <- factor(blockData$Blocks)
  contrasts(blockData$Block) <- "contr.sum"
  set.seed(1)
  blockData$Cov <- rnorm(nrow(blockData))
  fit <- stats::lm(Result ~ A + B + Cov + Block, data = blockData)

  prediction <- jaspQualityControl:::.doePredictionWithIntervals(fit, list(A = 1, B = -1), blockData, 0.95, blocks = "Block", covariates = "Cov")
  perBlock   <- data.frame(A = 1, B = -1, Cov = mean(blockData$Cov), Block = factor(levels(blockData$Block), levels = levels(blockData$Block)))
  x          <- colMeans(stats::model.matrix(~ A + B + Cov + Block, perBlock, contrasts.arg = list(Block = "contr.sum")))
  expect_equal(prediction[["fit"]], mean(stats::predict(fit, perBlock)))
  expect_equal(prediction[["se"]], sqrt(drop(t(x) %*% stats::vcov(fit) %*% x)))
})

test_that("Response optimizer averages over blocks and holds covariates at their mean", {
  # The optimizer used to add every block and covariate coefficient in full (as if each was 1)
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  set.seed(1)
  blockData$Cov <- round(rnorm(nrow(blockData), mean = 10), 2)

  options <- doeOptions("factorial",
                        response = "Result",
                        continuous = c("A", "B"),
                        covariates = "Cov",
                        blocks = "Blocks")
  options$codeFactors                <- TRUE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Result"
  ))
  options$optimizationPlot           <- TRUE
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.95
  set.seed(123)
  results <- doeRun(blockData, options)

  refData <- blockData
  refData$Block <- factor(refData$Blocks)
  contrasts(refData$Block) <- "contr.sum"
  refFit <- stats::lm(Result ~ A + B + Block + Cov, data = refData)

  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  perBlock <- data.frame(A = as.numeric(solution[["A"]]), B = as.numeric(solution[["B"]]), Cov = mean(blockData$Cov),
                         Block = factor(levels(refData$Block), levels = levels(refData$Block)))
  expected <- mean(stats::predict(refFit, perBlock))

  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  prediction  <- results[["results"]][["tableRoPrediction"]][["data"]][[1]]
  expect_equal(as.numeric(solution[["Result_fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(plotSummary[["Result fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(prediction[["fit"]]), expected, tolerance = 1e-3)
})

test_that("Response optimizer predicts every level of several discrete factors (jasp-issues#4665)", {
  # Merging the factor levels used to drop the contribution of the last Strain level (D) and of Conc 1 and 2.
  # The data make D / 1 the optimum, so the solution table, the summary plot and its table all hit those levels.
  set.seed(1)
  levelData <- expand.grid(Strain = c("A", "B", "C", "D"), Conc = c("1", "2", "3"), Rep = 1:2, stringsAsFactors = FALSE)
  levelData$Yield <- 80 + c(A = -15, B = -8, C = 5, D = 18)[levelData$Strain] + c(20, 2, -22)[as.integer(levelData$Conc)] +
    round(rnorm(nrow(levelData), sd = 3), 2)
  levelData$Rep <- NULL

  options <- doeOptions("factorial", response = "Yield", discrete = c("Strain", "Conc"))
  options$codeFactors           <- FALSE
  options$highestOrder          <- FALSE
  options$modelTerms            <- list(list(components = "Strain"), list(components = "Conc"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Yield"
  ))
  options$optimizationPlot <- TRUE

  refData <- levelData
  refData$Strain <- factor(refData$Strain)
  refData$Conc   <- factor(refData$Conc)
  refFit <- stats::lm(Yield ~ Strain + Conc, data = refData, contrasts = list(Strain = "contr.sum", Conc = "contr.sum"))
  refPredict <- function(strain, conc)
    unname(stats::predict(refFit, data.frame(Strain = factor(strain, levels(refData$Strain)), Conc = factor(conc, levels(refData$Conc)))))

  # summary plot: subplots in column-major order, row 1 composite desirability and row 2 the response
  # ($subplots, not [["subplots"]]: the plot object defines its own [[)
  plotResponses <- function(results) {
    plot <- results[["state"]][["figures"]][[results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["data"]]]][["obj"]]
    lapply(plot$subplots[c(2, 4)], function(p) stats::setNames(p[["data"]][["y"]], as.character(p[["data"]][["x"]])))
  }

  set.seed(123)
  results  <- doeRun(levelData, options)
  solution <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  expect_equal(c(solution[["Strain"]], solution[["Conc"]]), c("D", "1"))
  expect_equal(as.numeric(solution[["Yield_fit"]]), refPredict("D", "1"), tolerance = 1e-3)
  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(as.numeric(plotSummary[["Yield fit"]]), refPredict("D", "1"), tolerance = 1e-3)
  responses <- plotResponses(results)
  expect_equal(unname(responses[[1]][c("A", "B", "C", "D")]), refPredict(c("A", "B", "C", "D"), "1"))
  expect_equal(unname(responses[[2]][c("1", "2", "3")]), refPredict("D", c("1", "2", "3")))

  # manual predictor values
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(list(value = "D", variable = "Strain"), list(value = "2", variable = "Conc"))
  set.seed(123)
  results     <- doeRun(levelData, options)
  plotSummary <- results[["results"]][["plotRo"]][["collection"]][["plotRo_table"]][["data"]][[1]]
  expect_equal(as.numeric(plotSummary[["Yield fit"]]), refPredict("D", "2"), tolerance = 1e-3)
  responses <- plotResponses(results)
  expect_equal(unname(responses[[1]][c("A", "B", "C", "D")]), refPredict(c("A", "B", "C", "D"), "2"))
  expect_equal(unname(responses[[2]][c("1", "2", "3")]), refPredict("D", c("1", "2", "3")))
})

test_that("Blocks without runs are dropped, so predictions still average over the blocks", {
  # All responses of the last block are missing. Its level used to make lm() fall back to treatment contrasts, so the
  # optimizer and the prediction table predicted at the first block instead of averaging over the blocks.
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  blockData$Result[blockData$Blocks == max(blockData$Blocks)] <- NA

  options <- doeOptions("factorial", response = "Result", continuous = c("A", "B"), blocks = "Blocks")
  options$codeFactors                <- TRUE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$modelTerms                 <- list(list(components = "A"), list(components = "B"))
  options$responsesResponseOptimizer <- list(list(
    responseOptimizerGoal       = "maximize",
    responseOptimizerImportance = 1,
    responseOptimizerLowerBound = 0,
    responseOptimizerTarget     = 0.5,
    responseOptimizerUpperBound = 1,
    responseOptimizerWeight     = 1,
    variable                    = "Result"
  ))
  options$optimizationIntervals      <- TRUE
  options$optimizationIntervalsLevel <- 0.95
  set.seed(123)
  results <- doeRun(blockData, options)

  refData <- stats::na.omit(blockData)
  refData$Block <- factor(refData$Blocks)
  refFit <- stats::lm(Result ~ A + B + Block, data = refData, contrasts = list(Block = "contr.sum"))

  solution   <- results[["results"]][["tableRoSolution"]][["data"]][[1]]
  prediction <- results[["results"]][["tableRoPrediction"]]
  perBlock   <- data.frame(A = as.numeric(solution[["A"]]), B = as.numeric(solution[["B"]]),
                           Block = factor(levels(refData$Block), levels = levels(refData$Block)))
  expected   <- mean(stats::predict(refFit, perBlock))
  expect_equal(as.numeric(solution[["Result_fit"]]), expected, tolerance = 1e-3)
  expect_equal(as.numeric(prediction[["data"]][[1]][["fit"]]), expected)

  # the prediction interval is for a run in an average block
  notes <- vapply(prediction[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("the prediction interval excludes variation between blocks", notes, fixed = TRUE)))
})

test_that("Contour plot averages over the blocks and holds covariates at their mean", {
  # rsm::contour.lm averages the predictions over all factor levels (here the blocks), like the prediction table
  blockData <- read.csv("datasets/doeAnalysis/fourBlocksFactorial.csv")
  set.seed(1)
  blockData$Cov <- round(rnorm(nrow(blockData), mean = 10), 2)

  options <- doeOptions("factorial",
                        response = "Result",
                        continuous = c("A", "B"),
                        covariates = "Cov",
                        blocks = "Blocks")
  options$codeFactors                 <- TRUE
  options$codeFactorsMethod           <- "automatic"
  options$highestOrder                <- FALSE
  options$modelTerms                  <- list(list(components = "A"), list(components = "B"))
  options$contourSurfacePlot          <- TRUE
  options$contourSurfacePlotType      <- "contourPlot"
  options$contourSurfacePlotVariables <- c("A", "B")
  set.seed(123)
  results  <- doeRun(blockData, options)
  plots    <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]]
  plotData <- results[["state"]][["figures"]][[plots[[1]][["data"]]]][["obj"]][["data"]] # x = A, y = B

  refData <- blockData
  refData$Block <- factor(refData$Blocks)
  refFit  <- stats::lm(Result ~ A + B + Block + Cov, data = refData, contrasts = list(Block = "contr.sum"))
  blocks  <- factor(levels(refData$Block), levels = levels(refData$Block))
  grid    <- data.frame(point = rep(seq_len(nrow(plotData)), each = length(blocks)),
                        A = rep(plotData$x, each = length(blocks)), B = rep(plotData$y, each = length(blocks)),
                        Block = rep(blocks, nrow(plotData)), Cov = mean(blockData$Cov))
  expected <- as.vector(tapply(stats::predict(refFit, grid), grid$point, mean))
  expect_equal(plotData$z, expected)

  # the plots say which slice they show
  note <- results[["results"]][["Result"]][["collection"]][["Result_contourSurfacePlot"]][["collection"]][["Result_contourSurfacePlot_sliceNote"]][["text"]]
  expect_equal(trimws(gsub("</?p>", "", note)),
               paste0("Continuous predictors that are not on the axes of a plot are held at their mean (see \"Slice at\" in the plot). ",
                      "The prediction is averaged over the levels of the discrete factors and blocks (Block)."))
})

test_that("Contour and surface plots state the slice they show", {
  # response surface, 3 continuous factors and a discrete factor
  sliceNote <- function(options, file) {
    options$contourSurfacePlot <- TRUE
    set.seed(123)
    results <- doeRun(file, options)
    dep  <- doeGet(options, "response")
    note <- results[["results"]][[dep]][["collection"]][[paste0(dep, "_contourSurfacePlot")]][["collection"]][[paste0(dep, "_contourSurfacePlot_sliceNote")]][["text"]]
    trimws(gsub("</?p>", "", note))
  }
  held <- "Continuous predictors that are not on the axes of a plot are held at their mean (see \"Slice at\" in the plot)."
  options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"))
  options$codeFactors <- FALSE
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "linearAndSquared"
  for (type in c("contourPlot", "surfacePlot")) {
    options$contourSurfacePlotType <- type
    for (variables in list(c("A", "B"), c("A", "B", "C")))  { # with three selected, each is off the axes in one plot
      options$contourSurfacePlotVariables <- variables
      expect_equal(sliceNote(options, "datasets/doeAnalysis/RSM3contCCD.csv"), held)
    }
  }

  # nothing is held when the plot shows both continuous factors, but the discrete factor is averaged
  options <- doeSet(options, response = "Syruploss", continuous = c("Speed", "Pressure"), discrete = "Nozzle")
  options$contourSurfacePlotType <- "contourPlot"
  options$contourSurfacePlotVariables <- c("Speed", "Pressure")
  expect_equal(sliceNote(options, "datasets/doeAnalysis/doe_realDataExample3.csv"),
               "The prediction is averaged over the levels of the discrete factors and blocks (Nozzle).")
})

test_that("The slice note ignores selected variables that are not in the model", {
  data <- data.frame(A = rep(c(-1, 1), 4), B = rep(c(-1, -1, 1, 1), 2), C = rep(c(-1, -1, -1, -1, 1, 1, 1, 1)), y = c(5, 7, 6, 9, 5.5, 7.4, 6.2, 8.7))
  fit  <- stats::lm(y ~ A + B, data = data)
  fit[["data"]] <- data
  # C was removed from the model: only the A-B plot is drawn, and nothing is held
  expect_identical(jaspQualityControl:::.doeContourSliceNote(fit, c("A", "B", "C")), "")
  # fewer than two plottable variables: no plots, no note
  expect_identical(jaspQualityControl:::.doeContourSliceNote(fit, c("A", "C")), "")
})

test_that("Prediction table at manual values outside the design space notes the extrapolation", {
  options <- etchOptimizerOptions(continuous = etchTerms, coded = FALSE)
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(
    list(value = 1.1, variable = "Gap"),
    list(value = 420, variable = "Pressure"),
    list(value = 150, variable = "Flow"),
    list(value = 350, variable = "Power") # design space: 275 to 325
  )
  set.seed(123)
  results    <- doeRun(etchDataUncoded, options)
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  newdata    <- data.frame(Gap = 1.1, Pressure = 420, Flow = 150, Power = 350)
  expect_equal(doePredictionRow(prediction), doePredictionReference(etchFitUncoded, newdata, 0.9))
  notes <- vapply(prediction[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("outside the observed factor ranges", notes, fixed = TRUE)))
})

### Discrete factor with 3 levels, coded units (verified against lm) ####
# In coded units, a discrete factor with more than 2 levels must stay a factor (2 df),
# not become a numeric -1/0/1 column (1 df)

#### Factorial design, aliases ####
options <- doeOptions("factorial",
                      response = "Result",
                      discrete = c("Membrane", "Filtration"),
                      continuous = "Concentration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Concentration"),
  list(components = "Membrane"),
  list(components = "Filtration")
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("55.1 Discrete factor with 3 levels (factorial, coded) - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-factorial-coded-anova")
})

test_that("55.2 Discrete factor with 3 levels (factorial, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-factorial-coded-coded-coefficients")
})

test_that("55.3 Discrete factor with 3 levels (factorial, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-factorial-coded-discrete-predictor-levels")
})

test_that("55.4 Discrete factor with 3 levels (factorial, coded) - Regression equation in Coded Units table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableEquation"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-factorial-coded-regression-equation-in-coded-units")
})

test_that("55.5 Discrete factor with 3 levels (factorial, coded) - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-factorial-coded-model-summary")
})

#### Response surface design, no aliases ####
options <- doeOptions("responseSurface",
                      response = "Result",
                      discrete = c("Membrane", "Filtration"),
                      continuous = "Concentration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- FALSE
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "linear"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.1 Discrete factor with 3 levels (response surface, coded) - ANOVA table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-response-surface-coded-anova")
})

test_that("56.2 Discrete factor with 3 levels (response surface, coded) - Coded Coefficients table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-response-surface-coded-coded-coefficients")
})

test_that("56.3 Discrete factor with 3 levels (response surface, coded) - Discrete Predictor Levels table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-response-surface-coded-discrete-predictor-levels")
})

test_that("56.4 Discrete factor with 3 levels (response surface, coded) - Model Summary table results match", {
  table <- results[["results"]][["Result"]][["collection"]][["Result_tableSummary"]]
  jaspTools::expect_snapshot_table(table, "discrete-factor-with-3-levels-response-surface-coded-model-summary")
})

options$codeFactors <- FALSE
set.seed(123)
resultsUncoded <- doeRun("datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.5 Discrete factor with 3 levels - coded and uncoded ANOVA and Model Summary tables are identical", {
  for (tableName in c("Result_tableAnova", "Result_tableSummary")) {
    expect_equal(results[["results"]][["Result"]][["collection"]][[tableName]][["data"]],
                 resultsUncoded[["results"]][["Result"]][["collection"]][[tableName]][["data"]])
  }
})

#### Response surface design, forward stepwise ####
options$codeFactors <- TRUE
options <- doeSet(options, stepwiseMethod = "forward")
set.seed(123)
results <- doeRun("datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("56.6 Discrete factor with 3 levels (response surface, coded, forward stepwise) keeps 2 df for the factor", {
  anovaTable <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  dfs <- vapply(anovaTable, function(row) as.numeric(row[["df"]]), numeric(1))
  terms <- vapply(anovaTable, function(row) row[["terms"]], character(1))
  expect_equal(unname(dfs[grepl("Membrane", terms)]), 2)
  expect_equal(length(results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]), 2)
})

### Discrete factors with more than 2 levels, manual low/high ####
# The form hides the low/high fields of these factors, so their (default) -1/1 entries must be ignored. Levels are
# counted including levels without runs, as in the form: a factor with 3 levels of which 1 has no runs stays a factor.
options <- doeOptions("factorial",
                      response = "Result",
                      discrete = c("Membrane", "Filtration"),
                      continuous = "Concentration")
options$codeFactors <- TRUE
options$codeFactorsMethod <- "manual"
options$codeFactorsManualTable <- list(
  list(predictors = "Concentration", lowValue = "22", highValue = "44"),
  list(predictors = "Membrane",      lowValue = "-1", highValue = "1"),
  list(predictors = "Filtration",    lowValue = "1",  highValue = "3")
)
options$highestOrder <- FALSE
options$modelTerms <- list(
  list(components = "Concentration"),
  list(components = "Membrane"),
  list(components = "Filtration")
)

membraneDf <- function(results) {
  anovaTable <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  dfs   <- vapply(anovaTable, function(row) as.numeric(row[["df"]]), numeric(1))
  terms <- vapply(anovaTable, function(row) row[["terms"]], character(1))
  unname(dfs[grepl("Membrane", terms)])
}

set.seed(123)
results <- doeRun("datasets/doeAnalysis/1cont2disc3levelText.csv", options)

test_that("57.1 Discrete factor with 3 levels (manual low/high) ignores its low/high and keeps 2 df", {
  expect_identical(results[["status"]], "complete")
  expect_equal(membraneDf(results), 2)
})

dataNoRunsPVDF <- read.csv("datasets/doeAnalysis/1cont2disc3levelText.csv")
dataNoRunsPVDF$Result[dataNoRunsPVDF$Membrane == "PVDF"] <- NA
set.seed(123)
results <- doeRun(dataNoRunsPVDF, options)

test_that("57.2 Discrete factor with 3 levels, one without runs (manual low/high) stays a factor with 1 df", {
  expect_identical(results[["status"]], "complete")
  expect_equal(membraneDf(results), 1)
  errorDf <- results[["results"]][["Result"]][["collection"]][["Result_tableAnova"]][["data"]]
  errorDf <- as.numeric(Filter(function(row) row[["terms"]] == "Error", errorDf)[[1]][["df"]])
  expect_equal(errorDf, 12)
})

test_that("57.3 Discrete factor with 3 levels, one without runs - no effect, footnote names the level without runs", {
  coefTable <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]]
  membraneRow <- Filter(function(row) row[["terms"]] == "Membrane1", coefTable[["data"]])[[1]]
  expect_identical(membraneRow[["effects"]], "")
  footnotes <- vapply(coefTable[["footnotes"]], function(note) note[["text"]], character(1))
  expect_true(any(grepl("left out of the model: Membrane (PVDF).", footnotes, fixed = TRUE)))
})

### Discrete Predictor Levels legend with two discrete factors of more than 2 levels, model terms not in list order ####
# Each legend row must name the level of its own coefficient (sum-to-zero contrast k belongs to level k)
legendData <- expand.grid(Material = c("aluminium", "brass", "steel"), Machine = c("lathe", "mill", "press"), replicate = 1:2,
                          stringsAsFactors = FALSE)
legendData$Result <- c(aluminium = 0, brass = 1, steel = 2)[legendData$Material] +
  c(lathe = 0, mill = 10, press = 20)[legendData$Machine] + rep(c(-0.1, 0.05, 0.1, -0.05), length.out = nrow(legendData))
legendData$replicate <- NULL

options <- doeOptions("factorial", response = "Result", discrete = c("Material", "Machine"))
options$highestOrder <- FALSE
options$tableAlias <- FALSE
options$modelTerms <- list(
  list(components = "Machine"),
  list(components = "Material")
)

for (codeFactors in c(TRUE, FALSE)) {
  options$codeFactors <- codeFactors
  set.seed(123)
  results <- doeRun(legendData, options)

  test_that(paste0("57.4 Discrete Predictor Levels legend follows the coefficients (codeFactors = ", codeFactors, ")"), {
    legend <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficientsLegend"]][["data"]]
    legendLevels <- setNames(vapply(legend, function(row) row[["factorLevel"]], character(1)),
                             vapply(legend, function(row) row[["factorName"]], character(1)))
    expect_equal(legendLevels, c(Machine1 = "lathe", Machine2 = "mill", Material1 = "aluminium", Material2 = "brass"))
    # Machine1 is the lathe deviation from the mean (0 - 10), Material1 the aluminium deviation (0 - 1)
    coefs <- results[["results"]][["Result"]][["collection"]][["Result_tableCoefficients"]][["data"]]
    coefs <- setNames(vapply(coefs, function(row) row[["coef"]], numeric(1)), vapply(coefs, function(row) row[["terms"]], character(1)))
    expect_equal(unname(round(coefs[c("Machine1", "Material1")])), c(-10, -1))
  })
}

# Aliased contrasts and coding-independent ANOVA (jasp-stats/INTERNAL-jasp#3377, #3178) ####

# ANOVA rows by source; sources without indentation and with ":" between the variables of an interaction
doeAnovaSources <- function(results, dep) {
  rows <- results[["results"]][[dep]][["collection"]][[paste0(dep, "_tableAnova")]][["data"]]
  data.frame(
    source = vapply(rows, function(row) gsub("^:|:$", "", gsub("[^A-Za-z0-9]+", ":", row[["terms"]])), character(1)),
    df     = vapply(rows, function(row) as.numeric(row[["df"]]), numeric(1)),
    ss     = vapply(rows, function(row) as.numeric(row[["adjss"]]), numeric(1))
  )
}
doeSummaryFootnotes <- function(results, dep) {
  table <- results[["results"]][[dep]][["collection"]][[paste0(dep, "_tableSummary")]]
  vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
}

## Discrete factors with a level that only occurs at the center points ####
# Plasma etch data with the factors entered as discrete factors with levels -1, 0 and 1. Level 0 only occurs in the 4
# center runs, where all factors are 0, so the level-0 contrasts of the factors are aliased with each other. Only these
# contrasts are dropped, not the whole terms: the model is the factorial model plus one center point contrast.
etchDataDiscrete <- data.frame(lapply(etchData[etchTerms], factor), EtchRate = etchData$EtchRate)
etchTwoWayTerms  <- c(etchTerms, vapply(combn(etchTerms, 2, simplify = FALSE), paste, character(1), collapse = ":"))
etchSsOptions    <- function(ssType, ...) {
  options <- etchOptions(...)
  options$sumOfSquaresType <- ssType
  options
}

set.seed(123)
resultsEtchDiscrete      <- doeRun(etchDataDiscrete, etchSsOptions("type2", discrete = etchTerms, coded = FALSE))
resultsEtchDiscreteCoded <- doeRun(etchDataDiscrete, etchSsOptions("type2", discrete = etchTerms, coded = TRUE))
resultsEtchDiscreteIII   <- doeRun(etchDataDiscrete, etchSsOptions("type3", discrete = etchTerms, coded = FALSE))

test_that("58.1 Discrete factors with a shared center level keep their estimable contrasts", {
  anova     <- doeAnovaSources(resultsEtchDiscrete, "EtchRate")
  centerFit <- stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2 + I(Gap == 0), data = etchData)
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(11, 8))
  expect_equal(anova[["ss"]][anova[["source"]] == "Error"], sum(stats::residuals(centerFit)^2))
  # each factorial term has 1 df and the SS of a -1/+1 term in 16 factorial runs: 16 * (effect / 2)^2
  terms <- anova[match(etchTwoWayTerms, anova[["source"]]), ]
  expect_equal(terms[["df"]], rep(1, 10))
  expect_equal(terms[["ss"]], 4 * etchMinitabEffects^2)
})

test_that("58.2 Discrete factors with a shared center level - coded and uncoded ANOVA are identical", {
  expect_equal(doeAnovaSources(resultsEtchDiscreteCoded, "EtchRate"), doeAnovaSources(resultsEtchDiscrete, "EtchRate"))
})

test_that("58.3 Discrete factors with a shared center level - aliased contrasts are left out and named in footnotes", {
  coefs <- resultsEtchDiscrete[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]][["data"]]
  expect_length(coefs, 12) # intercept, 2 Gap contrasts, 1 contrast of each other main effect and interaction
  notes <- doeSummaryFootnotes(resultsEtchDiscrete, "EtchRate")
  expect_true(any(grepl("Some contrasts of the following terms are aliased", notes) & grepl("Pressure, Flow, Power", notes)))
  expect_true(any(grepl("Gap, Pressure, Flow, Power. To estimate one effect per factor, enter these factors as continuous predictors.", notes, fixed = TRUE)))
  expect_false(any(grepl("were removed", notes)))
})

test_that("58.4 Discrete factors with a shared center level - Type III sums of squares fall back to Type II with a footnote", {
  anovaFootnotes <- function(results) {
    table <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableAnova"]]
    vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
  }
  collection <- resultsEtchDiscreteIII[["results"]][["EtchRate"]][["collection"]]
  expect_null(collection[["EtchRate_tableAnova"]][["error"]])
  expect_equal(doeAnovaSources(resultsEtchDiscreteIII, "EtchRate"), doeAnovaSources(resultsEtchDiscrete, "EtchRate"))
  # the sums of squares footnote is followed by the note on the units of the ANOVA
  footnotes <- anovaFootnotes(resultsEtchDiscreteIII)
  expect_true(any(startsWith(footnotes, "Type II sums of squares instead of the selected Type III: Type III sums of squares are not available when some coefficients are aliased.")))
  expect_false(any(startsWith(footnotes, "Type III sums of squares.")))
  # Type II selected: the usual footnote only
  expect_true(any(startsWith(anovaFootnotes(resultsEtchDiscrete), "Type II sums of squares.")))
  expect_length(collection[["EtchRate_tableCoefficients"]][["data"]], 12)
})

## Interaction with one aliased contrast ####
# A is constant within level c of F, so only one contrast of A x F is aliased; the term keeps the other (1 df).
afData <- data.frame(
  F = rep(c("a", "b", "c"), each = 4),
  A = c(-1, 1, -1, 1, -1, 1, -1, 1, -1, -1, -1, -1),
  y = c(12.1, 15.9, 11.7, 16.4, 11.2, 14.8, 11.9, 15.1, 12.6, 13.3, 12.9, 13.1)
)

test_that("58.5 Partially aliased interaction keeps its estimable contrast", {
  options <- doeOptions("factorial", response = "y", discrete = "F", continuous = "A")
  options$codeFactors                <- FALSE
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$sumOfSquaresType           <- "type2"
  options$modelTerms <- list(list(components = "A"), list(components = "F"), list(components = c("A", "F")))
  set.seed(123)
  results <- doeRun(afData, options)
  # type II references from nested models: SS and df are the differences in residual SS and residual df
  fitRef <- function(formula) stats::lm(formula, data = afData)
  nested <- function(smaller, larger) c(df = smaller$df.residual - larger$df.residual, ss = stats::deviance(smaller) - stats::deviance(larger))
  ref <- rbind(nested(fitRef(y ~ F), fitRef(y ~ A + F)),
               nested(fitRef(y ~ A), fitRef(y ~ A + F)),
               nested(fitRef(y ~ A + F), fitRef(y ~ A * F)))
  anova <- doeAnovaSources(results, "y")
  terms <- anova[match(c("A", "F", "A:F"), anova[["source"]]), ]
  expect_equal(terms[["df"]], unname(ref[, "df"]))
  expect_equal(terms[["df"]][3], 1)
  expect_equal(terms[["ss"]], unname(ref[, "ss"]))
  notes <- doeSummaryFootnotes(results, "y")
  expect_true(any(grepl("Some contrasts of the following terms are aliased", notes)))
  expect_false(any(grepl("enter these factors as continuous predictors", notes)))
})

## ANOVA in uncoded units equals the coded one ####
# The factorial ANOVA uses the continuous predictors in coded units, whatever units the results are shown in.

test_that("59.1 Uncoded ANOVA with a continuous predictor with many values equals the coded one (jasp-stats/INTERNAL-jasp#3178)", {
  options <- doeOptions("factorial", response = "contNormal", discrete = "facExperim", continuous = "contcor1")
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- TRUE
  options$order                      <- 2
  anova <- lapply(c(uncoded = FALSE, coded = TRUE), function(coded) {
    options$codeFactors <- coded
    set.seed(123)
    doeAnovaSources(doeRun("debug.csv", options), "contNormal")
  })
  expect_equal(anova[["uncoded"]], anova[["coded"]])
  expect_equal(anova[["uncoded"]][["df"]][anova[["uncoded"]][["source"]] %in% c("Model", "Error")], c(3, 96))
})

test_that("59.2 Uncoded ANOVA of continuous predictors with center points equals the coded one", {
  anova <- doeAnovaSources(resultsEtchUncoded, "EtchRate")
  expect_equal(anova, doeAnovaSources(resultsEtchCoded, "EtchRate"))
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(10, 9))
})

## Aliased contrasts: coefficients, predictions and the fit of the ANOVA ####

doeTable    <- function(results, dep, name) results[["results"]][[dep]][["collection"]][[paste0(dep, "_", name)]]
doeFootnotes <- function(table) vapply(table[["footnotes"]], function(footnote) footnote[["text"]], character(1))
doeTestOptions <- function(dependent, continuous, discrete, terms, coded = FALSE, ssType = "type2") {
  options <- doeOptions("factorial", response = dependent, discrete = discrete, continuous = continuous)
  options$codeFactors                <- coded
  options$codeFactorsMethod          <- "automatic"
  options$highestOrder               <- FALSE
  options$sumOfSquaresType           <- ssType
  options$modelTerms                 <- lapply(terms, function(x) list(components = x))
  options
}
afTerms <- list("A", "F", c("A", "F"))

test_that("60.1 Coefficients that depend on the order of the factor levels are not shown", {
  # A x F with one aliased contrast: each coefficient changes when the levels of F are reordered (e.g. A 1.7 vs 2.125)
  for (levelOrder in list(c("a", "b", "c"), c("b", "a", "c"))) {
    data <- transform(afData, F = factor(F, levels = levelOrder))
    set.seed(123)
    results   <- doeRun(data, doeTestOptions("y", "A", "F", afTerms))
    coefTable <- doeTable(results, "y", "tableCoefficients")
    expect_true(all(is.na(doeTableColumn(coefTable, "coef"))), label = paste(levelOrder, collapse = ""))
    expect_true(all(is.na(doeTableColumn(coefTable, "effects"))))
    expect_true(any(grepl("Values left empty depend on which aliased contrasts are left out", doeFootnotes(coefTable), fixed = TRUE)))
    equation <- doeTable(results, "y", "tableEquation")
    expect_length(equation[["data"]], 0)
    expect_true(any(grepl("the coefficients of the equation are not unique", doeFootnotes(equation), fixed = TRUE)))
  }
  # Interaction-only specifications are now rejected, even if individual coefficients were previously estimable.
  data <- data.frame(A = c(0, 2, 2, 0, 0, 2, 2, 0), F = c("a", "a", "b", "c", "a", "a", "b", "c"), y = c(10, 12, 15, 17, 10.3, 11.8, 15.1, 16.6))
  set.seed(123)
  results <- doeRun(data, doeTestOptions("y", "A", "F", list(c("A", "F"))))
  expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
})

test_that("60.2 Partial aliasing with Type I sums of squares", {
  set.seed(123)
  results <- doeRun(etchDataDiscrete, etchSsOptions("type1", discrete = etchTerms, coded = FALSE))
  anova   <- doeAnovaSources(results, "EtchRate")
  ref     <- stats::anova(stats::lm(EtchRate ~ (Gap + Pressure + Flow + Power)^2, data = etchDataDiscrete))
  terms   <- anova[match(etchTwoWayTerms, anova[["source"]]), ]
  expect_equal(terms[["ss"]], ref[["Sum Sq"]][1:10])
  expect_equal(terms[["df"]], ref[["Df"]][1:10])
  expect_equal(anova[["df"]][anova[["source"]] %in% c("Model", "Error")], c(11, 8))
})

test_that("60.3 Interaction-only models are rejected in both display units", {
  data <- data.frame(A = c(0, 2, 2, 0), F = c("a", "a", "b", "c"), y = c(10, 12, 15, 17))
  for (coded in c(FALSE, TRUE)) {
    results <- doeRun(data, doeTestOptions("y", "A", "F", list(c("A", "F")), coded = coded, ssType = "type1"))
    expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
    expect_length(doeTable(results, "y", "tableAnova")[["data"]], 0)
  }
})

test_that("60.4 An interaction missing one main effect gives an explanatory error", {
  results <- doeRun(etchDataUncoded, doeTestOptions("EtchRate", c("Gap", "Power"), character(0), list("Gap", c("Gap", "Power")), ssType = "type3"))
  expect_match(doeTable(results, "EtchRate", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms: Power", fixed = TRUE)
  expect_length(doeTable(results, "EtchRate", "tableAnova")[["data"]], 0)
})

test_that("60.5 Changing units cannot expose a different aliased interaction-only fit", {
  data <- data.frame(A = c(0, 2, 2, 0, 0, 2, 2, 0), F = c("a", "a", "b", "c", "a", "a", "b", "c"), y = c(10, 12, 15, 17, 10.3, 11.8, 15.1, 16.6))
  for (coded in c(FALSE, TRUE)) {
    results <- doeRun(data, doeTestOptions("y", "A", "F", list(c("A", "F")), coded = coded))
    expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
    expect_length(doeTable(results, "y", "tableCoefficients")[["data"]], 0)
  }
})

test_that("60.28 Type III sums of squares fall back to Type II for a partially aliased interaction, in coded and uncoded units", {
  # only one contrast of A x F is aliased (see 58.5); the result is the Type II table, with the footnote
  for (coded in c(FALSE, TRUE)) {
    set.seed(123)
    type3 <- doeRun(afData, doeTestOptions("y", "A", "F", afTerms, coded = coded, ssType = "type3"))
    set.seed(123)
    type2 <- doeRun(afData, doeTestOptions("y", "A", "F", afTerms, coded = coded, ssType = "type2"))
    expect_null(doeTable(type3, "y", "tableAnova")[["error"]])
    expect_equal(doeAnovaSources(type3, "y"), doeAnovaSources(type2, "y"))
    expect_true(any(startsWith(doeFootnotes(doeTable(type3, "y", "tableAnova")), "Type II sums of squares instead of the selected Type III")))
    expect_false(any(grepl("instead of the selected", doeFootnotes(doeTable(type2, "y", "tableAnova")))))
  }
})

test_that("60.6 Saturated model: sequential sums of squares are labelled Type I, also with aliasing and Type III", {
  etchFour  <- c(as.list(etchTerms), combn(etchTerms, 2, simplify = FALSE), combn(etchTerms, 3, simplify = FALSE), list(etchTerms))
  set.seed(123)
  saturated <- doeRun(etchData[1:16, ], doeTestOptions("EtchRate", etchTerms, character(0), etchFour, ssType = "type3"))
  expect_true(any(startsWith(doeFootnotes(doeTable(saturated, "EtchRate", "tableAnova")), "Type I (sequential) sums of squares, whatever type is selected")))
  set.seed(123)
  aliased <- doeRun(afData[c(1, 2, 5, 6, 9), ], doeTestOptions("y", "A", "F", afTerms, ssType = "type3"))
  expect_null(doeTable(aliased, "y", "tableAnova")[["error"]]) # no Type III error: no type but Type I is shown anyway
  expect_true(any(startsWith(doeFootnotes(doeTable(aliased, "y", "tableAnova")), "Type I (sequential) sums of squares, whatever type is selected")))
})

test_that("60.7 Fully aliased terms are removed with a footnote", {
  # half fraction: C = A x B
  data   <- data.frame(A = rep(c(-1, 1, -1, 1), 2), B = rep(c(-1, -1, 1, 1), 2), y = c(5, 7, 6, 9, 5.5, 7.4, 6.2, 8.7))
  data$C <- data$A * data$B
  set.seed(123)
  results <- doeRun(data, doeTestOptions("y", c("A", "B", "C"), character(0), list("A", "B", "C", c("A", "B"))))
  expect_true(any(grepl("^The following aliased terms were removed; their effects are assumed to be zero: A[^,]+B \\(aliased with C\\)[.]$",
                        doeSummaryFootnotes(results, "y"))))
  expect_false("A:B" %in% doeAnovaSources(results, "y")[["source"]])

  # factors in real units: the partner is still only C (the uncoded columns are also combinations of the intercept and main effects)
  real <- transform(data, A = 15 + 5 * A, B = 150 + 50 * B, C = 6 + C)
  set.seed(123)
  results <- doeRun(real, doeTestOptions("y", c("A", "B", "C"), character(0), list("A", "B", "C", c("A", "B"))))
  expect_true(any(grepl("zero: A[^,]+B \\(aliased with C\\)[.]$", doeSummaryFootnotes(results, "y"))))

  # a squared term of a two-level factor is aliased with the intercept
  twoLevel <- lm(y ~ A + I(A^2), data = data.frame(A = c(-1, 1, -1, 1), y = c(1, 3, 1.2, 2.9)))
  expect_identical(jaspQualityControl:::.doeAliasedWith(twoLevel, "I(A^2)"), "the intercept")

  # 2^(4-1) with D = A x B x C and all two-factor interactions: three of them are aliased with another
  fraction   <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  fraction$D <- fraction$A * fraction$B * fraction$C
  fraction$y <- c(8.9, 12.1, 9.7, 14.2, 7.4, 10.6, 9.1, 15.0)
  twoFactor  <- combn(c("A", "B", "C", "D"), 2, simplify = FALSE)
  set.seed(123)
  results <- doeRun(fraction, doeTestOptions("y", c("A", "B", "C", "D"), character(0), c(as.list(c("A", "B", "C", "D")), twoFactor)))
  expect_true(any(grepl("their effects are assumed to be zero: B[^,]+C \\(aliased with A[^,]+D\\), B[^,]+D \\(aliased with A[^,]+C\\), C[^,]+D \\(aliased with A[^,]+B\\)[.]$",
                        doeSummaryFootnotes(results, "y"))))
})

## Response optimizer and predictions with aliased contrasts ####
etchAliasedOptimizerOptions <- function(terms = etchTerms, manual = NULL) {
  options <- etchSsOptions("type2", discrete = terms, coded = FALSE)
  options$modelTerms <- lapply(c(as.list(terms), combn(terms, 2, simplify = FALSE)), function(x) list(components = x))
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "target", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 700, responseOptimizerUpperBound = 1100, responseOptimizerWeight = 1,
                                                  variable = "EtchRate"))
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$optimizationIntervals         <- TRUE
  if (!is.null(manual)) {
    options$optimizationPlotCustomParameters      <- TRUE
    options$optimizationPlotCustomParameterValues <- lapply(names(manual), function(v) list(value = manual[[v]], variable = v))
  }
  options
}
etchRunSettings <- unique(apply(etchDataDiscrete[etchTerms], 1, paste, collapse = "/"))

test_that("60.8 Response optimizer only considers settings with a unique prediction", {
  # most combinations of the -1/0/1 levels were never run and have no unique prediction; their predictions also
  # change with the order of the model terms
  solutions <- lapply(list(etchTerms, rev(etchTerms)), function(terms) {
    set.seed(123)
    results  <- doeRun(etchDataDiscrete, etchAliasedOptimizerOptions(terms))
    solution <- results[["results"]][["tableRoSolution"]]
    expect_true(any(grepl("These settings are left out", doeFootnotes(solution), fixed = TRUE)))
    row <- solution[["data"]][[1]]
    list(setting = paste(unlist(row[etchTerms]), collapse = "/"), fit = row[["EtchRate_fit"]])
  })
  expect_true(solutions[[1]][["setting"]] %in% etchRunSettings)
  expect_equal(solutions[[1]], solutions[[2]], tolerance = 1e-3)
})

test_that("60.9 Prediction table leaves out the response at a setting without a unique prediction", {
  manual <- list(Gap = "1", Pressure = "0", Flow = "1", Power = "0") # never run
  set.seed(123)
  results    <- doeRun(etchDataDiscrete, etchAliasedOptimizerOptions(manual = manual))
  prediction <- results[["results"]][["plotRo"]][["collection"]][["plotRo_predictionTable"]]
  expect_true(is.na(doeTableColumn(prediction, "fit")))
  expect_true(any(grepl("the data cannot estimate the response at these settings", doeFootnotes(prediction), fixed = TRUE)))
})

test_that("60.10 Contour plot with aliased contrasts in its slice gives an error", {
  set.seed(5)
  data   <- data.frame(F = rep(c("a", "b", "c"), each = 4), A = c(-1, -1, -1, -1, -1, 1, -1, 1, -1, 1, -1, 1), B = rep(c(-1, -1, 1, 1), 3))
  data$y <- round(10 + data$A + data$B + stats::rnorm(12, 0, 0.3), 2)
  options <- doeTestOptions("y", c("A", "B"), "F", list("A", "B", "F", c("A", "F")))
  options$contourSurfacePlot          <- TRUE
  options$contourSurfacePlotVariables <- c("A", "B")
  set.seed(123)
  results <- doeRun(data, options)
  plots   <- results[["results"]][["y"]][["collection"]][["y_contourSurfacePlot"]][["collection"]]
  expect_match(plots[[1]][["error"]][["errorMessage"]], "some contrasts of the model are aliased")
})

test_that("60.11 ANOVA identifies coded tests in both coefficient displays", {
  for (coded in c(FALSE, TRUE)) {
    results <- doeRun(etchDataUncoded, etchOptions(continuous = etchTerms, coded = coded))
    expect_true(any(grepl("ANOVA tests use coded units.", doeFootnotes(doeTable(results, "EtchRate", "tableAnova")), fixed = TRUE)))
  }
})

test_that("60.12 Coded and uncoded fits are compared as models, not by their fit to the response", {
  # a response exactly linear in Gap fits Gap + Gap:Power and its coded version equally well (same rank and RSS), but
  # the two are different models
  data <- transform(etchDataUncoded, EtchRate = 500 + 300 * Gap)
  fitU <- stats::lm(EtchRate ~ Gap + Gap:Power, data = data)
  fitC <- stats::lm(EtchRate ~ Gap + Gap:Power, data = etchData)
  expect_equal(fitU$rank, fitC$rank)
  expect_false(jaspQualityControl:::.doeSameColumnSpace(stats::model.matrix(fitU), stats::model.matrix(fitC)))
  expect_true(jaspQualityControl:::.doeSameColumnSpace(stats::model.matrix(stats::lm(EtchRate ~ Gap * Power, data = data)),
                                                       stats::model.matrix(stats::lm(EtchRate ~ Gap * Power, data = etchData))))
})

test_that("60.13 Estimability does not depend on the units of the predictors", {
  # A is constant within level c of F: the response at A = +1 and F = c has no unique prediction, at A = -1 it has
  for (unit in c(1, 1e6)) {
    data <- transform(afData, A = A * unit, F = factor(F))
    contrasts(data[["F"]]) <- "contr.sum"
    fit  <- stats::lm(y ~ A * F, data = data)
    rows <- stats::model.matrix(stats::delete.response(stats::terms(fit)),
                                data.frame(A = c(1, -1) * unit, F = factor("c", levels = levels(data[["F"]]))),
                                contrasts.arg = fit[["contrasts"]])
    expect_equal(unname(jaspQualityControl:::.doeEstimable(fit, rows)), c(FALSE, TRUE), label = paste("unit", unit))
  }
})

test_that("60.14 Optimizer falls back to a start point with a unique prediction", {
  # A is constant (-1) within level c of F, so at F = c only A = -1 has a unique prediction. All desirabilities are 0
  # (predictions below the lower bound), so the search stays at its first start point A = +1, which has none.
  data <- transform(afData, F = factor(F))
  contrasts(data[["F"]]) <- "contr.sum"
  models <- list(fits = list(y = stats::lm(y ~ A * F, data = data)), dataset = data, blocks = "", covariates = "")
  roOptionsDf <- data.frame(variable = "y", responseOptimizerGoal = "maximize", responseOptimizerLowerBound = 20,
                            responseOptimizerTarget = 25, responseOptimizerUpperBound = 30, responseOptimizerWeight = 1,
                            responseOptimizerImportance = 1)
  startPoints <- matrix(c(1, -1), ncol = 1, dimnames = list(NULL, "A"))
  result <- jaspQualityControl:::.doeOptimizeContinuous(startPoints, lower = c(A = -1), upper = c(A = 1), continuousPredictors = "A",
                                                        discretePredictors = "F", currentDiscreteLevels = factor("c", levels = levels(data[["F"]])),
                                                        models = models, dependent = "y", roOptionsDf = roOptionsDf, responseScale = c(y = 1))
  expect_equal(unname(result[["par"]]), -1)
  expect_equal(result[["value"]], 0)
})

test_that("60.15 Response optimizer shows an error when no setting has a unique prediction averaged over the blocks", {
  # hard-to-change factor A, held constant within blocks: a block contrast is aliased with A, so averaged over the
  # blocks no setting of A has a unique prediction
  data <- data.frame(Block = factor(rep(1:4, each = 4)), A = rep(c(-1, 1), each = 8), B = rep(c(-1, 1), 8))
  data$y <- c(10.2, 12.1, 9.8, 12.4, 10.9, 12.6, 10.4, 13.1, 14.8, 18.9, 15.3, 19.2, 14.1, 18.4, 15.0, 19.6)
  options <- doeTestOptions("y", c("A", "B"), character(0), list("A", "B", c("A", "B")))
  options <- doeSet(options, blocks = "Block")
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "maximize", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1, responseOptimizerWeight = 1,
                                                  variable = "y"))
  options$optimizationIntervals <- TRUE
  set.seed(123)
  results <- doeRun(data, options)
  expect_identical(results[["status"]], "complete")
  notEstimable <- "The response optimizer cannot be used with this model"
  expect_match(results[["results"]][["tableRoSolution"]][["error"]][["errorMessage"]], notEstimable)
  expect_match(results[["results"]][["tableRoPrediction"]][["error"]][["errorMessage"]], notEstimable)
  expect_match(results[["results"]][["plotRo"]][["collection"]][["plotRo_plot"]][["error"]][["errorMessage"]], notEstimable)
  expect_length(doeTable(results, "y", "tableAnova")[["data"]], 11) # the analysis itself is unaffected
})

test_that("60.16 Effect plots without any unique effect show an error", {
  options <- etchSsOptions("type2", discrete = etchTerms, coded = FALSE)
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- doeRun(etchDataDiscrete, options)
  collection <- results[["results"]][["EtchRate"]][["collection"]]
  expect_match(collection[["EtchRate_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  expect_match(collection[["EtchRate_normalEffectsPlot"]][["error"]][["errorMessage"]], "No effects to plot")
})

test_that("60.17 Effect plots show an error when only a covariate has a unique estimate", {
  # the covariate keeps a unique estimate, but it is left out of the effect plots, so no effect is left to plot
  data     <- etchDataDiscrete
  set.seed(7)
  data$Cov <- round(stats::rnorm(nrow(data)), 2)
  options <- etchSsOptions("type2", discrete = etchTerms, coded = FALSE)
  options <- doeSet(options, covariates = "Cov")
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- doeRun(data, options)
  collection <- results[["results"]][["EtchRate"]][["collection"]]
  expect_match(collection[["EtchRate_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  expect_match(collection[["EtchRate_normalEffectsPlot"]][["error"]][["errorMessage"]], "No effects to plot")
})

# factor A held constant within blocks (as in 60.15): the optimizer finds no setting with a unique prediction
blockedAData   <- data.frame(Block = factor(rep(1:4, each = 4)), A = rep(c(-1, 1), each = 8), B = rep(c(-1, 1), 8))
blockedAData$y <- c(10.2, 12.1, 9.8, 12.4, 10.9, 12.6, 10.4, 13.1, 14.8, 18.9, 15.3, 19.2, 14.1, 18.4, 15.0, 19.6)
blockedAOptions <- function() {
  options <- doeTestOptions("y", c("A", "B"), character(0), list("A", "B", c("A", "B")))
  options <- doeSet(options, blocks = "Block")
  options$responsesResponseOptimizer <- list(list(responseOptimizerGoal = "maximize", responseOptimizerImportance = 1, responseOptimizerLowerBound = 0,
                                                  responseOptimizerTarget = 0.5, responseOptimizerUpperBound = 1, responseOptimizerWeight = 1,
                                                  variable = "y"))
  options
}

test_that("60.18 Response optimizer without a solution keeps the settings table and shows no unchecked solution table", {
  options <- blockedAOptions()
  options$optimizationSolutionTable <- FALSE
  set.seed(123)
  results <- doeRun(blockedAData, options)
  expect_null(results[["results"]][["tableRoSolution"]])
  expect_null(results[["results"]][["tableRoSettings"]])

  options$optimizationSolutionTable <- TRUE
  set.seed(123)
  results <- doeRun(blockedAData, options)
  expect_length(results[["results"]][["tableRoSettings"]][["data"]], 1)
  expect_match(results[["results"]][["tableRoSolution"]][["error"]][["errorMessage"]], "The response optimizer cannot be used with this model")
})

test_that("60.19 Optimization plot with manual settings that have a unique prediction, although the optimizer found none", {
  # averaged over the blocks, the prediction is unique at A = 0 (the mean of A over the blocks), not at A = -1 or 1
  options <- blockedAOptions()
  options$optimizationPlot                      <- TRUE
  options$optimizationPlotCustomParameters      <- TRUE
  options$optimizationPlotCustomParameterValues <- list(list(variable = "A", value = "0"), list(variable = "B", value = "1"))
  options$optimizationIntervals                 <- TRUE
  set.seed(123)
  results <- doeRun(blockedAData, options)
  expect_match(results[["results"]][["tableRoPrediction"]][["error"]][["errorMessage"]], "The response optimizer cannot be used with this model")
  collection <- results[["results"]][["plotRo"]][["collection"]]
  expect_identical(collection[["plotRo_plot"]][["status"]], "complete")
  # reference: the same model without the A column, which is aliased with the blocks
  reference <- mean(stats::predict(stats::lm(y ~ Block + B + A:B, data = blockedAData),
                                   newdata = data.frame(Block = factor(1:4), A = 0, B = 1)))
  expect_equal(collection[["plotRo_predictionTable"]][["data"]][[1]][["fit"]], reference)
  # the reference is 15.7875 up to float noise, i.e. on a rounding boundary: round(reference, 3) is 15.787 or 15.788 depending on the platform
  expect_equal(collection[["plotRo_table"]][["data"]][[1]][["y fit"]], reference, tolerance = 1e-4)
})

test_that("60.20 Saturated model with aliased coefficients: Type III shows the sequential sums of squares of Type I", {
  # afData runs of 60.6: 5 runs, rank 5 (A is constant within level c of F, so one contrast of A x F is aliased)
  data      <- afData[c(1, 2, 5, 6, 9), ]
  resultsOf <- function(ssType) {
    set.seed(123)
    doeRun(data, doeTestOptions("y", "A", "F", afTerms, ssType = ssType))
  }
  results3 <- resultsOf("type3")
  expect_equal(doeTable(results3, "y", "tableAnova")[["data"]], doeTable(resultsOf("type1"), "y", "tableAnova")[["data"]])
  # sequential SS and df of the terms, from an independent fit
  reference <- suppressWarnings(stats::anova(stats::lm(y ~ A + F + A:F, data = data))) # warns about the perfect fit
  anova     <- doeAnovaSources(results3, "y")
  terms     <- anova[match(c("A", "F", "A:F"), anova[["source"]]), ]
  expect_equal(terms[["df"]], unname(reference[c("A", "F", "A:F"), "Df"]))
  expect_equal(terms[["ss"]], unname(reference[c("A", "F", "A:F"), "Sum Sq"]))
})


## Saturated designs: effect plots with Lenth's pseudo standard error ####

### Saturated 2^2 design ####
options <- doeOptions("factorial", response = "Response", continuous = c("Fac1", "Fac2"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableEquation <- TRUE
options$tableAlias <- TRUE
options$highestOrder <- FALSE
options$normalEffectsPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- list(
  list(components = "Fac1"),
  list(components = "Fac2"),
  list(components = c("Fac1", "Fac2"))
)
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_realDataExampleSaturated.csv", options)

test_that("61.1 Saturated design - Pareto Chart of Effects matches", {
  plot <- results[["results"]][["Response"]][["collection"]][["Response_plotPareto"]]
  expect_equal(plot[["title"]], "Pareto Chart of Effects (Lenth screening, \u03b1 = .05)")
  testPlot <- results[["state"]][["figures"]][[plot[["data"]]]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "pareto-chart-of-effects61")
})

test_that("61.2 Saturated design - Normal Plot of Effects matches", {
  plot <- results[["results"]][["Response"]][["collection"]][["Response_normalEffectsPlot"]]
  expect_equal(plot[["title"]], "Normal Plot of Effects (Lenth screening, \u03b1 = .05)")
  testPlot <- results[["state"]][["figures"]][[plot[["data"]]]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "normal-plot-of-effects61")
})

test_that("61.3 Saturated design - effects and Lenth's margin of error", {
  # effects 3.5, -6.5, -4.5: PSE = 1.5 * median(|effects|) = 6.75 (no effect exceeds 2.5 * s0), ME = t(0.975, 3 / 3) * PSE
  plotName <- results[["results"]][["Response"]][["collection"]][["Response_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(testPlot[["data"]][["t"]], c(3.5, 4.5, 6.5))
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 1) * 6.75)
})

test_that("61.4 Saturated design - ANOVA table results match", {
  # SS of each term = n * effect^2 / 4 = effect^2 (3.5, -6.5, -4.5); no error df
  table <- results[["results"]][["Response"]][["collection"]][["Response_tableAnova"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-anova")
})

test_that("61.5 Saturated design - Coded Coefficients table results match", {
  table <- results[["results"]][["Response"]][["collection"]][["Response_tableCoefficients"]]
  jaspTools::expect_snapshot_table(table, "saturated-design-coded-coefficients")
})

### Unreplicated 2^4 design (Montgomery, 2017, Example 6.2, filtration rate) ####
options <- doeOptions("factorial", response = "Rate", continuous = c("A", "B", "C", "D"))
options$codeFactors <- TRUE
options$codeFactorsMethod <- "automatic"
options$tableAlias <- TRUE
options$highestOrder <- TRUE
options$order <- 4
options$normalEffectsPlot <- TRUE
options$plotPareto <- TRUE
options$modelTerms <- lapply(unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE),
                             function(x) list(components = x))
set.seed(123)
results <- doeRun("datasets/doeAnalysis/doe_filtrationRate.csv", options)

test_that("62.1 Unreplicated 2^4 design - Lenth's margin of error and significant effects match Montgomery", {
  # Montgomery (2017), Section 6.5: PSE = 2.625, ME = t(0.975, 15 / 3) * PSE = 6.75; A, C, D, AC and AD are significant
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 5) * 2.625)

  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
  plotData <- results[["state"]][["figures"]][[plotName]][["obj"]][["data"]]
  expect_setequal(plotData[["fac"]][plotData[["significant"]] == "S"], c("A", "C", "D", "AC", "AD"))
  expect_equal(plotData[["value"]][match(c("A", "C", "D", "AC", "AD"), plotData[["fac"]])],
               c(21.625, 9.875, 14.625, -18.125, 16.625))
})

test_that("62.2 Unreplicated 2^4 design - normal plot ranks effects by value", {
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
  plotData <- results[["state"]][["figures"]][[plotName]][["obj"]][["data"]]
  expect_equal(plotData[["percentile"]], (rank(plotData[["value"]]) - 0.3) / (15 + 0.4))
  expect_equal(plotData[["fac"]][which.max(plotData[["percentile"]])], "A")
  expect_equal(plotData[["fac"]][which.min(plotData[["percentile"]])], "AC")
})

test_that("62.3 Unreplicated 2^4 design - same effects and margin of error in uncoded units", {
  filtrationData <- read.csv("datasets/doeAnalysis/doe_filtrationRate.csv")
  filtrationData <- transform(filtrationData, A = 10 + 5 * A, B = 200 + 50 * B) # uncoded units: A in 5/15, B in 150/250
  options$codeFactors <- FALSE
  results <- doeRun(filtrationData, options)
  plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 5) * 2.625)
  expect_equal(sort(testPlot[["data"]][["t"]], decreasing = TRUE)[1:5], c(21.625, 18.125, 16.625, 14.625, 9.875))
})

test_that("62.4 Lenth's pseudo standard error follows Lenth (1989)", {
  # s0 = 1.5 * median(|effects|) = 4.5; the 7 effects below 2.5 * s0 = 11.25 have median 2, so PSE = 3; 9 effects -> 3 df
  lenth <- jaspQualityControl:::.doeLenthMarginOfError(c(1, -2, 3, 4, -20, 30, 2, -3, 1))
  expect_equal(lenth[["pse"]], 3)
  expect_equal(lenth[["df"]], 3)
  expect_equal(lenth[["me"]], qt(0.975, 3) * 3)
  # strict inequality in the trimming step: s0 = 1.5, so 3.75 (= 2.5 * s0) is left out and PSE = 1.5 * median(0.5, 1),
  # while 3.7 is kept and PSE = 1.5 * median(0.5, 1, 3.7)
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(0.5, 1, 3.75))[["pse"]], 1.125)
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(0.5, 1, 3.7))[["pse"]], 1.5)
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(c(0, 0, 0, 5)))
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(c(1e-15, -1e-15, 2e-15, 10), zeroTolerance = 1e-12))
  expect_equal(jaspQualityControl:::.doeLenthMarginOfError(c(1e-15, -1e-15, 2e-15, 10))[["pse"]], 1.5e-15)
  expect_null(jaspQualityControl:::.doeLenthMarginOfError(numeric(0)))
})

saturatedPlotErrors <- function(data, options, dependent) {
  options$plotPareto <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results <- doeRun(data, options)
  collection <- results[["results"]][[dependent]][["collection"]]
  vapply(paste0(dependent, c("_plotPareto", "_normalEffectsPlot")),
         function(plot) collection[[plot]][["error"]][["errorMessage"]], character(1), USE.NAMES = FALSE)
}

saturatedFactorialOptions <- function(dependent, continuous = NULL, fixed = NULL, terms, codeFactors = TRUE) {
  options <- doeOptions("factorial", response = dependent)
  if (!is.null(continuous))
    options <- doeSet(options, continuous = continuous)
  if (!is.null(fixed))
    options <- doeSet(options, discrete = fixed)
  options$codeFactors <- codeFactors
  options$codeFactorsMethod <- "automatic"
  options$highestOrder <- FALSE
  options$modelTerms <- lapply(terms, function(x) list(components = x))
  options
}

test_that("62.5 Saturated model with a discrete factor of more than two levels gives a plot error (no Lenth's method)", {
  # Minitab draws no effect plots for saturated general full factorial models
  errors <- saturatedPlotErrors(data.frame(F = c("a", "b", "c"), y = c(1, 4, 2)),
                                saturatedFactorialOptions("y", fixed = "F", terms = list("F")), "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom). Lenth's method for assessing its effects applies to two-level factorial terms only, but the model has squared terms or terms of discrete factors with more than two levels.", 2))
})

test_that("62.6 Saturated full quadratic response surface model gives a plot error (no Lenth's method)", {
  # Minitab draws no effect plots for saturated response surface models
  options <- doeOptions("responseSurface", response = "y", continuous = c("A", "B"))
  options$codeFactors <- TRUE
  options$codeFactorsMethod <- "automatic"
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "fullQuadratic"
  options$modelTerms <- NULL
  errors <- saturatedPlotErrors(data.frame(A = c(-1, 0, 1, -1, 0, -1), B = c(-1, -1, -1, 0, 0, 1), y = c(1, 4, 2, 7, 5, 9)), options, "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom). Lenth's method for assessing its effects applies to two-level factorial terms only, but the model has squared terms or terms of discrete factors with more than two levels.", 2))
})

test_that("62.7 Saturated non-orthogonal designs do not use Lenth's method", {
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list("A", "B"))
  errors <- saturatedPlotErrors(data.frame(A = c(-1, 1, -1), B = c(-1, -1, 1), y = c(3, 7, 4)), options, "y")
  expect_identical(errors, rep("Lenth's method requires orthogonal two-level effects with equal precision.", 2))
})

test_that("62.8 Saturated interaction-only models are rejected before effect plots", {
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list(c("A", "B")), codeFactors = FALSE)
  options$plotPareto <- TRUE
  options$normalEffectsPlot <- TRUE
  results <- doeRun(data.frame(A = c(1, 2), B = c(3, 5), y = c(1, 4)), options)
  expect_match(doeTable(results, "y", "tableSummary")[["error"]][["errorMessage"]], "omits lower-order terms")
  expect_identical(doeTable(results, "y", "plotPareto")[["status"]], "error")
  expect_identical(doeTable(results, "y", "normalEffectsPlot")[["status"]], "error")
})

test_that("62.9 Saturated model with only one nonzero effect gives a plot error (PSE = 0)", {
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- 10 + 5 * data$A # all effects but A are 0 (up to rounding)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  errors <- saturatedPlotErrors(data, saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms), "y")
  expect_identical(errors, rep("The model is saturated (no error degrees of freedom) and Lenth's pseudo standard error of its effects is zero, so the effects cannot be assessed.", 2))
})

test_that("62.10 Effect plots without effects to plot give an error instead of failing", {
  # no coefficient of this model on the data of test 58.5 has a unique value, so nothing is plotted (aliasing error of #547)
  for (codeFactors in c(TRUE, FALSE)) {
    options <- saturatedFactorialOptions("y", "A", "F", terms = list("A", "F", c("A", "F")), codeFactors = codeFactors)
    expect_identical(saturatedPlotErrors(afData, options, "y"),
                     rep("No effects to plot: some contrasts of the model are aliased, so no effect has a unique estimate.", 2))
  }
})

test_that("62.11 Lenth's method with one very large effect", {
  # effects 1e9, 1, ..., 6: s0 = 6, the 6 effects below 15 have median 3.5, so PSE = 5.25 (not rounding error)
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- with(data, (1e9 * A + 1 * B + 2 * C + 3 * A * B + 4 * A * C + 5 * B * C + 6 * A * B * C) / 2)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  options <- saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms)
  options$plotPareto <- TRUE
  set.seed(123)
  results <- doeRun(data, options)
  plotName <- results[["results"]][["y"]][["collection"]][["y_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 7 / 3) * 5.25, tolerance = 1e-6)
})

test_that("62.12 Lenth's margin of error label keeps significant digits for small effects", {
  # effects 1e-4, ..., 7e-4: s0 = 6e-4, no effect above 2.5 * s0, so PSE = 6e-4 and ME = t(0.975, 7 / 3) * 6e-4 = 0.002258
  data <- expand.grid(A = c(-1, 1), B = c(-1, 1), C = c(-1, 1))
  data$y <- with(data, 10 + 1e-4 * (A + 2 * B + 3 * C + 4 * A * B + 5 * A * C + 6 * B * C + 7 * A * B * C) / 2)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C"), k, simplify = FALSE)), recursive = FALSE)
  options <- saturatedFactorialOptions("y", c("A", "B", "C"), terms = terms)
  options$plotPareto <- TRUE
  set.seed(123)
  results <- doeRun(data, options)
  plotName <- results[["results"]][["y"]][["collection"]][["y_plotPareto"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal(ggplot2::layer_data(testPlot, 2)[["yintercept"]], qt(0.975, 7 / 3) * 6e-4, tolerance = 1e-6)
  expect_identical(ggplot2::layer_data(testPlot, 3)[["label"]], "ME = 0.002258")
})

test_that("62.13 Lenth's method leaves out blocks and covariates", {
  # Montgomery's 2^4 with ABCD confounded with the blocks, or as a covariate (orthogonal to all terms): the 14 effects
  # up to the three-way interactions are as in 62.1. s0 = 1.5 * 2.875; the 10 effects below 2.5 * s0 have median 2.125,
  # so PSE = 3.1875 with 14 / 3 df
  filtrationData       <- read.csv("datasets/doeAnalysis/doe_filtrationRate.csv")
  filtrationData$Block <- ifelse(with(filtrationData, A * B * C * D) > 0, "I", "II")
  filtrationData$Cov   <- with(filtrationData, A * B * C * D)
  terms <- unlist(lapply(1:3, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE)
  for (nuisance in c("block", "covariate")) {
    options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"), terms = terms)
    options <- if (nuisance == "block") doeSet(options, blocks = "Block") else doeSet(options, covariates = "Cov")
    options$plotPareto        <- TRUE
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results    <- doeRun(filtrationData, options)
    collection <- results[["results"]][["Rate"]][["collection"]]
    pareto     <- results[["state"]][["figures"]][[collection[["Rate_plotPareto"]][["data"]]]][["obj"]]
    normal     <- results[["state"]][["figures"]][[collection[["Rate_normalEffectsPlot"]][["data"]]]][["obj"]]
    expect_equal(nrow(pareto[["data"]]), 14)
    expect_equal(ggplot2::layer_data(pareto, 2)[["yintercept"]], qt(0.975, 14 / 3) * 3.1875)
    expect_setequal(normal[["data"]][["fac"]][normal[["data"]][["significant"]] == "S"], c("A", "C", "D", "AC", "AD"))
  }
})

test_that("62.14 Effect plots of a model without effect terms give an error", {
  # forward selection enters no term, so only the intercept is left (and nothing is aliased)
  data    <- data.frame(A = rep(c(-1, 1), 4), B = rep(c(-1, -1, 1, 1), 2), y = c(10.1, 9.9, 10.0, 10.2, 9.8, 10.1, 10.0, 9.9))
  options <- saturatedFactorialOptions("y", c("A", "B"), terms = list("A", "B"))
  options <- doeSet(options, stepwiseMethod = "forward")
  expect_identical(saturatedPlotErrors(data, options, "y"), rep("There are no effects to plot.", 2))
})

test_that("62.15 Saturated model without unique effects: the effect plots are titled as plots of effects", {
  # the data of 62.10 with one run per setting: saturated (5 runs, rank 5), and as A is constant within level c of F,
  # no effect has a unique value
  data <- data.frame(F = c("a", "a", "b", "b", "c"), A = c(-1, 1, -1, 1, -1), y = c(12.1, 15.9, 11.2, 14.8, 12.6))
  for (codeFactors in c(TRUE, FALSE)) {
    options <- saturatedFactorialOptions("y", "A", "F", terms = list("A", "F", c("A", "F")), codeFactors = codeFactors)
    options$plotPareto        <- TRUE
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results    <- doeRun(data, options)
    collection <- results[["results"]][["y"]][["collection"]]
    expect_identical(collection[["y_plotPareto"]][["title"]], "Pareto Chart of Effects (Lenth screening, \u03b1 = .05)")
    expect_identical(collection[["y_normalEffectsPlot"]][["title"]], "Normal Plot of Effects (Lenth screening, \u03b1 = .05)")
    expect_match(collection[["y_plotPareto"]][["error"]][["errorMessage"]], "No effects to plot")
  }
})

test_that("62.16 Effect plots label the terms with decoded names when alias names are off", {
  # JASP decodes plot text only after the layout is made, so encoded names would take up the room of their encoded length
  options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"),
                                       terms = unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE))
  options$tableAlias        <- FALSE
  options$plotPareto        <- TRUE
  options$normalEffectsPlot <- TRUE
  set.seed(123)
  results    <- doeRun("datasets/doeAnalysis/doe_filtrationRate.csv", options)
  collection <- results[["results"]][["Rate"]][["collection"]]
  for (plotName in c("Rate_plotPareto", "Rate_normalEffectsPlot")) {
    labels <- results[["state"]][["figures"]][[collection[[plotName]][["data"]]]][["obj"]][["data"]][["fac"]]
    expect_true(all(c("A", "A✻C", "A✻B✻C✻D") %in% labels))
    expect_false(any(grepl("JASPColumn", labels)))
  }
})

test_that("62.17 Normal plot of effects draws its reference line only within the percent limits", {
  # pnorm() is exactly 1 far in the right tail, which the probit scale drew as a line along the top of the panel:
  # saturated (effects up to 21.6, PSE = 2.625) and with t-values (order 2, t up to 8.55)
  filtrationTerms <- unlist(lapply(1:4, function(k) combn(c("A", "B", "C", "D"), k, simplify = FALSE)), recursive = FALSE)
  for (order in c(4, 2)) {
    options <- saturatedFactorialOptions("Rate", c("A", "B", "C", "D"), terms = filtrationTerms[lengths(filtrationTerms) <= order])
    options$normalEffectsPlot <- TRUE
    set.seed(123)
    results  <- doeRun("datasets/doeAnalysis/doe_filtrationRate.csv", options)
    plotName <- results[["results"]][["Rate"]][["collection"]][["Rate_normalEffectsPlot"]][["data"]]
    line     <- ggplot2::layer_data(results[["state"]][["figures"]][[plotName]][["obj"]], 1)
    expect_equal(line[["y"]], stats::qnorm(c(0.0001, 0.9999))) # probit scale: the line ends at the percent limits
  }
})

# Response optimizer search (jasp-stats/INTERNAL-jasp#3388, #3389): the search starts from the design points. It used to stop at
# the first run with desirability 0 when no design point reaches the bounds, and it could stop short of the optimum at a kink of
# the desirability function.
optimizerSettings <- function(goal, importance, lower, target, upper, weight, variable) {
  list(responseOptimizerGoal = goal, responseOptimizerImportance = importance, responseOptimizerLowerBound = lower,
       responseOptimizerTarget = target, responseOptimizerUpperBound = upper, responseOptimizerWeight = weight, variable = variable)
}

optimizerRun <- function(file, options, responses) {
  options$responseOptimizerManualBounds <- TRUE
  options$responseOptimizerManualTarget <- TRUE
  options$responsesResponseOptimizer <- responses
  set.seed(123)
  results  <- doeRun(file, options)
  solution <- results[["results"]][["tableRoSolution"]]
  list(solution = solution[["data"]][[1]], footnotes = vapply(solution[["footnotes"]], function(f) f[["text"]], ""))
}

strengthOptimizerOptions <- function() {
  options <- doeTestOptions("Strength", c("InjPress", "InjTemp"), "Material", list("Material", "InjTemp", "InjPress"))
  options$codeFactors <- FALSE
  options
}

responseSurfaceOptimizerOptions <- function() {
  options <- doeOptions("responseSurface",
                        response = c("Syruploss", "Cost"),
                        discrete = "Nozzle",
                        continuous = c("Speed", "Pressure"))
  options$codeFactors <- FALSE
  options$squaredTermsCoded <- TRUE
  options$codeFactorsMethod <- "automatic"
  options$rsmPredefinedModel <- TRUE
  options$rsmPredefinedTerms <- "linearAndSquared"
  options
}

test_that("60.21 Response optimizer finds acceptable settings between the design points", {
  # none of the 8 design points has a Strength within [29.5, 30.5] (fits 21.5 to 37.8)
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample1.csv", strengthOptimizerOptions(),
                      list(optimizerSettings("target", 1, 29.5, 30, 30.5, 1, "Strength")))
  expect_gt(run$solution[["desi"]], 0.9)
  expect_equal(run$solution[["Strength_fit"]], 30, tolerance = 0.5 / 30)
  expect_false(any(grepl("No acceptable setting was found", run$footnotes, fixed = TRUE)))
})

test_that("60.22 Response optimizer finds acceptable settings between the design points with two responses", {
  # the grid maximum is 0.16, no design point has a composite desirability above 0
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample3.csv", responseSurfaceOptimizerOptions(),
                      list(optimizerSettings("minimize", 1, 0, -67, -1.508, 1, "Syruploss"),
                           optimizerSettings("maximize", 1, 103.1, 172, 200, 1, "Cost")))
  expect_gt(run$solution[["desi"]], 0.15)
})

test_that("60.23 Response optimizer reaches the optimum at the kink of a target desirability", {
  # the grid maximum is 0.9325 and a derivative-free search reaches 0.9338, L-BFGS-B alone stops at 0.9297
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample3.csv", responseSurfaceOptimizerOptions(),
                      list(optimizerSettings("minimize", 1, 0, -67, 50, 1, "Syruploss"),
                           optimizerSettings("target", 3, 50, 100, 150, 2, "Cost")))
  expect_gt(run$solution[["desi"]], 0.933)
})

test_that("60.24 Response optimizer notes that narrow feasible regions may be missed", {
  run <- optimizerRun("datasets/doeAnalysis/doe_realDataExample1.csv", strengthOptimizerOptions(),
                      list(optimizerSettings("target", 1, 200, 200.5, 201, 1, "Strength")))
  expect_equal(run$solution[["desi"]], 0)
  expect_true("No acceptable setting was found. Very narrow feasible regions may be missed by the numerical search." %in% run$footnotes)
})

test_that("60.25 Distance of predictions from the acceptable interval", {
  distance <- jaspQualityControl:::.doeOptimizerDistanceToBounds
  settings <- data.frame(variable = c("a", "b", "c"), responseOptimizerGoal = c("maximize", "minimize", "target"),
                         responseOptimizerLowerBound = c(10, NA, 10), responseOptimizerTarget = c(20, 5, 15),
                         responseOptimizerUpperBound = c(NA, 8, 20), responseOptimizerWeight = 1, responseOptimizerImportance = 1)
  scale <- c(a = 10, b = 10, c = 10)
  # inside the intervals, shrunk by 1% of the response range (0.1) at each used bound: distance 0
  expect_equal(distance(c(a = 15, b = 6, c = 15), settings, scale), 0)
  # a bound itself is not enough (the desirability is 0 there), it lies within the margin
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale), (0.1 / 10)^2)
  # squared gaps in units of the response range: a below 10.1, b above 7.9, c below 10.1
  expect_equal(distance(c(a = 5, b = 9, c = 5), settings, scale), ((10.1 - 5) / 10)^2 + ((9 - 7.9) / 10)^2 + ((10.1 - 5) / 10)^2)
  # the margin is a fraction of the response range: smaller, and none at all
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale, margin = 0.001), (0.01 / 10)^2)
  expect_equal(distance(c(a = 10, b = 6, c = 15), settings, scale, margin = 0), 0)
})

# y = x and z = x^2 fitted exactly on x = 0, 0.5, 1. y should be at least 0.9 (maximize) and z at most zUpper (minimize), so
# the acceptable settings are 0.9 < x < sqrt(zUpper) (composite desirability 0 at the ends)
narrowRegionOptimum <- function(zUpper, yLower = 0.9) {
  x <- c(0, 0.5, 1)
  data <- data.frame(x = x, y = x, z = x^2)
  models <- list(fits = list(y = stats::lm(y ~ x, data = data), z = stats::lm(z ~ x + I(x^2), data = data)),
                 dataset = data, blocks = "", covariates = "")
  roOptionsDf <- data.frame(variable = c("y", "z"), responseOptimizerGoal = c("maximize", "minimize"),
                            responseOptimizerLowerBound = c(yLower, NA), responseOptimizerTarget = c(1, 0),
                            responseOptimizerUpperBound = c(NA, zUpper), responseOptimizerWeight = 1, responseOptimizerImportance = 1)
  jaspQualityControl:::.doeOptimizeContinuous(matrix(x, ncol = 1, dimnames = list(NULL, "x")), lower = c(x = 0), upper = c(x = 1),
                                              continuousPredictors = "x", discretePredictors = "", currentDiscreteLevels = NULL,
                                              models = models, dependent = c("y", "z"), roOptionsDf = roOptionsDf,
                                              responseScale = c(y = 1, z = 1))
}

test_that("60.26 Response optimizer finds an acceptable region narrower than the feasibility margin", {
  # the region 0.9 < x < 0.9001 is narrower than 1% of the response range, which the search first keeps from the bounds
  result <- narrowRegionOptimum(zUpper = 0.9001^2)
  expect_lt(result[["value"]], 0) # the value is the negative composite desirability
  expect_gt(unname(result[["par"]]), 0.9)
  expect_lt(unname(result[["par"]]), 0.9001)
})

test_that("60.27 Response optimizer gives up promptly when no setting is acceptable", {
  # y >= 0.95 needs x > 0.95, z <= 0.8 needs x < 0.894: the retries with smaller margins end without a result
  elapsed <- system.time(result <- narrowRegionOptimum(zUpper = 0.8, yLower = 0.95))[["elapsed"]]
  expect_equal(result[["value"]], 0)
  expect_lt(elapsed, 10)
})



## VIF per coefficient (INTERNAL-jasp#3390, #3355) ####
# The VIF of a coefficient is 1 / (1 - R^2) of its model-matrix column on the other estimated columns, i.e. the diagonal of
# the inverse correlation matrix of those columns (independent reference below). It was empty when some coefficients were
# aliased and repeated the generalized VIF of the term on each of its coefficients.

vifReference <- function(fit) {
  isEstimated <- !is.na(stats::coef(fit)) & names(stats::coef(fit)) != "(Intercept)"
  vif <- rep(NA_real_, length(stats::coef(fit)))
  vif[isEstimated] <- diag(solve(stats::cor(stats::model.matrix(fit)[, isEstimated, drop = FALSE])))
  vif
}

test_that("63.1 VIF is one value per coefficient: multi-level factor, squared term and aliased column", {
  set.seed(1)
  toy <- data.frame(F = factor(rep(c("a", "b", "c"), 8)), X = rep(c(-1, 0, 1), each = 8), Z = rep(c(-1, 1), 12) + rnorm(24, sd = 0.3))
  contrasts(toy$F) <- "contr.sum"
  toy$y <- rnorm(24)
  fit <- stats::lm(y ~ F + X + I(X^2) + Z, data = toy)
  vif <- jaspQualityControl:::.getVIF(fit)
  expect_equal(vif, vifReference(fit))
  expect_true(is.na(vif[1])) # intercept
  expect_true(all(vif[-1] >= 1))
  expect_false(anyDuplicated(vif[-1]) > 0) # no generalized VIF repeated on the coefficients of F
  expect_equal(vif[names(stats::coef(fit)) == "I(X^2)"], 1 / (1 - summary(stats::lm(I(X^2) ~ F + X + Z, data = toy))$r.squared))

  toy$Zalias <- toy$X + toy$Z # aliased with X and Z: its coefficient is NA and it is left out of the VIF
  fitAliased <- stats::lm(y ~ X + Z + Zalias, data = toy)
  vifAliased <- jaspQualityControl:::.getVIF(fitAliased)
  expect_true(is.na(stats::coef(fitAliased)[["Zalias"]]))
  expect_true(is.na(vifAliased[4]))
  expect_equal(vifAliased[2:3], vifReference(fitAliased)[2:3])
  expect_equal(unname(vifAliased[2:3]), unname(jaspQualityControl:::.getVIF(stats::lm(y ~ X + Z, data = toy))[2:3]))

  # which of X, Z and Zalias lm() leaves out depends on the column order: the VIF of the coefficients in the alias relation
  # (not unique) changes with it, the VIF of a unique coefficient (W) does not
  toy$W <- rnorm(24)
  fitA <- stats::lm(y ~ X + Z + Zalias + W, data = toy)
  fitB <- stats::lm(y ~ Zalias + X + Z + W, data = toy)
  expect_equal(unname(jaspQualityControl:::.doeEstimableCoefficients(fitA)), c(TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(unname(jaspQualityControl:::.doeEstimableCoefficients(fitB)), c(TRUE, FALSE, FALSE, FALSE, TRUE))
  vifA <- jaspQualityControl:::.getVIF(fitA)
  vifB <- jaspQualityControl:::.getVIF(fitB)
  expect_equal(vifA[5], vifB[5])
  expect_gt(abs(vifA[2] - vifB[3]), 1e-3) # X
})

test_that("63.2 VIF is not available with a single column", {
  toy <- data.frame(x = c(1, 2, 3, 4, 6), y = c(1, 3, 2, 5, 4))
  expect_true(all(is.na(jaspQualityControl:::.getVIF(stats::lm(y ~ x, data = toy)))))
  expect_true(all(is.na(jaspQualityControl:::.getVIF(stats::lm(y ~ 1, data = toy)))))
})

# etch data with discrete -1/0/1 factors (the center points are the 0 level): interactions are partly aliased. Like the other
# values of the table, the VIF of a coefficient that is not unique depends on which aliased column lm() leaves out, so it is
# not shown; the VIF of a unique coefficient does not depend on it (INTERNAL-jasp#3390).
etchAliasedFootnotes <- function(table) vapply(table[["footnotes"]], function(note) note[["text"]], character(1))

# (a) only Gap is discrete and interacts with Pressure: Gap2:Pressure = (Gap1:Pressure - Pressure) / 2 on the runs, so
# Pressure and the Gap interaction are not unique, while Gap, Flow and Power are
etchPartiallyAliased <- function(labels) {
  data <- etchData
  data[["Gap"]] <- unname(labels[as.character(data[["Gap"]])])
  options <- etchOptions(continuous = c("Pressure", "Flow", "Power"), discrete = "Gap", coded = FALSE)
  options$modelTerms <- list(list(components = "Gap"), list(components = "Pressure"), list(components = "Flow"),
                             list(components = "Power"), list(components = c("Gap", "Pressure")))
  set.seed(123)
  results <- doeRun(data, options)
  table   <- results[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]
  data[["Gap"]] <- factor(data[["Gap"]])
  contrasts(data[["Gap"]]) <- "contr.sum"
  list(table = table, fit = stats::lm(EtchRate ~ Gap + Pressure + Flow + Power + Gap:Pressure, data = data))
}

test_that("63.3 VIF is shown for unique coefficients only when some coefficients are aliased", {
  for (labels in list(c("-1" = "-1", "0" = "0", "1" = "1"), c("-1" = "b", "0" = "a", "1" = "c"))) {
    partial <- etchPartiallyAliased(labels)
    fit     <- partial[["fit"]]
    isUnique <- unname(jaspQualityControl:::.doeEstimableCoefficients(fit))[!is.na(stats::coef(fit))]
    expect_true(anyNA(stats::coef(fit)))
    expect_equal(sum(!isUnique), 2) # Pressure and one Gap:Pressure column
    vif <- doeTableColumn(partial[["table"]], "vif")
    expect_length(vif, length(isUnique))
    expect_equal(is.na(vif), c(TRUE, !isUnique[-1])) # intercept and the coefficients that are not unique are empty
    expect_equal(vif[isUnique & !is.na(vif)], vifReference(fit)[!is.na(stats::coef(fit))][isUnique & !is.na(vif)])
    expect_true("VIF is calculated without the aliased coefficients." %in% etchAliasedFootnotes(partial[["table"]]))
  }
  # the VIF of Flow and Power does not depend on how the levels of Gap are labelled
  vifs  <- lapply(list(c("-1" = "-1", "0" = "0", "1" = "1"), c("-1" = "b", "0" = "a", "1" = "c")), function(labels) {
    table <- etchPartiallyAliased(labels)[["table"]]
    doeTableColumn(table, "vif")[doeTableTerms(table) %in% c("Flow", "Power")]
  })
  expect_equal(vifs[[1]], vifs[[2]])
  expect_false(anyNA(vifs[[1]]))
})

# (b) all four factors discrete with all two-way interactions: no coefficient is unique, so the VIF column is empty
etchDataAliased <- etchData
etchDataAliased[etchTerms] <- lapply(etchDataAliased[etchTerms], function(x) as.character(x))
set.seed(123)
resultsEtchAliased <- doeRun(etchDataAliased, etchOptions(discrete = etchTerms, coded = FALSE))
tableEtchAliased   <- resultsEtchAliased[["results"]][["EtchRate"]][["collection"]][["EtchRate_tableCoefficients"]]

test_that("63.4 VIF column is empty when no coefficient has a unique estimate", {
  expect_true(all(is.na(doeTableColumn(tableEtchAliased, "vif"))))
  expect_true(all(is.na(doeTableColumn(tableEtchAliased, "coef"))[-1]))
  footnotes <- etchAliasedFootnotes(tableEtchAliased)
  expect_true(any(startsWith(footnotes, "Some contrasts of the model are aliased. Values left empty")))
  expect_false(any(grepl("VIF is", footnotes, fixed = TRUE)))
})

test_that("63.5 VIF of the coded 2^4 design with center points matches the inverse correlation matrix", {
  vif <- etchTableColumn(resultsEtchCoded, "vif")
  expect_equal(vif, unname(vifReference(etchFitCoded)[-1]))
})
