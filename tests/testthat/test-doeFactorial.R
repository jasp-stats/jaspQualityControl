context("[Quality Control] DoE Factorial Design")

# Two-level factorial designs ####

## Basic tests #####

### Two factors full factorial (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 2
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c("A", "B")),
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c("a", "a")),
  list(levels = c("Row 0","Row 1"), name = "data 3", values = c("b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = "Row 0", name = "data 1", values = 4), # give design list, always two lists, number of values gives number of designs
                                list(levels = "Row 0", name = "data 2", values = 0))
options$selectedRow <- 0 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)


test_that("1.1 Two Factor Two Level Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "two-factor-two-level-factorial-design")
})

test_that("1.2 Two Factor Two Level Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "two-factor-two-level-design-summary")
})

### Five factors full factorial (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 5
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c("a", "a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c("b", "b", "b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c(8, 16, 32)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(0, 0, 0))
                                )
options$selectedRow <- 2 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("2.1 Five Factor Two Level Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-level-factorial-design")
})

test_that("2.1 Five Factor Two Level Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-level-design-summary")
})

### Five factors fractional factorial (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 5
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c("a", "a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c("b", "b", "b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c(8, 16, 32)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(0, 0, 0))
)
options$selectedRow <- 0 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("3.1 Five Factor Two Level Frac. Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-level-frac-factorial-design")
})

test_that("3.2 Five Factor Two Level Frac. Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-level-frac-design-summary")
})


### Nine factors highest factorial ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 9
options$categoricalVariables <- list(
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 1",
    values = c("A", "B", "C", "D", "E", "F", "G", "H", "J")
  ),
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 2",
    values = c("a", "a", "a", "a", "a", "a", "a", "a", "a")
  ),
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 3",
    values = c("b", "b", "b", "b", "b", "b", "b", "b", "b")
  )
)
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c(16, 32, 64, 128)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c(0, 0, 0, 0))
)
options$selectedRow <- 3 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("4.1 Nine Factor Two Level Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "nine-factor-two-level-factorial-design")
})

test_that("4.2 Nine Factor Two Level Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "nine-factor-two-level-design-summary")
})

### Nine factors smallest fractional factorial ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 9
options$categoricalVariables <- list(
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 1",
    values = c("A", "B", "C", "D", "E", "F", "G", "H", "J")
  ),
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 2",
    values = c("a", "a", "a", "a", "a", "a", "a", "a", "a")
  ),
  list(
    levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6", "Row 7", "Row 8"),
    name = "data 3",
    values = c("b", "b", "b", "b", "b", "b", "b", "b", "b")
  )
)
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c(16, 32, 64, 128)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c(0, 0, 0, 0))
)
options$selectedRow <- 0 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)


test_that("5.1 Nine Factor Two Level Frac. Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "nine-factor-two-level-frac-factorial-design")
})

test_that("5.2 Nine Factor Two Level Frac. Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "nine-factor-two-level-frac-design-summary")
})

## Center points ####


### One center point (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(4, 8) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$centerpoints <- 1
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("6.1 One Center Point Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-factorial-design")
})

test_that("6.2 One Center Point Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "one-center-point-design-summary")
})

### Two center points (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(4, 8) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$centerpoints <- 2
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)


test_that("7.1 Two Center Point Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "two-center-point-factorial-design")
})

test_that("7.2 Two Center Point Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "two-center-point-design-summary")
})

### Four center points (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(4, 8) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$centerpoints <- 4
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)


test_that("8.1 Four Center Point Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "four-center-point-factorial-design")
})

test_that("8.2 Four Center Point Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-center-point-design-summary")
})

## Blocks ####

### Two blocks (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(4, 8) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$blocks <- "2"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("9.1 Two Blocks Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-factorial-design")
})

test_that("9.2 Two Blocks Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "two-blocks-factorial-design-summary")
})

### Four blocks (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(4, 8) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$blocks <- "4"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("10.1 Four Blocks Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "four-blocks-factorial-design")
})

test_that("10.2 Four Blocks Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-blocks-factorial-design-summary")
})

### Eight blocks (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 4
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c("A", "B", "C", "D")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c("a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 3", values = c("b", "b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeDefault"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1") , name = "data 1", values = c(8, 16) ), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$blocks <- "8"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("11.1 Eight Blocks Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "eight-blocks-factorial-design")
})

test_that("11.2 Eight Blocks Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "eight-blocks-factorial-design-summary")
})

# HTC factor designs ####

### Two factor one HTC (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 2
options$factorialDesignTypeSplitPlotNumberHardToChangeFactors <- 1
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c("A", "B")),
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c("a", "a")),
  list(levels = c("Row 0","Row 1"), name = "data 3", values = c("b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeSplit"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = "Row 0", name = "data 1", values = 4), # give design list, always two lists, number of values gives number of designs
                                list(levels = "Row 0", name = "data 2", values = 0))
options$selectedRow <- 0 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("12.1 Two Factor One HTC Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-factorial-design")
})

test_that("12.2 Two Factor One HTC Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "two-factor-one-htc-factorial-design-summary")
})

### Five factor two HTC (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 5
options$factorialDesignTypeSplitPlotNumberHardToChangeFactors <- 2
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c("a", "a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c("b", "b", "b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeSplit"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(16,32)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("13.1 Five Factor Two HTC Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-factorial-design")
})

test_that("13.1 Five Factor Two HTC Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "five-factor-two-htc-factorial-design-summary")
})


### Seven factor three HTC (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 7
options$factorialDesignTypeSplitPlotNumberHardToChangeFactors <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6"), name = "data 1", values = c("A", "B", "C", "D", "E", "F", "G")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6"), name = "data 2", values = c("a", "a", "a", "a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5", "Row 6"), name = "data 3", values = c("b", "b", "b", "b", "b", "b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeSplit"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(64, 128)), # give design list, always two lists, number of values gives number of designs
                                list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
options$selectedRow <- 1 # select design
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("14.1 Seven Factor Three HTC Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-factorial-design")
})

test_that("14.2 Seven Factor Three HTC FactorialDesign Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "seven-factor-three-htc-factorial-design-summary")
})

# General full factorial designs ####

### Three factors three levels  (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalNoLevels <- 3
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 4", values = c("c", "c", "c")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "generalFullFactorial"
options$runOrder <- "runOrderStandard"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("15.1 Three Factor Three Level General Full Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "three-factor-three-level-general-full-factorial-design")
})

test_that("15.2 Three Factor Three Level General Full Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-factor-three-level-general-full-factorial-design-summary")
})

### Three factors 2*three and 1*four levels  (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalNoLevels <- 4
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 4", values = c("c", "c", "c")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 5", values = c("d", "", "")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "generalFullFactorial"
options$runOrder <- "runOrderStandard"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("16.1 Three Factor Four Level General Full Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "three-factor-four-level-general-full-factorial-design")
})

test_that("16.2 Three Factor Four Level General Full Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-factor-four-level-general-full-factorial-design-summary")
})

### Four factors 1x three, 1*two, 1*five and 1*six levels  (verified with Minitab) ####

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 4
options$categoricalNoLevels <- 6
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c("A", "B", "C", "D")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c("a", "a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 3", values = c("b", "b", "b", "b")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 4", values = c("c", "c", "c", "")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 5", values = c("d", "d", "d", "")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 6", values = c("e", "e", "", "")),
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 7", values = c("f", "", "", "")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "generalFullFactorial"
options$runOrder <- "runOrderStandard"
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("17.1 Four Factor Six Level General Full Factorial Design table results match", {
  table <- results[["results"]][["displayDesign"]]
  jaspTools::expect_snapshot_table(table, "four-factor-six-level-general-full-factorial-design")
})

test_that("17.1 Four Factor Six Level General Full Factorial Design Summary table results match", {
  table <- results[["results"]][["doeFactorialDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-factor-six-level-general-full-factorial-design-summary")
})

## Replications ####
# Block holds the blocks of one replicate, the replicates are in their own column (jasp-issues #2976)

replicatedDesignOptions <- function(blocks = "1", replications = 3, centerpoints = 0) {
  options <- analysisOptions("doeFactorial")
  options$actualExporter <- FALSE
  options$numberOfCategorical <- 3
  options$categoricalVariables <- list(
    list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
    list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
    list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")))
  options$codedOutput <- TRUE
  options$displayDesign <- TRUE
  options$exportDesignFile <- ""
  options$factorialType <- "factorialTypeDefault"
  options$runOrder <- "runOrderStandard"
  options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(4, 8)),
                                  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
  options$selectedRow <- 1 # full factorial, 8 runs
  options$blocks <- blocks
  options$replications <- replications
  options$centerpoints <- centerpoints
  options$setSeed <- TRUE
  return(options)
}

replicatedDesignTable <- function(results) {
  table <- results[["results"]][["displayDesign"]]
  list(columns = vapply(table[["schema"]][["fields"]], function(field) field[["name"]], character(1)),
       data = do.call(rbind, lapply(table[["data"]], as.data.frame)))
}

replicatedDesignSummary <- function(results) {
  do.call(rbind, lapply(results[["results"]][["doeFactorialDesignSummaryTable"]][["data"]], as.data.frame))
}

options <- replicatedDesignOptions(blocks = "1", replications = 3)
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.1 Replicated two-level design: replications in their own column, one block", {
  design <- replicatedDesignTable(results)
  expect_equal(tail(design$columns, 2), c("Block", "Replication"))
  expect_equal(nrow(design$data), 24)
  expect_true(all(design$data[["Block"]] == 1))
  expect_equal(sort(unique(design$data[["Replication"]])), 1:3)
  expect_true(all(table(design$data[["sro"]], design$data[["Replication"]]) == 1)) # every run once per replicate
  summary <- replicatedDesignSummary(results)
  expect_equal(c(summary[["replications"]], summary[["totalBlocks"]], summary[["totalRuns"]]), c(3, 1, 24))
})

options <- replicatedDesignOptions(blocks = "2", replications = 2)
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.2 Replicated blocked two-level design: every replicate has its own blocks", {
  design <- replicatedDesignTable(results)
  expect_equal(tail(design$columns, 2), c("Block", "Replication"))
  expect_equal(nrow(design$data), 16)
  expect_equal(sort(unique(design$data[["Block"]])), 1:4)
  expect_equal(sort(unique(design$data[["Replication"]])), 1:2)
  runsPerBlock <- table(design$data[["Block"]], design$data[["Replication"]])
  expect_true(all(rowSums(runsPerBlock > 0) == 1)) # a block lies in one replicate
  expect_true(all(runsPerBlock[runsPerBlock > 0] == 4))
  summary <- replicatedDesignSummary(results)
  expect_equal(c(summary[["replications"]], summary[["baseBlocks"]], summary[["totalBlocks"]], summary[["totalRuns"]]), c(2, 2, 4, 16))
})

options <- replicatedDesignOptions(blocks = "1", replications = 2, centerpoints = 2)
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.3 Replicated design with centre points: centre points are in block 1 and in a replicate", {
  design <- replicatedDesignTable(results)
  expect_equal(nrow(design$data), 20)
  expect_false(anyNA(design$data[["Block"]]))
  expect_false(anyNA(design$data[["Replication"]]))
  expect_true(all(design$data[["Block"]] == 1))
  expect_equal(as.vector(table(design$data[["Replication"]])), c(10, 10))
})

options <- replicatedDesignOptions(blocks = "2", replications = 1)
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.4 Without replications there is no Replication column", {
  design <- replicatedDesignTable(results)
  expect_equal(tail(design$columns, 1), "Block")
  expect_false("Replication" %in% design$columns)
  expect_equal(sort(unique(design$data[["Block"]])), 1:2)
})

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 3
options$categoricalNoLevels <- 3
options$categoricalVariables <- list(
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c("a", "a", "a")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 3", values = c("b", "b", "b")),
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 4", values = c("c", "c", "c")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "generalFullFactorial"
options$runOrder <- "runOrderStandard"
options$replications <- 2
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.5 Replicated general full factorial design: one block, replications in their own column", {
  design <- replicatedDesignTable(results)
  expect_equal(tail(design$columns, 2), c("Block", "Replication"))
  expect_equal(nrow(design$data), 54)
  expect_true(all(design$data[["Block"]] == 1))
  expect_equal(sort(unique(design$data[["Replication"]])), 1:2)
  expect_true(all(table(design$data[["sro"]], design$data[["Replication"]]) == 1))
  summary <- replicatedDesignSummary(results)
  expect_equal(c(summary[["replications"]], summary[["totalBlocks"]], summary[["totalRuns"]]), c(2, 1, 54))
})

options <- analysisOptions("doeFactorial")
options$actualExporter <- FALSE
options$numberOfCategorical <- 2
options$factorialDesignTypeSplitPlotNumberHardToChangeFactors <- 1
options$categoricalVariables <- list(
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c("A", "B")),
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c("a", "a")),
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c("b", "b")))
options$codedOutput <- TRUE
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$factorialType <- "factorialTypeSplit"
options$runOrder <- "runOrderStandard"
options$selectedDesign2 <- list(list(levels = "Row 0", name = "data 1", values = 4),
                                list(levels = "Row 0", name = "data 2", values = 0))
options$selectedRow <- 0
options$replications <- 2
options$setSeed <- TRUE
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.6 Replicated split-plot design has a Replication column and no blocks", {
  design <- replicatedDesignTable(results)
  expect_equal(tail(design$columns, 1), "Replication")
  expect_false("Block" %in% design$columns)
  expect_equal(nrow(design$data), 8)
  expect_equal(sort(unique(design$data[["Replication"]])), 1:2)
  expect_true(all(table(design$data[["Replication"]]) == 4))
})

options <- replicatedDesignOptions(blocks = "2", replications = 2, centerpoints = 2)
options$runOrder <- "runOrderRandom"
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("18.7 Replicated blocked design in run order: Block and Replication match the FrF2 blocks", {
  # FrF2 randomizes each block of each replicate separately and labels them "<block>.<replication>"
  reference <- FrF2::FrF2(nfactors = 3, nruns = 8, ncenter = 2, replications = 2, blocks = 2,
                          alias.block.2fis = TRUE, seed = options$seed)
  labels <- as.character(as.data.frame(reference)[["Blocks"]])
  design <- replicatedDesignTable(results)
  expect_equal(design$data[["ro"]], seq_along(labels))
  expect_equal(design$data[["Block"]], match(labels, unique(labels)))
  expect_equal(design$data[["Replication"]], as.numeric(sub("^.*\\.", "", labels)))
  expect_equal(as.vector(table(design$data[["Block"]])), rep(6, 4)) # 4 factorial runs and 2 centre points per block
  summary <- replicatedDesignSummary(results)
  expect_equal(c(summary[["baseBlocks"]], summary[["totalBlocks"]], summary[["totalRuns"]]), c(2, 4, 24))
})

test_that("18.8 Blocked replicated design: block numbers stay with their runs in standard and random order", {
  for (blocks in c("2", "higherOrder2")) {
    for (centers in c(0, 2)) {
      options <- replicatedDesignOptions(blocks = blocks, replications = 2, centerpoints = centers)
      standard <- replicatedDesignTable(runAnalysis("doeFactorial", "debug.csv", options, view = FALSE))$data
      options$runOrder <- "runOrderRandom"
      random <- replicatedDesignTable(runAnalysis("doeFactorial", "debug.csv", options, view = FALSE))$data
      standard <- standard[order(standard$ro), ]
      random <- random[order(random$ro), ]
      rownames(standard) <- rownames(random) <- NULL
      expect_equal(standard, random, info = paste("blocks", blocks, "centre points", centers))
    }
  }
})

## Blocks and aliasing ####
# Blocks are confounded with the highest-order interactions, only when a 2-factor interaction is unavoidable (or the resolution
# of the selected design would drop) they are confounded with 2-factor interactions (INTERNAL-jasp#3432)

blockedDesignOptions <- function(nFactors, row, blocks, replications = 1, centerpoints = 0) {
  options <- analysisOptions("doeFactorial")
  options$actualExporter <- FALSE
  options$numberOfCategorical <- nFactors
  rowNames <- paste("Row", seq_len(nFactors) - 1)
  options$categoricalVariables <- list(
    list(levels = rowNames, name = "data 1", values = LETTERS[seq_len(nFactors)]),
    list(levels = rowNames, name = "data 2", values = rep("a", nFactors)),
    list(levels = rowNames, name = "data 3", values = rep("b", nFactors)))
  options$codedOutput <- TRUE
  options$displayDesign <- TRUE
  options$showAliasStructure <- TRUE
  options$exportDesignFile <- ""
  options$factorialType <- "factorialTypeDefault"
  options$runOrder <- "runOrderStandard"
  options$selectedRow <- row # row in the design table of the number of factors
  options$blocks <- paste0("higherOrder", blocks)
  options$replications <- replications
  options$centerpoints <- centerpoints
  options$setSeed <- TRUE
  return(options)
}

blockedDesignResults <- function(...) {
  set.seed(1)
  return(runAnalysis("doeFactorial", "debug.csv", blockedDesignOptions(...), view = FALSE))
}

# all effects (e.g. "ABC") whose contrast is constant within each block of the design table, but not in the whole design
confoundedWithBlocks <- function(results) {
  design <- replicatedDesignTable(results)
  factors <- setdiff(design$columns, c("ro", "sro", "Block", "Replication"))
  data <- design$data[rowSums(design$data[factors] == 0) == 0, ] # without the centre points
  effects <- unlist(lapply(seq_along(factors), function(k) combn(factors, k, paste, collapse = "", simplify = FALSE)))
  isConfounded <- vapply(effects, function(effect) {
    contrast <- apply(data[strsplit(effect, "")[[1]]], 1, prod)
    all(tapply(contrast, data[["Block"]], function(values) length(unique(values)) == 1)) && length(unique(contrast)) > 1
  }, logical(1))
  return(effects[isConfounded])
}

aliasStructureRows <- function(results) {
  vapply(results[["results"]][["showAliasStructure"]][["data"]], function(row) row[["Aliases"]], character(1))
}

aliasStructureFootnotes <- function(results) {
  vapply(results[["results"]][["showAliasStructure"]][["footnotes"]], function(footnote) footnote[["text"]], character(1))
}

noAliasingNote <- "No aliasing among main effects and 2-factor interactions."
noAliasingExceptBlocksNote <- "No aliasing among main effects and 2-factor interactions, except for the 2-factor interactions confounded with blocks."

test_that("19.1 Two blocks are confounded with the highest-order interaction", {
  for (case in list(list(4, 1, "ABCD"), list(5, 2, "ABCDE"), list(6, 3, "ABCDEF"))) {
    results <- blockedDesignResults(nFactors = case[[1]], row = case[[2]], blocks = "2")
    expect_equal(confoundedWithBlocks(results), case[[3]])
    expect_equal(aliasStructureRows(results), paste("Blocks =", case[[3]]))
    expect_equal(aliasStructureFootnotes(results), noAliasingNote)
  }
})

test_that("19.2 Two blocks of 8 runs with 3 factors are still confounded with ABC", {
  results <- blockedDesignResults(nFactors = 3, row = 1, blocks = "2")
  expect_equal(confoundedWithBlocks(results), "ABC")
  expect_equal(aliasStructureRows(results), "Blocks = ABC")
  expect_equal(aliasStructureFootnotes(results), noAliasingNote)
})

test_that("19.3 Four and eight blocks are confounded with interactions of order 3 and 4 when possible", {
  results <- blockedDesignResults(nFactors = 6, row = 3, blocks = "4")
  expect_setequal(confoundedWithBlocks(results), c("ABCD", "ABEF", "CDEF"))
  expect_equal(aliasStructureRows(results), "Blocks = ABCD, ABEF, CDEF")
  expect_equal(aliasStructureFootnotes(results), noAliasingNote)

  results <- blockedDesignResults(nFactors = 7, row = 4, blocks = "8")
  confounded <- confoundedWithBlocks(results)
  expect_equal(length(confounded), 7)
  expect_true(all(nchar(confounded) == 4))
  expect_equal(aliasStructureRows(results), paste("Blocks =", paste(confounded, collapse = ", ")))
})

test_that("19.4 When a 2-factor interaction is unavoidable the blocks are confounded with it and the Alias Structure says so", {
  results <- blockedDesignResults(nFactors = 4, row = 1, blocks = "4")
  expect_setequal(confoundedWithBlocks(results), c("AD", "ABC", "BCD"))
  expect_equal(aliasStructureRows(results), "Blocks = AD, ABC, BCD")
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)

  results <- blockedDesignResults(nFactors = 5, row = 2, blocks = "8")
  confounded <- confoundedWithBlocks(results)
  expect_setequal(confounded, c("AD", "BE", "ABC", "ACE", "BCD", "CDE", "ABDE"))
  expect_equal(aliasStructureRows(results), paste("Blocks =", paste(confounded, collapse = ", ")))
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)
})

test_that("19.5 Fractional designs keep the resolution of the design table when blocks are added", {
  # 5 factors in 16 runs (V): a blocked design without 2-factor interactions confounded with blocks would have resolution IV
  results <- blockedDesignResults(nFactors = 5, row = 1, blocks = "2")
  expect_true("DE" %in% confoundedWithBlocks(results))
  expect_equal(aliasStructureRows(results), "Blocks = DE")
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)

  # 6 factors in 32 runs (VI) in 4 blocks: no 2-factor interactions aliased with each other
  results <- blockedDesignResults(nFactors = 6, row = 2, blocks = "4")
  expect_equal(length(aliasStructureRows(results)), 1)
  expect_match(aliasStructureRows(results), "^Blocks = AF, ")
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)

  # 6 factors in 16 runs (IV) in 2 blocks: blocks confounded with 3-factor interactions only
  results <- blockedDesignResults(nFactors = 6, row = 1, blocks = "2")
  expect_true(all(nchar(confoundedWithBlocks(results)) >= 3))
  expect_match(aliasStructureRows(results)[1], "^Blocks = ACD=AEF=BCF=BDE$")
  expect_equal(length(aliasStructureFootnotes(results)), 0) # 2-factor interactions are aliased with each other
})

test_that("19.6 Blocks with replications and centre points are confounded in every replicate", {
  results <- blockedDesignResults(nFactors = 4, row = 1, blocks = "2", replications = 2, centerpoints = 2)
  expect_equal(sort(unique(replicatedDesignTable(results)$data[["Block"]])), 1:4)
  expect_equal(confoundedWithBlocks(results), "ABCD")
  expect_equal(aliasStructureRows(results), "Blocks = ABCD")

  results <- blockedDesignResults(nFactors = 4, row = 1, blocks = "4", replications = 2)
  expect_equal(sort(unique(replicatedDesignTable(results)$data[["Block"]])), 1:8)
  expect_setequal(confoundedWithBlocks(results), c("AD", "ABC", "BCD"))
  expect_equal(aliasStructureRows(results), "Blocks = AD, ABC, BCD")
})

test_that("19.7 Blocks are confounded with 2-factor interactions when the other effects would be more aliased otherwise", {
  # 7 factors in 32 runs in 4 blocks: with no 2-factor interaction confounded with blocks, seven 2-factor interactions are aliased with each other
  results <- blockedDesignResults(nFactors = 7, row = 2, blocks = "4")
  expect_equal(length(aliasStructureRows(results)), 1)
  expect_true(any(nchar(confoundedWithBlocks(results)) == 2))
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)

  moreAliased <- jaspQualityControl:::.doeFactorialMoreAliased # A3, A4, A5 of the treatment effects
  expect_true(moreAliased(c(0, 3, 0), c(0, 1, 2)))
  expect_true(moreAliased(c(1, 0, 0), c(0, 5, 5)))
  expect_false(moreAliased(c(0, 1, 2), c(0, 3, 0)))
  expect_false(moreAliased(c(0, 1, 2), c(0, 1, 2)))
})

test_that("19.8 The effects confounded with blocks are found quickly with many factors", {
  design <- FrF2::FrF2(nfactors = 20, nruns = 64, blocks = 2, alias.block.2fis = TRUE, seed = 1)
  elapsed <- system.time(confounded <- jaspQualityControl:::.doeFactorialBlockConfounding(design))[["elapsed"]]
  expect_lt(elapsed, 2)
  expect_equal(length(confounded), 1)
  data <- as.data.frame(design)
  for (effect in strsplit(confounded, "=")[[1]]) { # aliased effects, each is constant within the blocks
    contrast <- Reduce(`*`, lapply(strsplit(effect, "")[[1]], function(factor) as.numeric(as.character(data[[factor]]))))
    expect_true(all(tapply(contrast, data[["Blocks"]], function(values) length(unique(values)) == 1)))
  }
})

test_that("19.9 2-factor interactions aliased with each other and with blocks are covered by the footnote", {
  # 4 factors in 8 runs (IV) in 4 blocks: all three 2-factor interaction pairs are confounded with blocks, so they are
  # aliased with each other too and the other rows are empty
  results <- blockedDesignResults(nFactors = 4, row = 0, blocks = "4")
  expect_setequal(confoundedWithBlocks(results), c("AB", "AC", "AD", "BC", "BD", "CD"))
  expect_equal(aliasStructureRows(results), "Blocks = AB=CD, AC=BD, AD=BC")
  design <- replicatedDesignTable(results)$data
  expect_equal(design[["A"]] * design[["B"]], design[["C"]] * design[["D"]]) # AB=CD
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)

  # 5 factors in 16 runs in 8 blocks: e.g. AB=CE
  results <- blockedDesignResults(nFactors = 5, row = 1, blocks = "8")
  expect_equal(aliasStructureRows(results), "Blocks = AB=CE, AC=BE, AD, AE=BC, BD, CD, DE")
  expect_equal(aliasStructureFootnotes(results), noAliasingExceptBlocksNote)
})

test_that("19.10 With more than 50 factors the effects confounded with blocks are written as in the other alias rows (F1:F2)", {
  design <- FrF2::FrF2(nfactors = 51, nruns = 64, blocks = 2, alias.block.2fis = TRUE, seed = 1)
  confounded <- jaspQualityControl:::.doeFactorialBlockConfounding(design)
  expect_equal(length(confounded), 1)
  expect_equal(attr(confounded, "orders"), 2)
  effects <- strsplit(confounded, "=")[[1]]
  expect_true(all(grepl("^F[0-9]+:F[0-9]+$", effects)))
  expect_true(all(grepl("^F[0-9]+(:F[0-9]+)+(=F[0-9]+(:F[0-9]+)+)*$", FrF2::aliasprint(design)[["fi2"]]))) # same style
  data <- as.data.frame(design)
  for (effect in effects) { # each effect is constant within the blocks, and not a word of the design
    contrast <- Reduce(`*`, lapply(strsplit(effect, ":")[[1]], function(factor) as.numeric(as.character(data[[factor]]))))
    expect_true(all(tapply(contrast, data[["Blocks"]], function(values) length(unique(values)) == 1)))
    expect_equal(length(unique(contrast)), 2)
  }
})

test_that("19.11 Blocked designs saved before the update keep their old blocks and run order", {
  # the blocks hold the same runs; their numbers follow the standard order (as in the standard-order view)
  options <- blockedDesignOptions(nFactors = 5, row = 2, blocks = "2")
  options$runOrder <- "runOrderRandom"
  options$blocks <- "2" # value stored by earlier worksheets and exported R syntax
  set.seed(1)
  results <- runAnalysis("doeFactorial", "debug.csv", options, view = FALSE)
  old <- as.data.frame(FrF2::FrF2(nfactors = 5, nruns = 32, blocks = 2, alias.block.2fis = TRUE, seed = options$seed))
  design <- replicatedDesignTable(results)$data
  expect_equal(confoundedWithBlocks(results), "AE")
  expect_equal(aliasStructureRows(results)[1], "Blocks = AE")
  for (factor in LETTERS[1:5])
    expect_equal(design[[factor]], as.numeric(as.character(old[[factor]])), label = factor)
  sameRuns <- table(design[["Block"]], old[["Blocks"]])
  expect_true(all(rowSums(sameRuns > 0) == 1) && all(colSums(sameRuns > 0) == 1))
})

test_that("19.12 Alias table identifies positional codes for renamed worksheet factors", {
  options <- blockedDesignOptions(4, 1, "4")
  options$categoricalVariables[[1]]$values <- c("A", "B", "D", "C")
  results <- runAnalysis("doeFactorial", "debug.csv", options, view = FALSE)
  expect_true('Factor codes in worksheet order: A = "A", B = "B", C = "D", D = "C".' %in% aliasStructureFootnotes(results))
  expect_true("AC" %in% confoundedWithBlocks(results))
  expect_false("AD" %in% confoundedWithBlocks(results))
})

test_that("19.13 The 7-factor, 64-run design keeps its seven third-order block contrasts", {
  results <- blockedDesignResults(7, 3, "8")
  expect_equal(aliasStructureRows(results), "Blocks = ABC, ADE, AFG, BDF, BEG, CDG, CEF")
})
