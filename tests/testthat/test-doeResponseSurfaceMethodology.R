context("[Quality Control] DoE Response surface methodology")

# Basic tests ####

## Three continuous predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 3
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")), # names
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(-1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c(1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(20, 20)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(6, 6)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 4)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 2)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(1.682, 1.633)) # alpha
)
options$selectedRow <- 1 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)

test_that("1.1 Three Cont. Pred. Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-central-composite-design")
})

test_that("1.2 Three Cont. Pred. Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-central-composite-design-summary")
})

## Five continuous predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 5
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c(-1, -1, -1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c(1, 1, 1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(52, 54)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(10, 12)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 8)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 4)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(2.378, 2.366)) # alpha
)
options$selectedRow <- 1 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)

test_that("2.1 Five Cont. Pred. Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "five-cont-pred-central-composite-design")
})

test_that("2.2 Five Cont. Pred. Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "five-cont-pred-central-composite-design-summary")
})


## Three continuous and two categorical predictors CCD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfContinuous <- 3
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")), # names
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(-1, -1, -1)), # low level
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 3", values = c(1, 1, 1)) # high level
)
options$numberOfCategorical <- 2
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c("D", "E")),
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c("a", "a")),
  list(levels = c("Row 0","Row 1"), name = "data 3", values = c("b", "b")))
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(20, 20)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(6, 6)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 4)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 2)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(1.682, 1.633)) # alpha
)
options$selectedRow <- 1 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)


test_that("3.1 Three Cont. Pred. Two. Disc. Pred. Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-two-disc-pred-central-composite-design")
})

test_that("3.2 Three Cont. Pred. Two. Disc. Pred. Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-two-disc-pred-central-composite-design-summary")
})

## Four continuous and one categorical predictor (verified with Minitab) CCD ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfContinuous <- 4
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c("A", "B", "C", "D")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c(-1, -1, -1, -1)), # low level
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 3", values = c(1, 1, 1, 1)) # high level
)
options$numberOfCategorical <- 1
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0"), name = "data 1", values = c("E")),
  list(levels = c("Row 0"), name = "data 2", values = c("a")),
  list(levels = c("Row 0"), name = "data 3", values = c("b")))
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(31, 30)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(7, 6)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 4)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 2)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(2, 2)) # alpha
)
options$selectedRow <- 1 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)


test_that("4.1 Four Cont. Pred. One. Disc. Pred. Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-one-disc-pred-central-composite-design")
})

test_that("4.2 Four Cont. Pred. One. Disc. Pred. Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-one-disc-pred-central-composite-design-summary")
})

# Face centered vs default alpha ####

## Three continuous predictors face centered CCD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 3
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")), # names
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(-1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c(1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(20, 20)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(6, 6)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 4)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 2)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(1.682, 1.633)) # alpha
)
options$selectedRow <- 1 # select design
options$alphaType <- "faceCentered"
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)

test_that("5.1 Three Cont. Pred. Face Centered Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-face-centered-central-composite-design")
})

test_that("5.2 Three Cont. Pred. Face Centered Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-face-centered-central-composite-design-summary")
})

## Four continuous predictors  face centered CCD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "centralCompositeDesign"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 4
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c("A", "B", "C", "D")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c(-1, -1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2", "Row 3"), name = "data 3", values = c(1, 1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always five lists, number of values gives number of designs
  list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(31, 30)), # runs
  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(7, 6)), # total
  list(levels = c("Row 0", "Row 1"), name = "data 3", values = c(0, 4)), # cube
  list(levels = c("Row 0", "Row 1"), name = "data 4", values = c(0, 2)), # axial
  list(levels = c("Row 0", "Row 1"), name = "data 5", values = c(2, 2)) # alpha
)
options$selectedRow <- 1 # select design
options$alphaType <- "faceCentered"
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)



test_that("6.1 Four Cont. Pred. Face Centered Central Composite Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-face-centered-central-composite-design")
})

test_that("6.2 Four Cont. Pred. Face Centered Central Composite Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-face-centered-central-composite-design-summary")
})

# Box Behnken Designs ####

## Three continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "boxBehnkenDesign"
options$centerPointType <- "default"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 3
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c("A", "B", "C")), # names
  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(-1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2"), name = "data 3", values = c(1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always three lists, number of values gives number of designs
  list(levels = c("Row 0"), name = "data 1", values = c(15)), # runs
  list(levels = c("Row 0"), name = "data 2", values = c(1)), # blocks
  list(levels = c("Row 0"), name = "data 3", values = c(3)) # centre points
)
options$selectedRow <- 0 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)

test_that("7.1 Three Cont. Pred. Box-Behnken Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-box-behnken-design")
})

test_that("7.2 Three Cont. Pred. Box-Behnken Design table results match Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "three-cont-pred-box-behnken-design-table-results-match-summary")
})


## Four continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "boxBehnkenDesign"
options$centerPointType <- "default"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 4
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 1", values = c("A", "B", "C", "D")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3"), name = "data 2", values = c(-1, -1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2", "Row 3"), name = "data 3", values = c(1, 1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always three lists, number of values gives number of designs
  list(levels = c("Row 0"), name = "data 1", values = c(33)), # runs
  list(levels = c("Row 0"), name = "data 2", values = c(3)), # blocks
  list(levels = c("Row 0"), name = "data 3", values = c(3)) # centre points
)
options$selectedRow <- 0 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)


test_that("8.1 Four Cont. Pred. Box-Behnken Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-box-behnken-design")
})

test_that("8.2 Four Cont. Pred. Box-Behnken Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "four-cont-pred-box-behnken-design-summary")
})

## Five continuous predictors BBD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "boxBehnkenDesign"
options$centerPointType <- "default"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfCategorical <- 0
options$numberOfContinuous <- 5
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c(-1, -1, -1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c(1, 1, 1, 1, 1)) # high level
)
options$selectedDesign2 <- list( # give design list, always three lists, number of values gives number of designs
  list(levels = c("Row 0"), name = "data 1", values = c(46)), # runs
  list(levels = c("Row 0"), name = "data 2", values = c(2)), # blocks
  list(levels = c("Row 0"), name = "data 3", values = c(3)) # centre points
)
options$selectedRow <- 0 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)

test_that("9.1 Five Cont. Pred. Box-Behnken Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "five-cont-pred-box-behnken-design")
})

test_that("9.2 Five Cont. Pred. Box-Behnken Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "five-cont-pred-box-behnken-design-summary")
})


## Six continuous predictors one discrete predictor BBD (verified with Minitab) ####

options <- analysisOptions("doeResponseSurfaceMethodology")
options$actualExporter <- FALSE
options$alphaType <- "default"
options$centerPointType <- "default"
options$codedOutput <- TRUE
options$setSeed <- TRUE
options$seed <- 123
options$designType <- "boxBehnkenDesign"
options$centerPointType <- "default"
options$displayDesign <- TRUE
options$exportDesignFile <- ""
options$numberOfContinuous <- 6
options$runOrder <- "runOrderStandard"
options$continuousVariables <- list(   # values of each list give number of predictors, always three lists
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5"), name = "data 1", values = c("A", "B", "C", "D", "E", "F")), # names
  list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4", "Row 5"), name = "data 2", values = c(-1, -1, -1, -1, -1, -1)), # low level
  list(levels = c("Row 0","Row 1", "Row 2", "Row 3", "Row 4", "Row 5"), name = "data 3", values = c(1, 1, 1, 1, 1, 1)) # high level
)
options$numberOfCategorical <- 1
options$categoricalVariables <- list(   # number of lists gives number of levels (n-1), values of each list give number of factors
  list(levels = c("Row 0"), name = "data 1", values = c("G")),
  list(levels = c("Row 0"), name = "data 2", values = c("a")),
  list(levels = c("Row 0"), name = "data 3", values = c("b")))
options$selectedDesign2 <- list( # give design list, always three lists, number of values gives number of designs
  list(levels = c("Row 0"), name = "data 1", values = c(54)), # runs
  list(levels = c("Row 0"), name = "data 2", values = c(1)), # blocks
  list(levels = c("Row 0"), name = "data 3", values = c(6)) # centre points
)
options$selectedRow <- 0 # select design
results <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", options)


test_that("10.1 Six Cont. Pred. One Disc. Pred. Box-Behnken Design table results match", {
  table <- results[["results"]][["designTable"]]
  jaspTools::expect_snapshot_table(table, "six-cont-pred-one-disc-pred-box-behnken-design")
})

test_that("10.2 Six Cont. Pred. One Disc. Pred. Box-Behnken Design Summary table results match", {
  table <- results[["results"]][["doeRsmDesignSummaryTable"]]
  jaspTools::expect_snapshot_table(table, "six-cont-pred-one-disc-pred-box-behnken-design-summary")
})

## Box-Behnken replicates ####
# the design has to contain every replicate, i.e., as many rows as the Design Summary reports as Total runs
bbdReplicatesRun <- function(k, replicates, runs, blocks, centerpoints, categorical = FALSE, runOrder = "runOrderStandard") {
  opts <- analysisOptions("doeResponseSurfaceMethodology")
  opts$actualExporter <- FALSE
  opts$alphaType <- "default"
  opts$centerPointType <- "default"
  opts$codedOutput <- TRUE
  opts$setSeed <- TRUE
  opts$seed <- 123
  opts$designType <- "boxBehnkenDesign"
  opts$displayDesign <- TRUE
  opts$exportDesignFile <- ""
  opts$numberOfContinuous <- k
  opts$runOrder <- runOrder
  rows <- paste("Row", seq_len(k) - 1)
  opts$continuousVariables <- list(
    list(levels = rows, name = "data 1", values = LETTERS[seq_len(k)]),
    list(levels = rows, name = "data 2", values = rep(-1, k)),
    list(levels = rows, name = "data 3", values = rep(1, k))
  )
  opts$numberOfCategorical <- as.integer(categorical)
  if (categorical) {
    opts$categoricalVariables <- list(
      list(levels = "Row 0", name = "data 1", values = "G"),
      list(levels = "Row 0", name = "data 2", values = "a"),
      list(levels = "Row 0", name = "data 3", values = "b")
    )
  }
  opts$selectedDesign2 <- list(
    list(levels = "Row 0", name = "data 1", values = runs),
    list(levels = "Row 0", name = "data 2", values = blocks),
    list(levels = "Row 0", name = "data 3", values = centerpoints)
  )
  opts$selectedRow <- 0
  opts$replicates <- replicates
  res <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", opts)
  design <- do.call(rbind, lapply(res[["results"]][["designTable"]][["data"]], as.data.frame))
  list(design = design, summary = res[["results"]][["doeRsmDesignSummaryTable"]][["data"]][[1]])
}
bbdRunKey <- function(design, k) do.call(paste, design[paste0("x", seq_len(k))])

base3 <- bbdReplicatesRun(3, 1, 15, 1, 3)
for (reps in c(2, 3)) {
  res3 <- bbdReplicatesRun(3, reps, 15, 1, 3)
  test_that(sprintf("11.%d Three Cont. Pred. Box-Behnken Design with %d replicates has Total runs rows", reps - 1, reps), {
    expect_equal(res3$summary$totalRuns, 15 * reps)
    expect_equal(nrow(res3$design), res3$summary$totalRuns)
    expect_equal(sort(res3$design$std.order), seq_len(15 * reps))
    expect_equal(sort(res3$design$run.order), seq_len(15 * reps))
    # every base run (incl. each centre point) is repeated once per replicate
    expect_equal(table(bbdRunKey(res3$design, 3)), table(bbdRunKey(base3$design, 3)) * reps, ignore_attr = TRUE)
    # replicates are not blocks: no Block column, one block, replicates are identified in their own column
    expect_false("Block" %in% names(res3$design))
    expect_equal(res3$summary$totalBlocks, 1)
    expect_equal(as.integer(table(res3$design$Replication)), rep(15L, reps))
    expect_equal(sort(unique(res3$design$Replication)), seq_len(reps))
    expect_equal(res3$design$Replication, (res3$design$std.order - 1L) %/% 15L + 1L)
    # the first replicate is the unreplicated design
    expect_equal(res3$design[res3$design$std.order <= 15, c("std.order", "x1", "x2", "x3")],
                 base3$design[c("std.order", "x1", "x2", "x3")], ignore_attr = TRUE)
  })
}

test_that("11.3 Box-Behnken Design with one replicate has no Block and Replication column", {
  expect_equal(nrow(base3$design), 15)
  expect_false(any(c("Block", "Replication") %in% names(base3$design)))
})

base4 <- bbdReplicatesRun(4, 1, 33, 3, 3)
for (reps in c(2, 3)) {
  res4 <- bbdReplicatesRun(4, reps, 33, 3, 3)
  test_that(sprintf("11.%d Four Cont. Pred. Box-Behnken Design with %d replicates has Total runs rows", reps + 2, reps), {
    expect_equal(res4$summary$totalRuns, 33 * reps)
    expect_equal(nrow(res4$design), res4$summary$totalRuns)
    expect_equal(sort(res4$design$std.order), seq_len(33 * reps))
    expect_equal(table(bbdRunKey(res4$design, 4)), table(bbdRunKey(base4$design, 4)) * reps, ignore_attr = TRUE)
    # every replicate has its own three blocks: 3 * replicates blocks of 11 runs, each inside one replicate
    expect_equal(length(unique(res4$design$Block)), res4$summary$totalBlocks)
    expect_equal(res4$summary$totalBlocks, 3 * reps)
    expect_equal(as.integer(table(res4$design$Block)), rep(11L, 3 * reps))
    expect_equal(as.integer(table(res4$design$Replication)), rep(33L, reps))
    expect_equal(as.integer(rowSums(table(res4$design$Block, res4$design$Replication) > 0)), rep(1L, 3 * reps))
    # the first replicate has the blocks of the unreplicated design
    expect_equal(as.integer(res4$design$Block[res4$design$Replication == 1]), as.integer(base4$design$Block))
  })
}

test_that("11.6 Box-Behnken Design with replicates and a discrete factor has Total runs rows", {
  res <- bbdReplicatesRun(3, 2, 15, 1, 3, categorical = TRUE)
  expect_equal(res$summary$totalRuns, 60)
  expect_equal(nrow(res$design), 60)
  expect_equal(sort(res$design$std.order), seq_len(60))
  expect_equal(as.integer(table(res$design$x_cat1)), c(30L, 30L))
})

test_that("11.7 Box-Behnken Design with replicates in random run order has Total runs rows", {
  res <- bbdReplicatesRun(4, 2, 33, 3, 3, runOrder = "runOrderRandom")
  expect_equal(nrow(res$design), res$summary$totalRuns)
  expect_equal(sort(res$design$run.order), seq_len(66))
  expect_equal(sort(res$design$std.order), seq_len(66))
})

# Axial distance helper ####
test_that("Orthogonal axial distance uses the fractional core size and all k axial pairs", {
  # expected values equal rsm::ccd(..., alpha = "orthogonal"); half fractions use generator x5 ~ x1*x2*x3*x4
  computeAlpha <- jaspQualityControl:::.doeRsmComputeAlpha
  # full factorial cores (unchanged)
  expect_equal(computeAlpha(k = 3, designtype = 0, centerPointsInCube = 4, centerPointsInStar = 2, alphaType = "orthogonal"), 1.632993, tolerance = 1e-6)
  expect_equal(computeAlpha(k = 5, designtype = 0, centerPointsInCube = 8, centerPointsInStar = 4, alphaType = "orthogonal"), 2.366432, tolerance = 1e-6)
  # half fraction 2^(5-1) core
  expect_equal(computeAlpha(k = 5, designtype = 1, centerPointsInCube = 8, centerPointsInStar = 4, alphaType = "orthogonal"), 2.160247, tolerance = 1e-6)
  expect_equal(computeAlpha(k = 5, designtype = 1, centerPointsInCube = 6, centerPointsInStar = 1, alphaType = "orthogonal"), 2)
  # rotatable: 2^((k - p) / 4)
  expect_equal(computeAlpha(k = 5, designtype = 1, centerPointsInCube = 8, centerPointsInStar = 4, alphaType = "rotatable"), 2)
})

# Random run order with discrete factors ####
# the run order is randomised over the whole design, i.e., the runs of the discrete factor levels are not grouped
rsmDiscreteRun <- function(designType = "centralCompositeDesign", runOrder = "runOrderRandom", seed = 1, levels = c("a", "b")) {
  opts <- analysisOptions("doeResponseSurfaceMethodology")
  opts$actualExporter <- FALSE
  opts$alphaType <- "default"
  opts$centerPointType <- "default"
  opts$codedOutput <- TRUE
  opts$setSeed <- TRUE
  opts$seed <- seed
  opts$designType <- designType
  opts$displayDesign <- TRUE
  opts$exportDesignFile <- ""
  opts$runOrder <- runOrder
  if (designType == "centralCompositeDesign") {
    k <- 2
    opts$selectedDesign2 <- list(
      list(levels = "Row 0", name = "data 1", values = 13), # runs
      list(levels = "Row 0", name = "data 2", values = 5),  # total
      list(levels = "Row 0", name = "data 3", values = 5),  # cube
      list(levels = "Row 0", name = "data 4", values = 0),  # axial
      list(levels = "Row 0", name = "data 5", values = 1.414) # alpha
    )
    opts$selectedRow <- 1
  } else {
    k <- 4 # blocked design
    opts$selectedDesign2 <- list(
      list(levels = "Row 0", name = "data 1", values = 27), # runs
      list(levels = "Row 0", name = "data 2", values = 3),  # blocks
      list(levels = "Row 0", name = "data 3", values = 3)   # centre points
    )
    opts$selectedRow <- 0
  }
  opts$numberOfContinuous <- k
  rows <- paste("Row", seq_len(k) - 1)
  opts$continuousVariables <- list(
    list(levels = rows, name = "data 1", values = LETTERS[seq_len(k)]),
    list(levels = rows, name = "data 2", values = rep(-1, k)),
    list(levels = rows, name = "data 3", values = rep(1, k))
  )
  opts$numberOfCategorical <- 1
  opts$categoricalVariables <- list(
    list(levels = "Row 0", name = "data 1", values = "Material"),
    list(levels = "Row 0", name = "data 2", values = levels[1]),
    list(levels = "Row 0", name = "data 3", values = levels[2])
  )
  res <- runAnalysis("doeResponseSurfaceMethodology", "debug.csv", opts)
  design <- do.call(rbind, lapply(res[["results"]][["designTable"]][["data"]], as.data.frame))
  design[["x_cat1"]] <- factor(design[["x_cat1"]], levels = levels)
  design
}
levelSwitches <- function(design) sum(diff(as.integer(design[["x_cat1"]][order(design[["run.order"]])])) != 0)

for (seed in c(1, 7, 123)) {
  designRandom <- rsmDiscreteRun(seed = seed)
  designStandard <- rsmDiscreteRun(runOrder = "runOrderStandard", seed = seed)
  n <- nrow(designRandom)

  test_that(sprintf("12.1 Random run order is a permutation over the whole design with a discrete factor (seed %d)", seed), {
    expect_equal(n, 28) # 2 x 14 runs
    expect_identical(sort(designRandom[["run.order"]]), seq_len(n))
    expect_identical(sort(designRandom[["std.order"]]), seq_len(n))
    expect_identical(designRandom[["run.order"]], seq_len(n)) # displayed in run order
  })

  test_that(sprintf("12.2 Random run order does not group the runs by discrete level (seed %d)", seed), {
    # before the fix all runs of the first level came first (one level switch, correlation 0.87)
    expect_gt(levelSwitches(designRandom), 1)
    expect_lt(abs(cor(designRandom[["run.order"]], as.integer(designRandom[["x_cat1"]]))), 0.5)
    expect_true(all(table(designRandom[["x_cat1"]][seq_len(n / 2)]) > 0))
  })

  test_that(sprintf("12.3 Standard order enumerates the expanded design with a discrete factor and shows the same runs as the random order (seed %d)", seed), {
    byStd <- designRandom[order(designRandom[["std.order"]]), ]
    rownames(byStd) <- NULL
    expect_identical(designStandard[["std.order"]], seq_len(n))
    expect_equal(byStd, designStandard) # same runs and the same run.order column, only displayed differently
    # the second level repeats the first level with the standard order offset by the base runs
    expect_equal(designStandard[["x1"]][15:28], designStandard[["x1"]][1:14])
    expect_equal(designStandard[["x2"]][15:28], designStandard[["x2"]][1:14])
    expect_equal(as.character(designStandard[["x_cat1"]]), rep(c("a", "b"), each = 14))
    # run.order is not a repeated base permutation + offset
    expect_false(identical(designStandard[["run.order"]][15:28] - 14L, designStandard[["run.order"]][1:14]))
  })
}

test_that("12.4 Blocked Box-Behnken design with a discrete factor keeps its blocks and mixes the discrete levels", {
  designRandom   <- rsmDiscreteRun("boxBehnkenDesign", seed = 1)
  designStandard <- rsmDiscreteRun("boxBehnkenDesign", runOrder = "runOrderStandard", seed = 1)
  n <- nrow(designRandom)
  byStd <- designRandom[order(designRandom[["std.order"]]), ]
  rownames(byStd) <- NULL
  expect_identical(sort(designRandom[["run.order"]]), seq_len(n))
  expect_identical(designStandard[["std.order"]], seq_len(n))
  expect_equal(byStd, designStandard)                                  # same runs, same blocks
  expect_equal(as.character(designStandard[["Block"]][1:(n / 2)]), as.character(designStandard[["Block"]][(n / 2 + 1):n]))
  expect_equal(as.vector(table(designRandom[["Block"]], designRandom[["x_cat1"]])), rep(c(11, 11, 11), 2)) # runs per block and level
  expect_gt(levelSwitches(designRandom), 1)
})
