# doeFactorial-blockedStandardOrder ----
local({
context("DoE Factorial Design: standard order of blocked designs with centre points")

# Blocked designs label their runs "<run>.<block>.<run in block>" and their centre points "0.<block>.0" (FrF2),
# the Standard Order numbers every run once: the factorial runs keep their number, the centre points follow them, block by block
# (jasp-stats/jasp-issues#4696)

blockedStandardOrderOptions <- function(blocks = "2", centerpoints = 2, replications = 1, runOrder = "runOrderStandard") {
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
  options$runOrder <- runOrder
  options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(4, 8)),
                                  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
  options$selectedRow <- 1 # full factorial, 8 runs
  options$blocks <- blocks
  options$centerpoints <- centerpoints
  options$replications <- replications
  options$setSeed <- TRUE
  return(options)
}

blockedStandardOrderDesign <- function(options) {
  set.seed(1)
  results <- runAnalysis("doeFactorial", "debug.csv", options)
  design <- do.call(rbind, lapply(results[["results"]][["displayDesign"]][["data"]], as.data.frame))
  design[c("ro", "sro", "A", "B", "C", "Block")]
}

standardDesign   <- blockedStandardOrderDesign(blockedStandardOrderOptions())
randomDesign     <- blockedStandardOrderDesign(blockedStandardOrderOptions(runOrder = "runOrderRandom"))
noCenterDesign   <- blockedStandardOrderDesign(blockedStandardOrderOptions(centerpoints = 0))

test_that("Blocked design with centre points: Standard Order numbers every run once", {
  # base: 1, 1, 2, 2 for the four centre points and 3 to 10 for the factorial runs
  expect_equal(standardDesign[["sro"]], 1:12)
  expect_equal(sort(standardDesign[["ro"]]), 1:12)
  centerPoints <- standardDesign[standardDesign[["A"]] == 0, ]
  expect_equal(centerPoints[["sro"]], 9:12)
  expect_equal(centerPoints[["Block"]], c(1, 1, 2, 2))
  expect_true(all(centerPoints[c("B", "C")] == 0))
})

test_that("Blocked design with centre points: the factorial runs keep the Standard Order of the design without centre points", {
  expect_equal(noCenterDesign[["sro"]], 1:8)
  factorialRuns <- standardDesign[standardDesign[["A"]] != 0, ]
  rownames(factorialRuns) <- NULL
  expect_equal(factorialRuns[c("sro", "A", "B", "C", "Block")], noCenterDesign[c("sro", "A", "B", "C", "Block")])
})

test_that("Blocked design with centre points in run order: run order and standard order identify the same runs", {
  expect_equal(randomDesign[["ro"]], 1:12)
  expect_equal(sort(randomDesign[["sro"]]), 1:12)
  inStandardOrder <- randomDesign[order(randomDesign[["sro"]]), ]
  rownames(inStandardOrder) <- NULL
  expect_equal(inStandardOrder, standardDesign)
  # the factorial runs are numbered as in the FrF2 labels "<run>.<block>.<run in block>"
  reference <- FrF2::FrF2(nfactors = 3, nruns = 8, ncenter = 2, blocks = 2, alias.block.2fis = TRUE,
                          seed = blockedStandardOrderOptions()$seed)
  labels <- as.character(DoE.base::run.order(reference)[["run.no.in.std.order"]])
  run <- as.numeric(sub("\\..*$", "", labels))
  expect_equal(randomDesign[["sro"]][run > 0], run[run > 0])
  expect_equal(randomDesign[["Block"]], as.numeric(sub("^[0-9]+\\.([0-9]+)\\..*$", "\\1", labels)))
})

test_that("Replicated blocked design with centre points: Standard Order numbers every run of a replicate once", {
  options <- blockedStandardOrderOptions(replications = 2)
  set.seed(1)
  results <- runAnalysis("doeFactorial", "debug.csv", options)
  design <- do.call(rbind, lapply(results[["results"]][["displayDesign"]][["data"]], as.data.frame))
  expect_equal(nrow(design), 24)
  for (r in 1:2)
    expect_equal(sort(design[["sro"]][design[["Replication"]] == r]), 1:12)
  expect_true(all(design[["sro"]][design[["A"]] == 0] > 8))
})
})

# doeFactorial-collision ----
local({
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


test_that("Factor names that match metadata retain their values in the table and export", {
  options <- replicatedDesignOptions(blocks = "2", replications = 2, centerpoints = 2)
  options$categoricalVariables[[1]][["values"]] <- c("Block", "Replication", "Response")
  options$categoricalVariables[[2]][["values"]][2] <- "a, low"
  options$codedOutput <- FALSE
  options$actualExporter <- TRUE
  options$exportDesignFile <- tempfile(fileext = ".csv")
  on.exit(unlink(options$exportDesignFile))
  result <- runAnalysis("doeFactorial", "debug.csv", options)
  table <- replicatedDesignTable(result)
  exported <- read.csv(options$exportDesignFile, check.names = FALSE)
  expect_equal(names(exported), c("RunOrder", "StandardOrder", "Block", "Replication", "Response", "Block.1", "Replication.1", "Response.1"))
  expect_equal(nrow(exported), 24)
  expect_true(all(exported$Block %in% c("a", "b", "center")))
  expect_true(all(exported$Replication %in% c("a, low", "b", "center")))
  expect_true("a, low" %in% exported$Replication)
  expect_true(all(exported$Response %in% c("a", "b", "center")))
  expect_equal(sort(unique(exported$Block.1)), 1:4)
  expect_equal(sort(unique(exported$Replication.1)), 1:2)
  expect_equal(ncol(table$data), 7)
  titles <- vapply(result[["results"]][["displayDesign"]][["schema"]][["fields"]], function(field) field[["title"]], character(1))
  expect_equal(titles, c("Run Order", "Standard Order", "Block", "Replication", "Response", "Block (design)", "Replication (design)"))
})
})

# doeFactorial-seedPersistence ----
local({
context("[Quality Control] DoE Factorial Design - run order seed persistence")

# Without "Set seed", the run order is randomized with the seed in the hidden option `randomSeed`, which the
# form draws once when the analysis is created and which is saved in the .jasp file. jaspTools rebuilds the
# form on every runAnalysis(), so a fresh analysis draws a new randomSeed per run; a reopened file is mimicked
# by passing the stored randomSeed explicitly. Each runAnalysis() also starts with an empty jaspResults, as
# after reopening a file saved without the analysis state.

.doeSeedOptions <- function() {
  options <- analysisOptions("doeFactorial")
  options$actualExporter <- FALSE
  options$numberOfCategorical <- 5
  options$categoricalVariables <- list(
    list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 1", values = c("A", "B", "C", "D", "E")),
    list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 2", values = c("a", "a", "a", "a", "a")),
    list(levels = c("Row 0", "Row 1", "Row 2", "Row 3", "Row 4"), name = "data 3", values = c("b", "b", "b", "b", "b")))
  options$codedOutput <- TRUE
  options$displayDesign <- TRUE
  options$exportDesignFile <- ""
  options$factorialType <- "factorialTypeDefault"
  options$runOrder <- "runOrderRandom"
  options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 1", values = c(8, 16, 32)),
                                  list(levels = c("Row 0", "Row 1", "Row 2"), name = "data 2", values = c(0, 0, 0)))
  options$selectedRow <- 1 # 1/2 fraction, 16 runs, resolution V
  options$setSeed <- FALSE
  options
}

.doeSeedStdOrder <- function(results) {
  vapply(results[["results"]][["displayDesign"]][["data"]], function(row) row[["sro"]], numeric(1))
}

.doeSeedFootnotes <- function(results) {
  vapply(results[["results"]][["displayDesign"]][["footnotes"]], function(x) x[["text"]], character(1))
}

test_that("Without Set seed, the stored seed gives the same run order in every run", {
  options <- .doeSeedOptions()
  options$randomSeed <- 123456
  set.seed(1)
  results1 <- runAnalysis("doeFactorial", "debug.csv", options)
  set.seed(99)
  results2 <- runAnalysis("doeFactorial", "debug.csv", options)
  options$codedOutput <- FALSE
  set.seed(7)
  results3 <- runAnalysis("doeFactorial", "debug.csv", options)

  expect_equal(.doeSeedStdOrder(results1), c(12, 10, 15, 1, 7, 6, 4, 11, 2, 3, 16, 5, 8, 9, 13, 14))
  expect_equal(.doeSeedStdOrder(results2), .doeSeedStdOrder(results1))
  expect_equal(.doeSeedStdOrder(results3), .doeSeedStdOrder(results1))
  expect_true("Run order randomized with seed 123456." %in% .doeSeedFootnotes(results1))
})

test_that("Without Set seed, a new analysis shows its drawn seed, which reproduces the run order", {
  options <- .doeSeedOptions()
  set.seed(1)
  results1 <- runAnalysis("doeFactorial", "debug.csv", options)
  footnote <- grep("^Run order randomized with seed ", .doeSeedFootnotes(results1), value = TRUE)
  expect_length(footnote, 1)
  seed <- as.numeric(sub("^Run order randomized with seed (\\d+)\\.$", "\\1", footnote))
  expect_true(seed >= 1 && seed <= 999999)

  options$randomSeed <- seed # as stored in the saved file
  set.seed(99)
  results2 <- runAnalysis("doeFactorial", "debug.csv", options)
  expect_equal(.doeSeedStdOrder(results2), .doeSeedStdOrder(results1))
})

test_that("With Set seed, the set seed is used and shown", {
  options <- .doeSeedOptions()
  options$setSeed <- TRUE
  options$seed <- 123456
  options$randomSeed <- 1
  results1 <- runAnalysis("doeFactorial", "debug.csv", options)
  options$randomSeed <- 2
  results2 <- runAnalysis("doeFactorial", "debug.csv", options)

  expect_equal(.doeSeedStdOrder(results1), c(12, 10, 15, 1, 7, 6, 4, 11, 2, 3, 16, 5, 8, 9, 13, 14))
  expect_equal(.doeSeedStdOrder(results2), .doeSeedStdOrder(results1))
  expect_true("Run order randomized with seed 123456." %in% .doeSeedFootnotes(results1))
})
})

# doeFactorial-unusedBlocksCenterpoints ----
local({
context("[Quality Control] DoE Factorial Design - unused blocks and centre points")

# Split-plot designs have no blocks and no centre points, and designs with a specified generator have no blocks. The form
# disables these controls, but a disabled control keeps its value, so leftover values must not change the summary or the
# design (jasp-stats/jasp-issues#4695)

unusedSettingsOptions <- function(factorialType, blocks, centerpoints) {
  options <- analysisOptions("doeFactorial")
  options$actualExporter <- FALSE
  options$numberOfCategorical <- 4
  rowNames <- paste("Row", 0:3)
  options$categoricalVariables <- list(
    list(levels = rowNames, name = "data 1", values = c("A", "B", "C", "D")),
    list(levels = rowNames, name = "data 2", values = rep("a", 4)),
    list(levels = rowNames, name = "data 3", values = rep("b", 4)))
  options$codedOutput <- TRUE
  options$displayDesign <- TRUE
  options$exportDesignFile <- ""
  options$factorialType <- factorialType
  options$runOrder <- "runOrderStandard"
  options$selectedDesign2 <- list(list(levels = c("Row 0", "Row 1"), name = "data 1", values = c(8, 16)),
                                  list(levels = c("Row 0", "Row 1"), name = "data 2", values = c(0, 0)))
  options$selectedRow <- 0 # 1/2 fraction, 8 runs
  options$blocks <- blocks
  options$centerpoints <- centerpoints
  options$setSeed <- TRUE
  options
}

unusedSettingsDesign <- function(results) {
  table <- results[["results"]][["displayDesign"]]
  list(columns = vapply(table[["schema"]][["fields"]], function(field) field[["name"]], character(1)),
       data = do.call(rbind, lapply(table[["data"]], as.data.frame)))
}

unusedSettingsSummary <- function(results) {
  summary <- results[["results"]][["doeFactorialDesignSummaryTable"]][["data"]][[1]]
  unlist(summary[c("baseRuns", "baseBlocks", "centerpoints", "totalRuns", "totalBlocks")])
}

options <- unusedSettingsOptions("factorialTypeSplit", blocks = "2", centerpoints = 2)
options$factorialDesignTypeSplitPlotNumberHardToChangeFactors <- 1
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("Split-plot design ignores leftover Blocks and Centre points", {
  expect_equal(unusedSettingsSummary(results),
               c(baseRuns = 8, baseBlocks = 1, centerpoints = 0, totalRuns = 8, totalBlocks = 1))
  design <- unusedSettingsDesign(results)
  expect_false("Block" %in% design$columns)
  expect_equal(nrow(design$data), 8)
  factors <- design$data[c("A", "B", "C", "D")]
  expect_equal(sort(unique(unlist(factors))), c(-1, 1))
  expect_true(all(colSums(factors) == 0)) # balanced: 4 runs at -1 and 4 at 1 per factor
})

options <- unusedSettingsOptions("factorialTypeSpecify", blocks = "2", centerpoints = 0)
options$factorialTypeSpecifyGenerators <- "D=ABC"
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("Design with a specified generator ignores Blocks", {
  expect_equal(unusedSettingsSummary(results),
               c(baseRuns = 8, baseBlocks = 1, centerpoints = 0, totalRuns = 8, totalBlocks = 1))
  design <- unusedSettingsDesign(results)
  expect_false("Block" %in% design$columns)
  expect_equal(nrow(design$data), 8)
  factors <- design$data[c("A", "B", "C", "D")]
  expect_equal(sort(unique(unlist(factors))), c(-1, 1))
  expect_equal(factors[["D"]], factors[["A"]] * factors[["B"]] * factors[["C"]]) # D = ABC
})

options <- unusedSettingsOptions("factorialTypeSpecify", blocks = "2", centerpoints = 2)
options$factorialTypeSpecifyGenerators <- "D=ABC"
set.seed(1)
results <- runAnalysis("doeFactorial", "debug.csv", options)

test_that("Design with a specified generator: centre points counted once, as in the design table", {
  expect_equal(unusedSettingsSummary(results),
               c(baseRuns = 8, baseBlocks = 1, centerpoints = 2, totalRuns = 10, totalBlocks = 1))
  design <- unusedSettingsDesign(results)
  expect_equal(nrow(design$data), 10)
  centre <- rowSums(design$data[c("A", "B", "C", "D")] == 0) == 4
  expect_equal(sum(centre), 2)
  expect_equal(sort(unique(unlist(design$data[!centre, c("A", "B", "C", "D")]))), c(-1, 1))
})
})
