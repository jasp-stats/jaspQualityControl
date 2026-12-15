context("Attribute Agreement Analysis")

# Long format ####

## AAA and Fleiss' Kappa ####

options <- analysisOptions("msaAttribute")
options$dataFormat <- "longFormat"
options$operatorLongFormat <- "Operator"
options$partLongFormat <- "Part"
options$measurementLongFormat <- c("Results")
options$standardLongFormat <- "Reference"
options$cohensKappa <- TRUE
options$fleissKappa <- TRUE
options$positiveReference <- "Yes"
results <- runAnalysis("msaAttribute", "datasets/msaAttributeAgreement/msaAttributeKappa_long.csv", options)

test_that("LF1.1 AAA and Fleiss - All Appraisers vs Standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  jaspTools::expect_snapshot_table(table, "lf1-1-aaa-and-fleiss-all-appraisers-vs-standard")
})

test_that("LF1.2 AAA and Fleiss - Between Appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "lf1-2-aaa-and-fleiss-between-appraisers")
})

test_that("LF1.3 AAA and Fleiss - Each Appraiser vs Standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_EachVsStandard"]]
  jaspTools::expect_snapshot_table(table, "lf1-3-aaa-and-fleiss-each-appraiser-vs-standard")
})

test_that("LF1.4 AAA and Fleiss - Each Appraiser vs Standard plot matches", {
  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotVs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_each-appraiser-vs-standard")
})

test_that("LF1.5 AAA and Fleiss - Within Appraisers plot matches", {
  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotWithin"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF1_within-appraisers")
})

test_that("LF1.6 AAA and Fleiss - Study effectiveness summary table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_StudyEffectiveness"]]
  jaspTools::expect_snapshot_table(table, "lf1-6-aaa-and-fleiss-study-effectiveness-summary")
})

test_that("LF1.7 AAA and Fleiss - Within Appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Within"]]
  jaspTools::expect_snapshot_table(table, "lf1-7-aaa-and-fleiss-within-appraisers")
})

test_that("LF1.8 AAA and Fleiss - Cohen's Kappa for Appraiser vs Standard table results match", {
  table <- results[["results"]][["cohensKappa"]]
  jaspTools::expect_snapshot_table(table, "lf1-8-aaa-and-fleiss-cohen-s-kappa-for-appraiser-vs-standard")
})

test_that("LF1.9 AAA and Fleiss - Cohen's Kappa correlations summary table results match", {
  table <- results[["results"]][["cohensKappaCor"]]
  jaspTools::expect_snapshot_table(table, "lf1-9-aaa-and-fleiss-cohen-s-kappa-correlations-summary")
})

test_that("LF1.10 AAA and Fleiss - Fleiss' Kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "lf1-10-aaa-and-fleiss-fleiss-kappa")
})

## Kendall's Tau ####
options <- analysisOptions("msaAttribute")
options$dataFormat <- "longFormat"
options$operatorLongFormat <- "Operator"
options$partLongFormat <- "Sample"
options$measurementLongFormat <- c("Rating")
options$standardLongFormat <- "Agreed"
options$fleissKappa <- TRUE
options$cohensKappa <- TRUE
options$positiveReference <- ""
options$kendallsTau <- TRUE
results <- runAnalysis("msaAttribute", "datasets/msaAttributeAgreement/msaAttributeTau_long.csv", options)

test_that("LF2.1 Kendall Tau - All appraisers vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  jaspTools::expect_snapshot_table(table, "lf2-1-kendall-tau-all-appraisers-vs-standard")
})

test_that("LF2.2 Kendall Tau - Between appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "lf2-2-kendall-tau-between-appraisers")
})

test_that("LF2.3 Kendall Tau - Each appraiser vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_EachVsStandard"]]
  jaspTools::expect_snapshot_table(table, "lf2-3-kendall-tau-each-appraiser-vs-standard")
})

test_that("LF2.4 Kendall Tau - Each Appraiser vs Standard plot matches", {
  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotVs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "LF2_each-appraiser-vs-standard")
})

test_that("LF2.5 Kendall Tau - Kendall's tau table results match", {
  table <- results[["results"]][["KendallTau"]]
  jaspTools::expect_snapshot_table(table, "lf2-5-kendall-tau-kendall-s-tau")
})

test_that("LF2.6 Kendall Tau - Cohen's kappa for appraiser vs standard table results match", {
  table <- results[["results"]][["cohensKappa"]]
  jaspTools::expect_snapshot_table(table, "lf2-6-kendall-tau-cohen-s-kappa-for-appraiser-vs-standard")
})

test_that("LF2.7 Kendall Tau - Cohen's kappa correlations summary table results match", {
  table <- results[["results"]][["cohensKappaCor"]]
  jaspTools::expect_snapshot_table(table, "lf2-7-kendall-tau-cohen-s-kappa-correlations-summary")
})

test_that("LF2.8 Kendall Tau - Fleiss' kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "lf2-8-kendall-tau-fleiss-kappa")
})

## Rows in run order ####
# Agreement between appraisers matches the appraisers' ratings by part, not by row position (INTERNAL-jasp#2812).
# Run order: each trial round rates the parts in a random order, appraisers interleaved. Trial k of a part
# stays the k-th row of that part, as Fleiss' kappa vs standard averages the kappas of the trials (as in Minitab).
options <- analysisOptions("msaAttribute")
options$dataFormat <- "longFormat"
options$operatorLongFormat <- "Operator"
options$partLongFormat <- "Part"
options$measurementLongFormat <- c("Results")
options$standardLongFormat <- "Reference"
options$cohensKappa <- TRUE
options$fleissKappa <- TRUE
options$positiveReference <- "Yes"
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeKappa_long.csv")
dataset <- dataset[c("Part", "Operator", "Results", "Reference")]
trial <- ave(seq_len(nrow(dataset)), dataset$Operator, dataset$Part, FUN = seq_along)
set.seed(1)
runOrder <- order(trial, sample(nrow(dataset)))
results <- runAnalysis("msaAttribute", dataset[runOrder, ], options)

test_that("LF3.1 Rows in run order - All appraisers vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  jaspTools::expect_snapshot_table(table, "lf3-1-rows-in-run-order-all-appraisers-vs-standard")
})

test_that("LF3.2 Rows in run order - Between appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "lf3-2-rows-in-run-order-between-appraisers")
})

test_that("LF3.3 Rows in run order - Cohen's kappa correlations summary table results match", {
  table <- results[["results"]][["cohensKappaCor"]]
  jaspTools::expect_snapshot_table(table, "lf3-3-rows-in-run-order-cohen-s-kappa-correlations-summary")
})

test_that("LF3.4 Rows in run order - Fleiss' kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "lf3-4-rows-in-run-order-fleiss-kappa")
})

## Invalid designs ####
options <- analysisOptions("msaAttribute")
options$dataFormat <- "longFormat"
options$operatorLongFormat <- "Operator"
options$partLongFormat <- "Part"
options$measurementLongFormat <- c("Results")
options$standardLongFormat <- "Reference"
options$fleissKappa <- TRUE
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeKappa_long.csv")
dataset <- dataset[c("Part", "Operator", "Results", "Reference")]
rowsMH <- which(dataset$Operator == "MH")
rowsMHPart1 <- rowsMH[dataset$Part[rowsMH] == 1]
rowsMHPart2 <- rowsMH[dataset$Part[rowsMH] == 2]
unbalancedMessage <- "Each appraiser must rate each part, and each part the same number of times."

test_that("LF4.1 Appraiser rates some parts fewer times gives an error", {
  # MH rates parts 1 to 3 twice, the other parts three times.
  results <- runAnalysis("msaAttribute", dataset[-rowsMH[match(1:3, dataset$Part[rowsMH])], ], options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], unbalancedMessage)
})

test_that("LF4.2 Appraiser rates a part fewer and another part more often gives an error", {
  # MH rates part 1 twice, part 2 four times.
  results <- runAnalysis("msaAttribute", dataset[c(setdiff(seq_len(nrow(dataset)), rowsMHPart1[1]), rowsMHPart2[1]), ], options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], unbalancedMessage)
})

test_that("LF4.3 Appraiser rates a part more often gives an error", {
  # MH rates part 1 four times.
  results <- runAnalysis("msaAttribute", dataset[c(seq_len(nrow(dataset)), rowsMHPart1[1]), ], options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], unbalancedMessage)
})

test_that("LF4.4 Reference that differs between trials gives an error", {
  differentReference <- dataset
  differentReference$Reference[rowsMHPart1[1]] <- "No"
  results <- runAnalysis("msaAttribute", differentReference, options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], "Each part must have a single reference value.")
})

# Wide Format ####

## AAA and Fleiss' Kappa ####
options <- analysisOptions("msaAttribute")
options$dataFormat <- "wideFormat"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- c("Repeat.1", "Repeat.2", "Repeat.3")
options$standardWideFormat <- "Reference"
options$fleissKappa <- TRUE
results <- runAnalysis("msaAttribute", "datasets/msaAttributeAgreement/msaAttributeKappa_wide.csv", options)

test_that("WF1.1 AAA and Fleiss - All appraisers vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  jaspTools::expect_snapshot_table(table, "wf1-1-aaa-and-fleiss-all-appraisers-vs-standard")
})

test_that("WF1.2 AAA and Fleiss - Between appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "wf1-2-aaa-and-fleiss-between-appraisers")
})

test_that("WF1.3 AAA and Fleiss - Each appraiser vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_EachVsStandard"]]
  jaspTools::expect_snapshot_table(table, "wf1-3-aaa-and-fleiss-each-appraiser-vs-standard")
})

test_that("WF1.4 AAA and Fleiss - Each Appraiser vs Standard plot matches", {
  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotVs"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_each-appraiser-vs-standard")
})

test_that("WF1.5 AAA and Fleiss - Within Appraisers plot matches", {
  plotName <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_PlotWithin"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "WF1_within-appraisers")
})

test_that("WF1.6 AAA and Fleiss - Within appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Within"]]
  jaspTools::expect_snapshot_table(table, "wf1-6-aaa-and-fleiss-within-appraisers")
})

test_that("WF1.7 AAA and Fleiss - Fleiss' kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "wf1-7-aaa-and-fleiss-fleiss-kappa")
})

## Rows in run order ####
# Agreement between appraisers matches the appraisers' ratings by part, not by row position (INTERNAL-jasp#2812).
options <- analysisOptions("msaAttribute")
options$dataFormat <- "wideFormat"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- c("Repeat.1", "Repeat.2", "Repeat.3")
options$standardWideFormat <- "Reference"
options$fleissKappa <- TRUE
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeKappa_wide.csv")
dataset <- dataset[c("Operator", "Part", "Repeat.1", "Repeat.2", "Repeat.3", "Reference")]
runOrder <- c(17, 44, 3, 29, 8, 36, 21, 12, 40, 1, 33, 25, 6, 45, 19, 10, 38, 27, 14, 2, 31, 42, 23,
              9, 35, 16, 4, 28, 41, 11, 22, 37, 5, 30, 18, 43, 13, 26, 7, 39, 20, 34, 15, 24, 32)
results <- runAnalysis("msaAttribute", dataset[runOrder, ], options)

test_that("WF2.1 Rows in run order - All appraisers vs standard table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_AllVsStandard"]]
  jaspTools::expect_snapshot_table(table, "wf2-1-rows-in-run-order-all-appraisers-vs-standard")
})

test_that("WF2.2 Rows in run order - Between appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "wf2-2-rows-in-run-order-between-appraisers")
})

test_that("WF2.3 Rows in run order - Fleiss' kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "wf2-3-rows-in-run-order-fleiss-kappa")
})

## Invalid designs ####
options <- analysisOptions("msaAttribute")
options$dataFormat <- "wideFormat"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- c("Repeat.1", "Repeat.2", "Repeat.3")
options$standardWideFormat <- "Reference"

test_that("WF3.1 Unbalanced design gives an error", {
  results <- runAnalysis("msaAttribute", dataset[-1, ], options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]],
                   "Each appraiser must rate each part, and each part the same number of times.")
})

test_that("WF3.2 More than one row per appraiser and part gives an error", {
  results <- runAnalysis("msaAttribute", rbind(dataset, dataset), options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], "Each appraiser must have exactly one row per part.")
})

test_that("WF3.3 Reference that differs between appraisers gives an error", {
  differentReference <- dataset
  differentReference$Reference[differentReference$Operator == "MH" & differentReference$Part == 1] <- "No"
  results <- runAnalysis("msaAttribute", differentReference, options)
  expect_identical(results[["status"]], "validationError")
  expect_identical(results[["results"]][["errorMessage"]], "Each part must have a single reference value.")
})

## Kendall's tau, rows in run order ####
# One trial: each appraiser rates the samples in a random order (INTERNAL-jasp#2812).
options <- analysisOptions("msaAttribute")
options$dataFormat <- "wideFormat"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Sample"
options$measurementsWideFormat <- "Rating"
options$standardWideFormat <- "Agreed"
options$fleissKappa <- TRUE
options$cohensKappa <- TRUE
options$positiveReference <- ""
options$kendallsTau <- TRUE
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeTau_long.csv")
dataset <- dataset[c("Operator", "Sample", "Rating", "Agreed")]
set.seed(1)
runOrder <- order(dataset$Operator, sample(nrow(dataset)))
results <- runAnalysis("msaAttribute", dataset[runOrder, ], options)

test_that("WF4.1 Kendall Tau, rows in run order - Between appraisers table results match", {
  table <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_Between"]]
  jaspTools::expect_snapshot_table(table, "wf4-1-kendall-tau-rows-in-run-order-between-appraisers")
})

test_that("WF4.2 Kendall Tau, rows in run order - Kendall's tau table results match", {
  table <- results[["results"]][["KendallTau"]]
  jaspTools::expect_snapshot_table(table, "wf4-2-kendall-tau-rows-in-run-order-kendall-s-tau")
})

test_that("WF4.3 Kendall Tau, rows in run order - Cohen's kappa correlations summary table results match", {
  table <- results[["results"]][["cohensKappaCor"]]
  jaspTools::expect_snapshot_table(table, "wf4-3-kendall-tau-rows-in-run-order-cohen-s-kappa-correlations-summary")
})

test_that("WF4.4 Kendall Tau, rows in run order - Fleiss' kappa table results match", {
  table <- results[["results"]][["fleissKappa"]]
  jaspTools::expect_snapshot_table(table, "wf4-4-kendall-tau-rows-in-run-order-fleiss-kappa")
})

# Trial order ####
# Trial numbers only label an appraiser's repeated ratings of a part (jasp-issues#4678), so the rating
# correlations pair every trial of one appraiser with every trial of the other on the same part.
# Reference: with m trials each, r = m * sum_i (a_i - a)(b_i - b) / sqrt(SS_a * SS_b), where a_i is the mean
# rating of part i, a the mean of all ratings and SS_a the sum of squares of all ratings around a.
allTrialPairsCor <- function(ratings1, ratings2) {
  m <- ncol(ratings1)
  m * sum((rowMeans(ratings1) - mean(ratings1)) * (rowMeans(ratings2) - mean(ratings2))) /
    sqrt(sum((ratings1 - mean(ratings1))^2) * sum((ratings2 - mean(ratings2))^2))
}
# Table cells: rows in the given order (long format: sorted, wide format: order of appearance), columns sorted
# by appraiser name, then the appraiser.
expectedCorTable <- function(ratings, rowOrder) {
  unlist(lapply(rowOrder, function(a) {
    c(lapply(sort(names(ratings)), function(b) if (a == b) "-" else round(allTrialPairsCor(ratings[[a]], ratings[[b]]), 2)), a)
  }), recursive = FALSE)
}
# Parts x trials matrix of 0/1 ratings ("Yes" = 1) per appraiser, from long data.
ratingsLong <- function(data) {
  lapply(split(data, as.character(data$Operator)), function(d) do.call(rbind, split(as.numeric(d$Results == "Yes"), d$Part)))
}

options <- analysisOptions("msaAttribute")
options$dataFormat <- "longFormat"
options$operatorLongFormat <- "Operator"
options$partLongFormat <- "Part"
options$measurementLongFormat <- c("Results")
options$standardLongFormat <- "Reference"
options$cohensKappa <- TRUE
options$fleissKappa <- TRUE
options$positiveReference <- "Yes"
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeKappa_long.csv")
dataset <- dataset[c("Part", "Operator", "Results", "Reference")]

test_that("TO1 Shuffled rows (long) - rating correlations pair all trials", {
  set.seed(3)
  shuffled <- dataset[sample(nrow(dataset)), ]
  results  <- runAnalysis("msaAttribute", shuffled, options)
  table    <- results[["results"]][["cohensKappaCor"]][["data"]]
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsLong(dataset), c("BL", "EG", "MH")))
})

test_that("TO2 Numeric appraiser names (long) - rating correlations columns match the appraisers", {
  numericNames <- dataset
  numericNames$Operator <- match(numericNames$Operator, c("EG", "BL", "MH"))
  results <- runAnalysis("msaAttribute", numericNames, options)
  table   <- results[["results"]][["cohensKappaCor"]][["data"]]
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsLong(numericNames), c("1", "2", "3")))
})

options <- analysisOptions("msaAttribute")
options$dataFormat <- "wideFormat"
options$operatorWideFormat <- "Operator"
options$partWideFormat <- "Part"
options$measurementsWideFormat <- c("Repeat.1", "Repeat.2", "Repeat.3")
options$standardWideFormat <- "Reference"
options$cohensKappa <- TRUE
options$positiveReference <- "Yes"
dataset <- read.csv("datasets/msaAttributeAgreement/msaAttributeKappa_wide.csv")
dataset <- dataset[c("Operator", "Part", "Repeat.1", "Repeat.2", "Repeat.3", "Reference")]
trials  <- c("Repeat.1", "Repeat.2", "Repeat.3")
ratingsWide <- lapply(split(dataset, dataset$Operator), function(d) as.matrix(d[order(d$Part), trials] == "Yes") * 1)

test_that("TO3 Rotated trial columns of one appraiser (wide) - rating correlations pair all trials", {
  rotated <- dataset
  isBL    <- rotated$Operator == "BL"
  rotated[isBL, trials] <- dataset[isBL, c("Repeat.2", "Repeat.3", "Repeat.1")]
  results <- runAnalysis("msaAttribute", rotated, options)
  table   <- results[["results"]][["cohensKappaCor"]][["data"]]
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsWide, unique(dataset$Operator)))
})

test_that("TO4 Trials permuted per part (wide) - rating correlations pair all trials", {
  set.seed(5)
  permuted <- dataset
  for (row in seq_len(nrow(permuted)))
    permuted[row, trials] <- dataset[row, trials][sample(3)]
  results <- runAnalysis("msaAttribute", permuted, options)
  table   <- results[["results"]][["cohensKappaCor"]][["data"]]
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsWide, unique(dataset$Operator)))
})

test_that("TO5 Perfectly correlated appraisers (wide) - correlation of 1 is shown, not replaced by the diagonal dash", {
  # BL and EG rate every part as the reference in every trial: all their trial pairs agree.
  perfect <- dataset
  for (trial in trials)
    perfect[perfect$Operator %in% c("BL", "EG"), trial] <- perfect$Reference[perfect$Operator %in% c("BL", "EG")]
  ratingsPerfect <- lapply(split(perfect, perfect$Operator), function(d) as.matrix(d[order(d$Part), trials] == "Yes") * 1)
  results <- runAnalysis("msaAttribute", perfect, options)
  table   <- results[["results"]][["cohensKappaCor"]][["data"]]
  expect_equal(allTrialPairsCor(ratingsPerfect[["BL"]], ratingsPerfect[["EG"]]), 1)
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsPerfect, unique(dataset$Operator)))
})

test_that("TO6 Numeric ratings with several trials (wide) - correlations pair all trials", {
  numericRatings <- dataset
  numericRatings[c(trials, "Reference")] <- lapply(numericRatings[c(trials, "Reference")], function(x) as.numeric(x == "Yes"))
  numericOptions <- options
  numericOptions$positiveReference <- ""
  results <- runAnalysis("msaAttribute", numericRatings, numericOptions)
  table   <- results[["results"]][["cohensKappaCor"]][["data"]]
  jaspTools::expect_equal_tables(table, expectedCorTable(ratingsWide, unique(dataset$Operator)))
})

test_that("TO7 Fleiss' kappa vs standard (long) - footnote says how trials are numbered", {
  options <- analysisOptions("msaAttribute")
  options$dataFormat <- "longFormat"
  options$operatorLongFormat <- "Operator"
  options$partLongFormat <- "Part"
  options$measurementLongFormat <- c("Results")
  options$standardLongFormat <- "Reference"
  options$fleissKappa <- TRUE
  results <- runAnalysis("msaAttribute", "datasets/msaAttributeAgreement/msaAttributeKappa_long.csv", options)
  footnotes <- results[["results"]][["fleissKappa"]][["footnotes"]]
  expect_identical(footnotes[[1]][["text"]],
                   "Averaged over trials; trial k is the k-th row of an appraiser and part in the data.")
})
