# msaAttribute-ci-boundaries ----
context("Agreement exact confidence interval boundaries")

.aacInversion <- function(m, n) {
  # Invert binomial tail probabilities directly, without beta/F quantiles.
  lower <- if (m == 0) 0 else stats::uniroot(function(p)
    stats::pbinom(m - 1, n, p, lower.tail = FALSE) - 0.025, c(0, 1), tol = 1e-12)$root
  upper <- if (m == n) 1 else stats::uniroot(function(p)
    stats::pbinom(m, n, p) - 0.025, c(0, 1), tol = 1e-12)$root
  round(c(lower, upper) * 100, 3)
}

test_that("mixed boundaries and interior cases match independent binomial inversion", {
  m <- c(0, 1, 9, 10)
  result <- jaspQualityControl:::.AAACI(m, 10)
  expected <- vapply(m, .aacInversion, numeric(2), n = 10)
  expect_equal(result$lower, expected[1, ])
  expect_equal(result$upper, expected[2, ])
  expect_equal(result$lower, c(0, 0.253, 55.498, 69.150))
  expect_equal(result$upper, c(30.850, 44.502, 99.747, 100))
  expect_equal(jaspQualityControl:::.AAACI(0, c(1, 10))$lower, c(0, 0))
})

test_that("all interior values retain the existing rounded F formula", {
  for (n in c(2, 10, 100)) {
    m <- seq_len(n - 1)
    lowerF <- stats::qf(0.025, 2 * m, 2 * (n - m + 1))
    upperF <- stats::qf(0.975, 2 * (m + 1), 2 * (n - m))
    expected <- list(lower = round(100 * m * lowerF / (n - m + 1 + m * lowerF), 3),
                     upper = round(100 * (m + 1) * upperF / (n - m + (m + 1) * upperF), 3))
    expect_equal(jaspQualityControl:::.AAACI(m, n), expected)
  }
})

test_that("zero observations and invalid counts have no interval", {
  result <- jaspQualityControl:::.AAACI(c(0, -1, 11, 0.5, NA, Inf, 1, 1, 1),
                                       c(0, 10, 10, 10, 10, 10, -1, 1.5, NA))
  expect_true(all(is.na(result$lower)))
  expect_true(all(is.na(result$upper)))
  expect_equal(jaspQualityControl:::.AAACI(numeric(), numeric()), list(lower = numeric(), upper = numeric()))
})

.aacData <- data.frame(part = rep(1:10, 2), appraiser = rep(c("A", "B"), each = 10),
                       first = rep(rep(c("yes", "no"), 5), 2),
                       second = c(rep(c("yes", "no"), 5), rep(c("no", "yes"), 5)),
                       standard = rep(rep(c("yes", "no"), 5), 2))

test_that("agreement tables and error bars include finite boundary endpoints", {
  for (wide in c(TRUE, FALSE)) {
    data <- .aacData
    if (!wide) {
      data <- tidyr::pivot_longer(data, c("first", "second"), names_to = "set", values_to = "rating")
      data <- data[c("part", "appraiser", "standard", "rating")]
    }
    for (standard in c("", "standard")) {
      options <- jaspTools::analysisOptions("msaAttribute")
      options$dataFormat <- if (wide) "wideFormat" else "longFormat"
      options$measurementsWideFormat <- c("first", "second")
      options$partWideFormat <- "part"
      options$operatorWideFormat <- "appraiser"
      options$standardWideFormat <- standard
      options$measurementLongFormat <- "rating"
      options$partLongFormat <- "part"
      options$operatorLongFormat <- "appraiser"
      options$standardLongFormat <- standard
      options$cohensKappa <- FALSE
      options$fleissKappa <- FALSE
      options$kendallsTau <- FALSE
      options$positiveReference <- ""
      result <- jaspTools::runAnalysis("msaAttribute", data, options, view = FALSE)
      expect_identical(result$status, "complete")
      output <- result$results$AAAtableGraphs$collection
      for (key in c("Within", "Between", if (standard != "") c("EachVsStandard", "AllVsStandard"))) {
        table <- output[[paste0("AAAtableGraphs_", key)]]
        expect_gt(length(table$data), 0)
        for (row in table$data) {
          expected <- .aacInversion(row$Matched, row$Inspected)
          expect_equal(c(row$CIL, row$CIU), expected)
        }
      }
      for (key in c("PlotWithin", if (standard != "") "PlotVs")) {
        plot <- result$state$figures[[output[[paste0("AAAtableGraphs_", key)]]$data]]$obj
        layerIndex <- which(vapply(plot$layers, function(layer)
          inherits(layer$geom, "GeomErrorbar"), logical(1)))[1]
        errorBars <- ggplot2::ggplot_build(plot)$data[[layerIndex]]
        expect_equal(errorBars$ymin, c(69.150, 0))
        expect_equal(errorBars$ymax, c(100, 30.850))
      }
    }
  }
})

# msaAttribute-missFalseAlarm ----
context("Attribute Agreement Analysis - miss and false alarm rates")

# AIAG-like Go/No-Go study: 24 No-Go and 26 Go parts, 3 appraisers x 3 trials. The error counts give the
# AIAG rates with good = "Go": miss 4/72, 7/72, 2/72 (5.56, 9.72, 2.78 %), false alarm 13/78, 6/78, 11/78
# (16.67, 7.69, 14.1 %). They must not depend on whether the positive reference is the good or the bad category.
.msaAttributeGoNoGoData <- function() {
  ref    <- c(rep("No-Go", 24), rep("Go", 26))
  misses <- c(A = 4, B = 7, C = 2)
  falses <- c(A = 13, B = 6, C = 11)
  rows <- list()
  for (op in names(misses)) {
    for (trial in 1:3) {
      res <- ref
      if (trial == 1) {
        res[seq_len(misses[[op]])]      <- "Go"
        res[24 + seq_len(falses[[op]])] <- "No-Go"
      }
      rows[[length(rows) + 1]] <- data.frame(Part = 1:50, Operator = op, Results = res, Reference = ref)
    }
  }
  return(do.call(rbind, rows))
}

.msaAttributeGoNoGoTable <- function(positiveReference, positiveReferenceCategory) {
  options <- analysisOptions("msaAttribute")
  options$dataFormat <- "longFormat"
  options$operatorLongFormat <- "Operator"
  options$partLongFormat <- "Part"
  options$measurementLongFormat <- "Results"
  options$standardLongFormat <- "Reference"
  options$cohensKappa <- TRUE
  options$fleissKappa <- TRUE
  options$kendallsTau <- FALSE
  options$positiveReference <- positiveReference
  options$positiveReferenceCategory <- positiveReferenceCategory
  results <- runAnalysis("msaAttribute", .msaAttributeGoNoGoData(), options, makeTests = FALSE)
  return(results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_StudyEffectiveness"]])
}

expectedRows <- list("A", "66 (unacceptable)", "16.67 (unacceptable)", "5.56 (unacceptable)",
                     "B", "74 (unacceptable)", "7.69 (marginally acceptable)", "9.72 (unacceptable)",
                     "C", "74 (unacceptable)", "14.1 (unacceptable)", "2.78 (marginally acceptable)")

test_that("Miss and false alarm rates with the accept category as positive reference", {
  table <- .msaAttributeGoNoGoTable("Go", "accept")
  jaspTools::expect_equal_tables(table[["data"]], expectedRows)
  footnotes <- vapply(table[["footnotes"]], function(f) f[["text"]], character(1))
  expect_true(any(startsWith(footnotes, "Accept (good) category: Go.")))
})

test_that("Miss and false alarm rates with the reject category as positive reference", {
  table <- .msaAttributeGoNoGoTable("No-Go", "reject")
  jaspTools::expect_equal_tables(table[["data"]], expectedRows)
  footnotes <- vapply(table[["footnotes"]], function(f) f[["text"]], character(1))
  expect_true(any(startsWith(footnotes, "Accept (good) category: Go.")))
})

# msaAttribute-positiveReferenceMultiCategory ----
context("Attribute Agreement Analysis - positive reference with more than two categories")

# jasp-stats/jasp-issues#4699: ratings and standard with three categories (low/mid/high). A positive reference
# only matters for the miss and false alarm rates, which need two categories; it must not replace the
# agreement tables and plots, and the study effectiveness summary must say why it has no rates.
.msaAttributeThreeCategoryData <- function() {
  data.frame(Operator = rep(c("A", "B"), each = 4),
             Part     = rep(1:4, 2),
             T1       = c("low", "mid", "high", "low", "low", "mid", "high", "mid"),
             T2       = c("low", "mid", "mid",  "low", "mid", "mid", "high", "low"),
             Ref      = c("low", "mid", "high", "mid", "low", "mid", "high", "mid"),
             stringsAsFactors = FALSE)
}

.msaAttributeWideOptions <- function(positiveReference, cohensKappa) {
  options <- analysisOptions("msaAttribute")
  options$dataFormat <- "wideFormat"
  options$operatorWideFormat <- "Operator"
  options$partWideFormat <- "Part"
  options$measurementsWideFormat <- c("T1", "T2")
  options$measurementsWideFormat.types <- c("nominal", "nominal")
  options$standardWideFormat <- "Ref"
  options$standardWideFormat.types <- "nominal"
  options$kendallsTau <- FALSE
  options$fleissKappa <- TRUE
  options$cohensKappa <- cohensKappa
  options$positiveReference <- positiveReference
  options$positiveReferenceCategory <- "accept"
  return(options)
}

agreementTables <- c("AAAtableGraphs_Within", "AAAtableGraphs_Between", "AAAtableGraphs_EachVsStandard",
                     "AAAtableGraphs_AllVsStandard")

test_that("A positive reference with three categories keeps the agreement tables and plots", {
  withoutReference <- runAnalysis("msaAttribute", .msaAttributeThreeCategoryData(),
                                  .msaAttributeWideOptions("", FALSE), makeTests = FALSE)
  withReference    <- runAnalysis("msaAttribute", .msaAttributeThreeCategoryData(),
                                  .msaAttributeWideOptions("high", TRUE), makeTests = FALSE)

  expect_equal(withReference[["status"]], "complete")
  aaaWithout <- withoutReference[["results"]][["AAAtableGraphs"]][["collection"]]
  aaa        <- withReference[["results"]][["AAAtableGraphs"]][["collection"]]

  # Hand counts: within A 3/4 (part 3 differs), B 2/4 (parts 1, 4); each vs standard 2/4 for both;
  # between and all vs standard 1/4 (only part 2 is "mid" everywhere).
  jaspTools::expect_snapshot_table(aaaWithout[["AAAtableGraphs_Within"]], "a-positive-reference-with-three-categories-and-plots-aa-atable-graphs-within")
  jaspTools::expect_snapshot_table(aaaWithout[["AAAtableGraphs_EachVsStandard"]], "a-positive-reference-with-three-categories-aa-atable-graphs-each-vs-standard")
  jaspTools::expect_snapshot_table(aaaWithout[["AAAtableGraphs_Between"]], "a-positive-reference-with-three-categories-and-plots-aa-atable-graphs-between")
  jaspTools::expect_snapshot_table(aaaWithout[["AAAtableGraphs_AllVsStandard"]], "a-positive-reference-with-three-categories-aa-atable-graphs-all-vs-standard")

  for (name in agreementTables) {
    expect_false(is.null(aaa[[name]]), info = name)
    expect_null(aaa[[name]][["error"]], info = name)
    expect_equal(aaa[[name]][["data"]], aaaWithout[[name]][["data"]], info = name)
  }
  expect_false(is.null(aaa[["AAAtableGraphs_PlotWithin"]]))
  expect_false(is.null(aaa[["AAAtableGraphs_PlotVs"]]))

  effectiveness <- aaa[["AAAtableGraphs_StudyEffectiveness"]]
  expect_equal(effectiveness[["error"]][["errorMessage"]],
               "The miss rate and false alarm rate need exactly two categories in the results and the standard.")

  # Cohen's kappa (unweighted) does not need two categories: A 0.4286, B 0.6, all 0.5122.
  cohen <- withReference[["results"]][["cohensKappa"]]
  expect_null(cohen[["error"]])
  jaspTools::expect_snapshot_table(cohen, "a-positive-reference-with-three-categories-the-agreement-tables-and-plots-cohen")
})

test_that("Two categories still give the miss and false alarm rates", {
  data <- data.frame(Operator = rep(c("A", "B"), each = 5),
                     Part     = rep(1:5, 2),
                     T1       = c("Go", "NoGo", "Go", "NoGo", "Go", "Go", "NoGo", "Go", "Go", "NoGo"),
                     T2       = c("Go", "NoGo", "NoGo", "NoGo", "Go", "NoGo", "NoGo", "Go", "NoGo", "NoGo"),
                     Ref      = rep(c("Go", "NoGo", "Go", "Go", "NoGo"), 2),
                     stringsAsFactors = FALSE)
  options <- .msaAttributeWideOptions("Go", TRUE)
  results <- runAnalysis("msaAttribute", data, options, makeTests = FALSE)
  effectiveness <- results[["results"]][["AAAtableGraphs"]][["collection"]][["AAAtableGraphs_StudyEffectiveness"]]
  expect_null(effectiveness[["error"]])
  # A: miss 2/4 Go ratings of NoGo parts, false alarm 3/6 NoGo ratings of Go parts, effectiveness 2/5.
  # B: miss 0/4, false alarm 2/6, effectiveness 3/5.
  jaspTools::expect_snapshot_table(effectiveness, "two-categories-still-give-the-miss-and-false-alarm-rates")
})

test_that("Different binary categories do not produce decision rates", {
  data <- data.frame(Operator = rep(c("A", "B"), each = 4), Part = rep(1:4, 2),
                     T1 = rep(c("Go", "NoGo", "Go", "NoGo"), 2),
                     T2 = rep(c("Go", "NoGo", "NoGo", "Go"), 2),
                     Ref = rep(c("Go", "Reject", "Go", "Reject"), 2))
  withoutReference <- runAnalysis("msaAttribute", data, .msaAttributeWideOptions("", FALSE), makeTests = FALSE)
  expected <- withoutReference[["results"]][["AAAtableGraphs"]][["collection"]]
  for (category in c("accept", "reject")) {
    options <- .msaAttributeWideOptions("Go", TRUE)
    options$positiveReferenceCategory <- category
    results <- runAnalysis("msaAttribute", data, options, makeTests = FALSE)
    aaa <- results[["results"]][["AAAtableGraphs"]][["collection"]]
    expect_equal(aaa[["AAAtableGraphs_StudyEffectiveness"]][["error"]][["errorMessage"]],
                 "The results and the standard must have the same categories to calculate miss and false alarm rates.")
    for (name in agreementTables)
      expect_equal(aaa[[name]][["data"]], expected[[name]][["data"]], info = name)
  }
})

test_that("A standard with one observed category reports the binary-category requirement", {
  data <- data.frame(Operator = rep(c("A", "B"), each = 4), Part = rep(1:4, 2),
                     T1 = rep(c("Go", "NoGo", "Go", "NoGo"), 2),
                     T2 = rep(c("Go", "NoGo", "NoGo", "Go"), 2), Ref = rep("Go", 8))
  results <- runAnalysis("msaAttribute", data, .msaAttributeWideOptions("Go", TRUE), makeTests = FALSE)
  aaa <- results[["results"]][["AAAtableGraphs"]][["collection"]]
  expect_equal(aaa[["AAAtableGraphs_StudyEffectiveness"]][["error"]][["errorMessage"]],
               "The miss rate and false alarm rate need exactly two categories in the results and the standard.")
  expect_null(aaa[["AAAtableGraphs_AllVsStandard"]][["error"]])
})

test_that("A positive reference without a Standard keeps the agreement output", {
  data <- data.frame(
    Operator = c("A", "A", "B", "B"),
    Part = c("1", "2", "1", "2"),
    T1 = c("low", "mid", "low", "mid"),
    T2 = c("low", "mid", "mid", "mid"),
    stringsAsFactors = FALSE
  )
  options <- jaspTools::analysisOptions("msaAttribute")
  options$dataFormat <- "wideFormat"
  options$operatorWideFormat <- "Operator"
  options$operatorWideFormat.types <- "nominal"
  options$partWideFormat <- "Part"
  options$partWideFormat.types <- "nominal"
  options$measurementsWideFormat <- c("T1", "T2")
  options$measurementsWideFormat.types <- c("nominal", "nominal")
  options$standardWideFormat <- ""
  options$standardWideFormat.types <- NULL
  options$positiveReference <- "low"
  options$cohensKappa <- FALSE
  options$fleissKappa <- TRUE
  options$kendallsTau <- FALSE

  result <- jaspTools::runAnalysis("msaAttribute", data, options, makeTests = FALSE)
  collection <- result[["results"]][["AAAtableGraphs"]][["collection"]]
  within <- collection[["AAAtableGraphs_Within"]][["data"]]
  between <- collection[["AAAtableGraphs_Between"]][["data"]]
  percentages <- c(
    if (length(within) >= 1L) within[[1L]][["Percent"]] else NA_real_,
    if (length(within) >= 2L) within[[2L]][["Percent"]] else NA_real_,
    if (length(between) >= 1L) between[[1L]][["Percent"]] else NA_real_
  )

  expect_identical(result[["status"]], "complete")
  expect_equal(percentages, c(100, 50, 50))
  expect_null(collection[["AAAtableGraphs_StudyEffectiveness"]])
})
