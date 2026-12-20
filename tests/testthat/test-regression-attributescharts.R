# attributesCharts-nelson ----
context("[Quality Control] Attributes charts: out-of-control tests with unequal subgroup sizes")

.nelsonRun <- function(counts, sizes, chart) {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  if (chart %in% c("pChart", "laneyPPrimeChart")) {
    options$attributesChart <- "defectives"
    options$attributesChartDefectivesChartType <- chart
  } else {
    options$attributesChart <- "defects"
    options$attributesChartDefectsChartType <- chart
  }
  jaspTools::runAnalysis("attributesCharts", data.frame(count = counts, size = sizes), options, view = FALSE)
}

.nelsonColumn <- function(results, column) {
  rows <- results$results$NelsonTable$data
  unlist(lapply(rows, `[[`, column))
}

.plotKey <- c(pChart = "PchartPlot", uChart = "UchartPlot", laneyPPrimeChart = "LaneyPPlot", laneyUPrimeChart = "LaneyUPlot")

.redPoints <- function(results, chart) {
  plot  <- results$state$figures[[results$results[[.plotKey[[chart]]]]$data]]$obj
  point <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  unname(which(plot$layers[[point]]$aes_params$fill == "red"))
}

test_that("test 1 uses each subgroup's own limits and agrees with the plot", {
  # the first subgroup is small (wide limits); subgroup 6 is beyond its own, much narrower limits
  sizes  <- rep(c(10, 1000), 6)
  counts <- c(2, 50, 1, 52, 2, 85, 1, 48, 0, 50, 2, 51)
  for (chart in c("pChart", "uChart", "laneyPPrimeChart", "laneyUPrimeChart")) {
    results <- .nelsonRun(counts, sizes, chart)
    expect_identical(results$status, "complete")
    expect_equal(as.integer(.nelsonColumn(results, "test1")), .redPoints(results, chart), info = chart)
  }
  expect_equal(.nelsonColumn(.nelsonRun(counts, sizes, "uChart"), "test1"), 6)

  # Laney charts: subgroup 6 is beyond its own limits but within those of the first subgroup
  lCounts <- c(0, 45, 0, 44, 0, 74, 1, 52, 0, 44, 0, 42)
  for (chart in c("laneyPPrimeChart", "laneyUPrimeChart")) {
    results <- .nelsonRun(lCounts, sizes, chart)
    expect_identical(results$status, "complete")
    expect_equal(.nelsonColumn(results, "test1"), 6, info = chart)
    expect_equal(.redPoints(results, chart), 6L, info = chart)
  }
})

test_that("p chart with equal subgroup sizes reports the same tests as the np chart", {
  counts <- c(3, 5, 2, 8, 4, 6, 20, 3, 4, 5, 6, 7, 8, 9, 10)
  sizes  <- rep(50, 15)
  pResults <- .nelsonRun(counts, sizes, "pChart")
  options  <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- "defectives"
  options$attributesChartDefectivesChartType <- "npChart"
  npResults <- jaspTools::runAnalysis("attributesCharts", data.frame(count = counts, size = sizes), options, view = FALSE)
  expect_identical(pResults$status, "complete")
  expect_identical(npResults$status, "complete")
  expect_equal(pResults$results$NelsonTable$data, npResults$results$NelsonTable$data)
  expect_equal(.nelsonColumn(pResults, "test1"), 7)
  expect_equal(.nelsonColumn(pResults, "test3"), 15)
})

test_that("p chart reports shifts and trends with unequal subgroup sizes", {
  sizes  <- rep(c(100, 200), 8)
  # proportions 0.03 (x7), then rising 0.04 ... 0.11, then 0.06; centre line 0.054
  counts <- c(3, 6, 3, 6, 3, 6, 3, 8, 5, 12, 7, 16, 9, 20, 11, 12)
  results <- .nelsonRun(counts, sizes, "pChart")
  expect_identical(results$status, "complete")
  expect_null(.nelsonColumn(results, "test1"))
  # 7 points in a row on the same side of the centre line
  expect_equal(.nelsonColumn(results, "test2"), c(7, 8, 9, 16))
  # 7 increases in a row (8 points)
  expect_equal(.nelsonColumn(results, "test3"), c(14, 15))
})

# attributesCharts-redPoints ----
context("[Quality Control] Attributes charts: red points match the test table")

# 26 samples of n = 100: a run up to sample 14 (beyond the UCL), then a sustained shift below the centre line
.redCounts <- c(5, 6, 4, 5, 2, 3, 6, 7, 8, 9, 10, 11, 12, 18, 4, 6, 8, 3, 4, 3, 4, 2, 4, 3, 4, 3)

.redRun <- function(family, chart = NULL, counts = .redCounts) {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- family
  if (family == "defectives")
    options$attributesChartDefectivesChartType <- chart
  if (family == "defects")
    options$attributesChartDefectsChartType <- chart
  jaspTools::runAnalysis("attributesCharts", data.frame(count = counts, size = 100), options, view = FALSE)
}

.redFlagged <- function(table) {
  sort(unique(unlist(lapply(table$data, function(row) unlist(row)))))
}

.redFill <- function(plot) {
  built <- ggplot2::ggplot_build(plot)
  point <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))
  expect_length(point, 1)
  data  <- built$data[[point]]
  as.integer(sort(floor(data$x[data$fill == "red"]))) # step charts plot subgroup i at i + 0.5
}

test_that("p, u, np, c and Laney charts colour every point listed in the test table", {
  charts <- list(
    pChart           = c("defectives", "PchartPlot"),
    npChart          = c("defectives", "NPchartPlot"),
    laneyPPrimeChart = c("defectives", "LaneyPPlot"),
    cChart           = c("defects",    "CchartPlot"),
    uChart           = c("defects",    "UchartPlot"),
    laneyUPrimeChart = c("defects",    "LaneyUPlot")
  )
  for (chart in names(charts)) {
    results <- .redRun(charts[[chart]][1], chart)
    expect_identical(results$status, "complete", info = chart)
    rows <- results$results$NelsonTable$data
    expect_equal(unlist(lapply(rows, `[[`, "test2")), c(13, 14, 24, 25, 26), info = chart)
    expect_equal(unlist(lapply(rows, `[[`, "test3")), c(12, 13, 14), info = chart)
    plot <- results$state$figures[[results$results[[charts[[chart]][2]]]$data]]$obj
    expect_equal(.redFill(plot), c(12L, 13L, 14L, 24L, 25L, 26L), info = chart)
    expect_equal(.redFill(plot), as.integer(.redFlagged(results$results$NelsonTable)), info = chart)
  }
})

test_that("X-mR chart colours every point listed in its test tables", {
  # alternating then stable proportions: only tests 7 (reducing variation) and 8 (bimodal) fire, not tests 1-3
  counts  <- c(8, 2, 9, 3, 8, 2, 9, 3, rep(c(6, 5), 9))
  results <- .redRun("xmr", counts = counts)
  expect_identical(results$status, "complete")
  plot   <- results$state$figures[[results$results$IPlotA$data]]$obj
  tables <- results$results$NelsonTableIMR$collection
  iTable <- tables$NelsonTableIMR_NelsonTableI
  expect_equal(unlist(lapply(iTable$data, `[[`, "test7")), 23:26)
  expect_equal(unlist(lapply(iTable$data, `[[`, "test8")), 8)
  expect_equal(.redFill(plot$subplots[[1]]), c(8L, 23L, 24L, 25L, 26L))
  expect_equal(.redFill(plot$subplots[[1]]), as.integer(.redFlagged(iTable)))
  # Moving ranges are plotted at the later sample.
  expect_equal(.redFill(plot$subplots[[2]]), as.integer(.redFlagged(tables$NelsonTableIMR_NelsonTableMR)))
})

test_that("a p chart can render with one subgroup", {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- "defectives"
  options$attributesChartDefectivesChartType <- "pChart"
  results <- jaspTools::runAnalysis("attributesCharts", data.frame(count = 5, size = 100), options, view = FALSE)
  expect_identical(results$status, "complete")
})

# attributesCharts-timestamps ----
context("Attributes charts timestamp labels")

.actRun <- function(data, family, chart = "pChart", timeStamp = "lot", report = FALSE) {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$timeStamp <- timeStamp
  options$report <- report
  options$reportMetaData <- FALSE
  options$attributesChart <- family
  options$attributesChartDefectivesChartType <- if (family == "defectives") chart else "npChart"
  options$attributesChartDefectsChartType <- if (family == "defects") chart else "cChart"
  jaspTools::runAnalysis("attributesCharts", data, options, view = FALSE)
}

test_that("charts with a timestamp and more than 60 samples label the thinned axis breaks", {
  set.seed(1)
  n <- 70
  lots <- sprintf("Lot %02d", seq_len(n))
  data <- data.frame(count = rpois(n, 3), size = 50, lot = lots)
  charts <- list(c("defectives", "pChart", "PchartPlot"), c("defectives", "npChart", "NPchartPlot"),
                 c("defectives", "laneyPPrimeChart", "LaneyPPlot"), c("defects", "cChart", "CchartPlot"),
                 c("defects", "uChart", "UchartPlot"), c("defects", "laneyUPrimeChart", "LaneyUPlot"))
  for (chart in charts) {
    result <- .actRun(data, chart[1], chart[2])
    expect_identical(result$status, "complete")
    plot <- result$state$figures[[result$results[[chart[3]]]$data]]$obj
    scale <- plot$scales$get_scales("x")
    breaks <- scale$breaks
    # each break is labelled with the timestamp of its sample; breaks past the last sample stay empty
    sampleAtBreak <- floor(breaks + 1e-8)
    expected <- ifelse(sampleAtBreak <= n, lots[pmin(sampleAtBreak, n)], "")
    expect_identical(as.character(scale$labels), expected)
    expect_lt(length(breaks), n)
    expect_no_error(ggplot2::ggplot_build(plot))
  }
})

test_that("X-mR moving ranges are labelled with the later of their two samples", {
  counts <- c(3, 3, 3, 3, 3, 3, 20, 3, 3, 3)
  data <- data.frame(count = counts, size = 50, lot = LETTERS[1:10])
  # The jump between F and G and the drop between G and H give the two out-of-limit moving ranges.
  result <- .actRun(data, "xmr")
  expect_identical(result$status, "complete")
  mrTable <- result$results$NelsonTableIMR$collection$NelsonTableIMR_NelsonTableMR$data
  expect_identical(vapply(mrTable, function(row) row$test1, character(1)), c("G", "H"))

  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- "xmr"
  result <- jaspTools::runAnalysis("attributesCharts", data[c("count", "size")], options, view = FALSE)
  mrTable <- result$results$NelsonTableIMR$collection$NelsonTableIMR_NelsonTableMR$data
  expect_equal(vapply(mrTable, function(row) as.numeric(row$test1), numeric(1)), c(7, 8))
})

test_that("X-mR skips moving ranges across missing samples and keeps source labels", {
  counts <- c(rep(3, 6), NA, 20, 3, 3, 3)
  data <- data.frame(count = counts, size = 50, lot = LETTERS[seq_along(counts)])
  for (timeStamp in c("", "lot")) {
    result <- .actRun(data, "xmr", timeStamp = timeStamp)
    expect_identical(result$status, "complete")
    mrTable <- result$results$NelsonTableIMR$collection$NelsonTableIMR_NelsonTableMR$data
    expectedSignal <- if (timeStamp == "") 9 else "I"
    expect_equal(lapply(mrTable, function(row) row$test1), list(expectedSignal))

    mrPlot <- result$state$figures[[result$results$IPlotA$data]]$obj$subplots[[2]]
    expect_equal(mrPlot$data$subgroups, c(2:6, 9:11))
    expect_equal(mrPlot$data$data, c(rep(0, 5), 0.34, 0, 0))
    expectedLabels <- if (timeStamp == "") as.character(c(2:6, 8:11)) else LETTERS[c(2:6, 8:11)]
    expect_identical(as.character(mrPlot$scales$get_scales("x")$get_labels()), expectedLabels)
    built <- ggplot2::ggplot_build(mrPlot)
    line <- which(vapply(mrPlot$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1)))[1]
    expect_equal(length(unique(built$data[[line]]$group)), 2L)
  }
})

test_that("a blank timestamp falls back to the source number without dropping the sample", {
  data <- data.frame(count = c(2, 2, 2, 30, 2, 2), size = 50, lot = c("A", "B", "C", NA, "E", "F"))
  results <- lapply(c("", "lot"), function(label) .actRun(data, "defectives", timeStamp = label))
  for (result in results) {
    expect_identical(result$status, "complete")
    expect_null(result$results$missingValuesNote)
    plot <- result$state$figures[[result$results$PchartPlot$data]]$obj
    expect_equal(ggplot2::ggplot_build(plot)$data[[1]]$yintercept, 40 / 300)
    expect_equal(as.integer(result$results$NelsonTable$data[[1]]$test1), 4L)
  }
  result <- results[[2L]]
  plot <- result$state$figures[[result$results$PchartPlot$data]]$obj
  expect_identical(plot$scales$get_scales("x")$labels, c("A", "B", "C", "4", "E", "F"))
})

test_that("interactive point coordinates use source numbers even with varying subgroup sizes", {
  data <- data.frame(count = c(2, 3, NA, 12, 5, 2), size = c(25, 50, 25, 50, 25, 50),
                     lot = c("A", "B", "C", "D", "E", "F"))
  result <- .actRun(data, "defectives")
  plot <- result$state$figures[[result$results$PchartPlot$data]]$obj
  converted <- jsonlite::fromJSON(jaspGraphs::convertGgplotToPlotly(plot), simplifyVector = FALSE)
  points <- Filter(function(trace) identical(trace$mode, "markers"), converted$data)
  expect_equal(sort(unlist(lapply(points, function(trace) trace$x))), c(1, 2, 4, 5, 6))
  hover <- unlist(lapply(points, function(trace) trace$text))
  expect_true(any(grepl("subgroups: 4", hover, fixed = TRUE) & grepl("Sample: D", hover, fixed = TRUE)))
})

test_that("the report figure includes the omission note with metadata disabled", {
  data <- data.frame(count = c(2, 3, NA, 12, 5, 2), size = 50, lot = LETTERS[1:6])
  for (family in c("defectives", "xmr")) {
    result <- .actRun(data, family, report = TRUE)
    expect_identical(result$status, "complete")
    report <- result$state$figures[[result$results$report$data]]$obj
    labels <- unlist(lapply(report$subplots, function(subplot) {
      lapply(subplot$layers, function(layer) layer$data$label)
    }))
    expect_true("Removed 1 observation(s) with missing values." %in% labels)
  }
})

# attributesCharts-validation ----
context("Attributes charts active-family validation")

.acvRun <- function(counts = c(12, 18, 9), sizes = c(10, 10, 10),
                    family = "defects", chart = "uChart", inactive = "npChart") {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- family
  options$attributesChartDefectivesChartType <- if (family == "defectives") chart else inactive
  options$attributesChartDefectsChartType <- if (family == "defects") chart else "uChart"
  jaspTools::runAnalysis("attributesCharts", data.frame(count = counts, size = sizes), options, view = FALSE)
}

test_that("Poisson charts allow rates above one and fractional exposures", {
  for (chart in c("uChart", "laneyUPrimeChart")) {
    key <- if (chart == "uChart") "UchartPlot" else "LaneyUPlot"
    for (sizes in list(c(10, 10, 10), c(0.5, 1.5, 2.5))) {
      result <- .acvRun(sizes = sizes, chart = chart)
      expect_identical(result$status, "complete")
      plot <- result$state$figures[[result$results[[key]]$data]]$obj
      # The plotted observations must be the count/exposure ratios, independently of qcc limits.
      pointIndex <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))[1]
      expect_equal(ggplot2::ggplot_build(plot)$data[[pointIndex]]$y, c(12, 18, 9) / sizes)
    }
  }
})

test_that("every active binomial chart enforces binomial support", {
  for (chart in c("pChart", "npChart", "laneyPPrimeChart")) {
    for (counts in list(c(12, 2, 1), c(-1, 2, 1), c(0.5, 2, 1)))
      expect_identical(.acvRun(counts, family = "defectives", chart = chart)$status, "validationError")
    expect_identical(.acvRun(c(0, 10, 4), family = "defectives", chart = chart)$status, "complete")
    for (sizes in list(c(10, 10.5, 10), c(0, 10, 10), c(-1, 10, 10),
                        c(Inf, 10, 10)))
      expect_identical(.acvRun(c(0, 1, 2), sizes, "defectives", chart)$status, "validationError")
  }
})

test_that("active charts reject invalid counts and exposures", {
  for (chart in c("uChart", "laneyUPrimeChart", "cChart")) {
    for (counts in list(c(-1, 2, 1), c(0.5, 2, 1), c(Inf, 2, 1)))
      expect_identical(.acvRun(counts, chart = chart)$status, "validationError")
  }
  for (chart in c("uChart", "laneyUPrimeChart")) {
    for (sizes in list(c(0, 10, 10), c(-1, 10, 10), c(Inf, 10, 10)))
      expect_identical(.acvRun(sizes = sizes, chart = chart)$status, "validationError")
  }
})

test_that("c charts ignore inactive binomial choices", {
  for (inactive in c("npChart", "pChart", "laneyPPrimeChart"))
    expect_identical(.acvRun(chart = "cChart", inactive = inactive)$status, "complete")
  # These fresh runs exercise option combinations, not native persistent transitions.
})

test_that("incomplete assignments remain ready for further input", {
  options <- jaspTools::analysisOptions("attributesCharts")
  for (family in c("defectives", "defects", "xmr")) {
    options$attributesChart <- family
    for (selection in c("none", "count", "size")) {
      options$defectiveOrDefect <- if (selection == "count") "count" else ""
      options$total <- if (selection == "size") "size" else ""
      result <- jaspTools::runAnalysis("attributesCharts", data.frame(count = 1:3, size = 10),
                                       options, view = FALSE)
      expect_identical(result$status, "complete")
    }
  }
})


test_that("c charts retain validation of their assigned sample-size column", {
  counts <- c(2, 20, 4, 6, 8)
  for (sizes in list(c(10, Inf, 10, 10, 10), c(10, -1, 10, 10, 10))) {
    result <- .acvRun(counts, sizes, chart = "cChart")
    expect_identical(result$status, "validationError")
    expect_null(result$results$CchartPlot)
    expect_null(result$results$NelsonTable)
  }
  # a sample-size column without any numeric value is rejected by the form, as in JASP
  expect_error(.acvRun(counts, rep(NA_real_, 5), chart = "cChart"),
               "Minimum number of numeric values is 1")
  result <- .acvRun(counts, rep(10, 5), chart = "cChart")
  expect_identical(result$status, "complete")
  plot <- result$state$figures[[result$results$CchartPlot$data]]$obj
  pointIndex <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))[1]
  expect_equal(ggplot2::ggplot_build(plot)$data[[pointIndex]]$y, counts)
})

.acvPoints <- function(result, key) {
  plot <- result$state$figures[[result$results[[key]]$data]]$obj
  pointIndex <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))[1]
  ggplot2::ggplot_build(plot)$data[[pointIndex]]$y
}

test_that("rows with a missing count or sample size are removed with a note", {
  # Blank rows inside the data and below shorter columns are both dropped, not rejected.
  counts <- c(2, NA, 4, 6, 3, 5, NA)
  sizes  <- c(10, 10, NA, 10, 10, 10, NA)
  kept   <- c(1, 4, 5, 6)
  charts <- list(pChart = c("defectives", "PchartPlot", "p"),  npChart = c("defectives", "NPchartPlot", "np"),
                 cChart = c("defects", "CchartPlot", "c"),     uChart  = c("defects", "UchartPlot", "u"))
  for (chart in names(charts)) {
    family <- charts[[chart]][1]
    result <- .acvRun(counts, sizes, family = family, chart = chart)
    expect_identical(result$status, "complete")
    expect_match(result$results$missingValuesNote$rawtext, "Removed 3 observation\\(s\\) with missing values")
    plotted <- switch(charts[[chart]][3], p = counts[kept] / sizes[kept], u = counts[kept] / sizes[kept], counts[kept])
    expect_equal(.acvPoints(result, charts[[chart]][2]), plotted)
  }

  # Complete data have no note, and no complete rows stop the analysis with an explanation.
  expect_null(.acvRun(c(2, 4, 6), c(10, 10, 10), "defectives", "pChart")$results$missingValuesNote)
  result <- .acvRun(c(2, NA, 6), c(NA, 10, NA), "defectives", "pChart")
  expect_identical(result$status, "validationError")
  expect_match(result$results$errorMessage, "No observations remain")
})

test_that("valid np data retain observations and binomial control limits", {
  counts <- c(0, 2, 4, 7, 3)
  sampleSize <- 10
  result <- .acvRun(counts, rep(sampleSize, length(counts)), "defectives", "npChart")
  expect_identical(result$status, "complete")
  plot <- result$state$figures[[result$results$NPchartPlot$data]]$obj
  built <- ggplot2::ggplot_build(plot)$data
  pointIndex <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1)))[1]
  limitIndices <- which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomHline"), logical(1)))
  expect_equal(built[[pointIndex]]$y, counts)
  # Independently calculate the fitted np center and three-sigma binomial limits.
  center <- mean(counts)
  standardDeviation <- sqrt(center * (1 - center / sampleSize))
  expectedLimits <- c(center, max(0, center - 3 * standardDeviation), center + 3 * standardDeviation)
  actualLimits <- unlist(lapply(built[limitIndices], function(layer) layer$yintercept), use.names = FALSE)
  expect_equal(sort(actualLimits), sort(expectedLimits))
})

test_that("moving-range charts require consecutive complete samples", {
  charts <- list(c("xmr", "xmr"), c("defectives", "laneyPPrimeChart"), c("defects", "laneyUPrimeChart"))
  for (chart in charts) {
    for (counts in list(c(3, NA, NA), c(3, NA, 6))) {
      result <- .acvRun(counts, family = chart[1], chart = chart[2])
      expect_identical(result$status, "validationError")
      expect_match(result$results$errorMessage, "At least two consecutive samples")
    }
  }
})

test_that("Laney limits use moving ranges within consecutive samples", {
  samples <- c(1L, 2L, 4L, 5L)
  data <- data.frame(count = c(2, 3, 7, 6), size = 10)
  options <- list(defectiveOrDefect = "count", total = "size")
  rates <- data$count / data$size
  center <- sum(data$count) / sum(data$size)
  for (binomial in c(TRUE, FALSE)) {
    chart <- if (binomial) jaspQualityControl:::.LanyP else jaspQualityControl:::.LanyU
    standardError <- sqrt(center * (if (binomial) 1 - center else 1) / data$size)
    z <- (rates - center) / standardError
    sigma <- mean(c(abs(z[2] - z[1]), abs(z[4] - z[3]))) / 1.128
    fit <- chart(data, options, samples, NULL)$sixsigma
    expect_equal(fit$limits$UCL, center + 3 * standardError * sigma)
  }
})

test_that("a missing sample interrupts the Nelson shift test", {
  counts <- c(rep(2, 4), NA, rep(2, 3), rep(3, 6))
  result <- .acvRun(counts, rep(10, length(counts)), "defectives", "pChart")
  expect_identical(result$status, "complete")
  rows <- result$results$NelsonTable$data
  expect_false(any(vapply(rows, function(row) !is.null(row$test2), logical(1))))
  plot <- result$state$figures[[result$results$PchartPlot$data]]$obj
  expect_equal(plot$scales$get_scales("x")$breaks, which(!is.na(counts)))
})

# attributesCharts-yLimits ----
context("[Quality Control] Attributes charts: y-axis covers control limits and data")

# 30 subgroups of n = 1000 with about 100 defectives; subgroup 10 has 65 (below the LCL)
.yLimCounts <- local({
  others <- 101 + rep(c(4, -3, 2, -5, 3, -1, 0, 1, -2), length.out = 29)
  others[29] <- others[29] + (2936 - sum(others))
  append(others, 65, after = 9)
})

.yLimRun <- function(family, chart = NULL) {
  options <- jaspTools::analysisOptions("attributesCharts")
  options$defectiveOrDefect <- "count"
  options$total <- "size"
  options$attributesChart <- family
  if (family == "defectives")
    options$attributesChartDefectivesChartType <- chart
  if (family == "defects")
    options$attributesChartDefectsChartType <- chart
  jaspTools::runAnalysis("attributesCharts", data.frame(count = .yLimCounts, size = 1000), options, view = FALSE)
}

.yLimPlot <- function(results, key) {
  results$state$figures[[results$results[[key]]$data]]$obj
}

# every layer keeps all its y values (none removed for being outside the axis limits),
# and the axis covers the control limits and all data
.yLimExpectAllDrawn <- function(plot, limits, values, label) {
  built <- ggplot2::ggplot_build(plot)
  for (d in built$data) {
    y <- if ("yintercept" %in% names(d)) d$yintercept else d$y
    if (!is.null(y))
      expect_false(anyNA(y), info = label)
  }
  yRange <- built$layout$panel_scales_y[[1]]$limits
  expect_lte(yRange[1], min(limits, values), label = label)
  expect_gte(yRange[2], max(limits, values), label = label)
}

test_that("np chart draws the LCL and the point below it", {
  results <- .yLimRun("defectives", "npChart")
  expect_identical(results$status, "complete")
  plot <- .yLimPlot(results, "NPchartPlot")
  expect_equal(mean(.yLimCounts), 100.0333, tolerance = 1e-4)
  lcl <- 100.0333 - 3 * sqrt(100.0333 * (1 - 0.1000333))
  ucl <- 100.0333 + 3 * sqrt(100.0333 * (1 - 0.1000333))
  expect_equal(c(lcl, ucl), c(71.57, 128.50), tolerance = 1e-4)
  .yLimExpectAllDrawn(plot, c(lcl, ucl), .yLimCounts, "np")
})

test_that("c chart draws the LCL and the point below it", {
  results <- .yLimRun("defects", "cChart")
  expect_identical(results$status, "complete")
  plot <- .yLimPlot(results, "CchartPlot")
  lcl <- 100.0333 - 3 * sqrt(100.0333)
  ucl <- 100.0333 + 3 * sqrt(100.0333)
  .yLimExpectAllDrawn(plot, c(lcl, ucl), .yLimCounts, "c")
})

test_that("attributes X-mR chart draws its limits and all points", {
  results <- .yLimRun("xmr")
  expect_identical(results$status, "complete")
  subplots <- .yLimPlot(results, "IPlotA")$subplots
  p <- .yLimCounts / 1000
  mr <- abs(diff(p))
  xLimits <- mean(p) + c(-3, 3) * mean(mr) / 1.128
  mrUCL <- 3.267 * mean(mr)
  .yLimExpectAllDrawn(subplots[[1]], xLimits, p, "X")
  .yLimExpectAllDrawn(subplots[[2]], c(0, mrUCL), mr, "mR")
})

# defect-rate-label ----
test_that('u charts label defect rates while p charts retain proportions', {
  for (variant in c('uChart', 'laneyUPrimeChart', 'pChart', 'laneyPPrimeChart')) {
    for (variable in c(FALSE, TRUE)) {
      data <- data.frame(defects = c(1, 3, 2, 6, 1, 8, 0, 2),
                         exposure = if (variable) c(10, 12, 18, 14, 20, 16, 11, 15) else rep(10, 8))
      options <- jaspTools::analysisOptions('attributesCharts')
      options$defectiveOrDefect <- 'defects'
      options$total <- 'exposure'
      rate <- variant %in% c('uChart', 'laneyUPrimeChart')
      options$attributesChart <- if (rate) 'defects' else 'defectives'
      if (rate)
        options$attributesChartDefectsChartType <- variant
      else
        options$attributesChartDefectivesChartType <- variant
      results <- jaspTools::runAnalysis('attributesCharts', data, options, view = FALSE)
      key <- switch(variant, uChart = 'UchartPlot', laneyUPrimeChart = 'LaneyUPlot',
                    pChart = 'PchartPlot', laneyPPrimeChart = 'LaneyPPlot')
      expect_identical(results$status, 'complete')
      plot <- results$state$figures[[results$results[[key]]$data]]$obj
      expect_identical(plot$scales$get_scales('y')$name, if (rate) 'Defects per unit' else 'Proportion')
      points <- which(vapply(plot$layers, function(layer) inherits(layer$geom, 'GeomPoint'), logical(1)))
      expect_length(points, 1)
      expect_equal(ggplot2::ggplot_build(plot)$data[[points]]$y, data$defects / data$exposure)
    }
  }
})
