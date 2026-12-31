#
# Copyright (C) 2013-2018 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

#' @export
msaTestRetestInternal <- function(jaspResults, dataset, options, ...) {

  wideFormat <- options[["dataFormat"]] == "wideFormat"
  if (wideFormat) {
    measurements <- unlist(options[["measurementsWideFormat"]])
    parts <- unlist(options[["partWideFormat"]])
    operators <- ""
    factor.vars <- parts
  } else {
    measurements <- unlist(options[["measurementLongFormat"]])
    parts <- unlist(options[["partLongFormat"]])
    operators <- unlist(options[["operator"]])
    factor.vars <- c(parts, operators)
  }

  numeric.vars <- measurements
  numeric.vars <- numeric.vars[numeric.vars != ""]
  factor.vars <- factor.vars[factor.vars != ""]

  if (wideFormat){
    ready <- (length(measurements) > 1 && !identical(parts, ""))
  }else{
    ready <- (!identical(measurements, "") && !identical(operators, "") && !identical(parts, ""))
  }

  if (is.null(dataset)) {
    dataset <- .readDataSetToEnd(columns.as.numeric = numeric.vars, columns.as.factor = factor.vars,
                                 exclude.na.listwise = c(numeric.vars, factor.vars))
  }

  if (ready) {
    .hasErrors(dataset, type = "infinity", infinity.target = numeric.vars, exitAnalysisIfErrors = TRUE)
    # Rows with missing values are excluded listwise; long-format parts left unpaired are rejected below.
    # The wide-format QML allows at most two measurement columns; the R check covers older saved analyses.
    .hasErrors(dataset, custom = function() {
      if (nrow(dataset) == 0L)
        return(gettext("At least one complete pair of measurements is required."))
      if (wideFormat) {
        if (length(measurements) != 2L || anyDuplicated(measurements))
          return(gettext("Test-retest requires exactly two measurement columns."))
        if (anyDuplicated(dataset[[parts]]))
          return(gettext("Each part must occupy one row with two measurements."))
      } else {
        if (length(unique(dataset[[operators]])) != 2L)
          return(gettext("Test-retest requires exactly two observed measurement sets or operators."))
        cells <- table(as.character(dataset[[parts]]), as.character(dataset[[operators]]))
        if (any(cells > 1L))
          return(gettext("Each part must have only one reading in each measurement set."))
        if (any(cells != 1L))
          return(gettext("Each part must have a reading in both measurement sets."))
      }
    }, exitAnalysisIfErrors = TRUE)
  }

  if (!wideFormat && ready) {
    # Order the two sets by factor level, not by row order, so "1st" and "2nd" are stable.
    setLevels <- levels(droplevels(as.factor(dataset[[operators]])))
    dataset <- as.data.frame(tidyr::pivot_wider(dataset, id_cols = dplyr::all_of(parts),
                            values_from = dplyr::all_of(measurements), names_from = dplyr::all_of(operators)))
    measurements <- setLevels
  }

  # Range Method
  # Range Method r and R table
  if (options[["repeatabilityAndReproducibilityTable"]]) {
    .rAndRtableRange(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, jaspResults, ready = ready,
                     EnableSD = options[["manualProcessSd"]], EnableTol = options[["tolerance"]])
  }

  # Scatter Plot Operators vs Parts
  if (options[["runChartPart"]]) {
    if (is.null(jaspResults[["ScatterOperatorParts"]])) {
      jaspResults[["ScatterOperatorParts"]] <- createJaspContainer(gettext("Scatterplot operators vs parts"))
      jaspResults[["ScatterOperatorParts"]]$position <- 2
    }
    jaspResults[["ScatterOperatorParts"]] <- .ScatterPlotOperatorParts(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, ready = ready)
  }

  # Rchart Range method
  if (options[["rChart"]] && is.null(jaspResults[["rChart"]])) {
    jaspResults[["rChart"]] <- createJaspContainer(gettext("Range method range chart"))
    jaspResults[["rChart"]]$position <- 3
    jaspResults[["rChart"]]$dependOn(c("rChart", "measurementsWideFormat", "measurementLongFormat",
                                      "partWideFormat", "partLongFormat", "operator", "dataFormat"))
    jaspResults[["rChart"]][["plot"]] <- createJaspPlot(title = gettext("Range chart by part"), width = 800, height = 400)
    jaspResults[["rChart"]][["plot"]]$info <- gettext("A range chart for the measurements, using the parts as subgroups.")
    if (ready) {
      rChart <- .controlChart(dataset = dataset[measurements], plotType = "R", xAxisLabels = dataset[[parts]])
      jaspResults[["rChart"]][["plot"]]$plotObject <- rChart$plotObject
      jaspResults[["rChart"]][["table"]] <- rChart$table
    }
  }

  # Scatter Plot Operators
  if (options[["scatterPlotMeasurement"]]) {
    if (is.null(jaspResults[["ScatterOperators"]])) {
      jaspResults[["ScatterOperators"]] <- createJaspContainer(gettext("Scatterplot operators"))
      jaspResults[["ScatterOperators"]]$position <- 2
    }
    jaspResults[["ScatterOperators"]] <- .ScatterPlotOperators(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, ready = ready)
  }

  # Traffic light graph
  if(options[["trafficLightChart"]] && is.null(jaspResults[["trafficPlot"]] )) {
    jaspResults[["trafficPlot"]] <- createJaspContainer(gettext("Traffic light chart"))
    jaspResults[["trafficPlot"]]$position <- 4
    jaspResults[["trafficPlot"]]$dependOn(c(
      "trafficLightChart", "manualProcessSdValue", "manualProcessSd",
      "toleranceValue", "tolerance",
      "measurementLongFormat", "measurementsWideFormat",
      "partLongFormat", "partWideFormat",
      "operator", "dataFormat"
    ))
    TrafficContainer <- jaspResults[["trafficPlot"]]

    # %GRR panels only for the reference values the user entered (unticked fields keep a hidden value)
    useSD <- options[["manualProcessSd"]] && .trValidDenominator(options[["manualProcessSdValue"]])
    useTol <- options[["tolerance"]] && .trValidDenominator(options[["toleranceValue"]])
    if (!useSD && !useTol) {
      if (ready) {
        TrafficContainer[["plot"]] <- createJaspPlot(width = 1000)
        TrafficContainer[["plot"]]$setError(gettext("Enter a process std. dev. or a tolerance greater than zero to draw the traffic light chart."))
      }
    } else {
      valuesVec <- .rAndRtableRange(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, jaspResults, ready = ready, GRRpercent = TRUE)
      if (useSD) {
        TrafficContainer[["plot"]] <- .trafficplot(StudyVar = valuesVec[1], ToleranceUsed = useTol,
                                                   ToleranceVar = valuesVec[2], options = options, ready = ready,
                                                   Xlab.StudySD = "Percent study variation of GRR", Xlab.Tol = "Percent tolerance of GRR")
      } else { # tolerance only: single panel with the tolerance value
        TrafficContainer[["plot"]] <- .trafficplot(StudyVar = valuesVec[2], ToleranceUsed = FALSE,
                                                   ToleranceVar = valuesVec[2], options = options, ready = ready,
                                                   Xlab.StudySD = "Percent tolerance of GRR")
      }
      TrafficContainer[["plot"]]$info <- gettext("GRR as a percentage of each selected reference: one panel for the process standard deviation and one for the tolerance, for each that is greater than zero.")
    }

  }
  return()
}


.ScatterPlotOperatorParts <- function(dataset, measurements, parts, operators, options, ready) {


  plot <- createJaspPlot(title = gettext("Run chart of parts"), width = 500, height = 320)
  plot$info <- gettext("All measurement values per part.")
  plot$dependOn(c("runChartPart", "measurementsWideFormat", "partWideFormat", "measurementLongFormat",
                  "partLongFormat", "operator", "dataFormat"))

  if (ready) {

    yBreaks <- jaspGraphs::getPrettyAxisBreaks(unlist(dataset[measurements]))
    yLimits <- range(yBreaks)

    p <- ggplot2::ggplot() +
      jaspGraphs::geom_point(data = dataset, ggplot2::aes(x = .data[[parts]], y = .data[[measurements[1]]], group = 1), fill = "red",  size = 4) +
      jaspGraphs::geom_point(data = dataset, ggplot2::aes(x = .data[[parts]], y = .data[[measurements[2]]], group = 2),fill = "green", shape = 22, size = 4) +
      ggplot2::scale_y_continuous(name = gettext("Measurements"), limits = yLimits, breaks = yBreaks) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw() +
      ggplot2::theme(legend.position = "right")

    plot$plotObject <- p
  }

  return(plot)
}

.trValidDenominator <- function(value) length(value) == 1L && is.finite(value) && value > 0

.rAndRtableRange <- function(dataset, measurements, parts, operators, options, jaspResults, ready, GRRpercent = FALSE, ProcessSD = "", tolerance = "", EnableSD = FALSE, EnableTol = FALSE) {

  if (!ready)
    return()

  n <- length(dataset[[measurements[1]]])
  Rbar <- sum(abs(dataset[measurements[1]] - dataset[measurements[2]]) / n)
  d2 <- .d2Value(n)
  GRR <- Rbar/d2
  GRRpercent.PSD <- if (.trValidDenominator(options[["manualProcessSdValue"]])) GRR/options[["manualProcessSdValue"]] else NA_real_
  GRRpercent.Tol <- if (.trValidDenominator(options[["toleranceValue"]])) GRR/(options[["toleranceValue"]] / 6) else NA_real_

  if (GRRpercent)
    return(c(GRRpercent.PSD * 100, GRRpercent.Tol * 100))
  else {
    table <- createJaspTable(title = gettext("Short gauge study"))
    table$info <- gettext("The sample size, R-bar, historical standard deviation, tolerance, GRR, and GRR as a percentage of the standard deviation and of the tolerance. Each selected reference must be greater than zero to calculate its percentage; enter a positive value and refresh if a saved study contains a missing or zero reference. The table still reports the gauge estimate and any percentage with a valid reference.")
    table$position <- 1
    table$dependOn(c("repeatabilityAndReproducibilityTable", "toleranceValue", "manualProcessSdValue",
                     "tolerance", "manualProcessSd", "measurementsWideFormat", "partWideFormat",
                     "measurementLongFormat", "partLongFormat", "operator", "dataFormat"))

    table$addColumnInfo(name = "n", title = gettext("Sample size (n)"), type = "integer")
    table$addColumnInfo(name = "Rbar", title = gettext("R-bar"), type = "number")
    table$addColumnInfo(name = "d2", title = gettext("d2"), type = "number")
    table$addColumnInfo(name = "GRR", title = gettext("GRR"), type = "number")

    rows <- list()
    rows[["n"]] = n
    rows[["Rbar"]] = Rbar
    rows[["d2"]] = d2
    rows[["GRR"]] = GRR

    if (EnableSD) {
      table$addColumnInfo(name = "PSD", title = gettext("Process std. dev."), type = "number")
      table$addColumnInfo(name = "GRRpercent.PSD", title = gettextf("%%GRR of process std. dev."), type = "number", format = "pc")
      rows[["PSD"]] = options[["manualProcessSdValue"]]
      rows[["GRRpercent.PSD"]] = GRRpercent.PSD
      if (is.na(GRRpercent.PSD))
        table$addFootnote(gettext("Enter a process standard deviation greater than zero to calculate its percentage."))
    }

    if (EnableTol) {
      table$addColumnInfo(name = "tolerance", title = gettext("Tolerance"), type = "number")
      table$addColumnInfo(name = "GRRpercent.Tol", title = gettextf("%%GRR of tolerance"), type = "number", format = "pc")
      rows[["tolerance"]] = options[["toleranceValue"]]
      rows[["GRRpercent.Tol"]] = GRRpercent.Tol
      if (is.na(GRRpercent.Tol))
        table$addFootnote(gettext("Enter a tolerance greater than zero to calculate its percentage."))
    }

    table$addRows(rows)
    table$showSpecifiedColumnsOnly <- TRUE
    jaspResults[["rAndR2"]] <- table
  }
}

.ScatterPlotOperators <- function(dataset, measurements, parts, operators, options, ready) {

  plot <- createJaspPlot(title = gettext("Scatterplot of 1st measurement vs 2nd measurement"))
  plot$info <- gettext("A scatter plot of the first versus the second measurement.")
  plot$dependOn(c("scatterPlotMeasurement", "scatterPlotMeasurementFitLine", "scatterPlotMeasurementAllValues",
                  "measurementsWideFormat", "partWideFormat", "measurementLongFormat", "partLongFormat",
                  "operator", "dataFormat"))

  if (ready) {

    # padding by a factor (0.9 / 1.1) cuts off data when the minimum is negative: then use pretty breaks over the data
    allValues <- unlist(dataset[measurements])
    axisBreaks <- ggplot2::waiver()
    axisLimits <- c(min(allValues) * 0.9, max(allValues) * 1.1)
    if (min(allValues) < 0) {
      axisBreaks <- jaspGraphs::getPrettyAxisBreaks(allValues)
      axisLimits <- range(axisBreaks)
    }
    # jittered copies move up to 0.4 x the data resolution (ggplot2's default); widen the limits so none is dropped
    if (options[["scatterPlotMeasurementAllValues"]]) {
      jitterWidth  <- 0.4 * ggplot2::resolution(dataset[[measurements[1]]], zero = FALSE)
      jitterHeight <- 0.4 * ggplot2::resolution(dataset[[measurements[2]]], zero = FALSE)
      jitterAmount <- max(jitterWidth, jitterHeight)
      axisLimits <- range(axisLimits, allValues - jitterAmount, allValues + jitterAmount)
    }

    p <- ggplot2::ggplot() +
      jaspGraphs::geom_point(data = dataset, ggplot2::aes(x = .data[[measurements[1]]], y = .data[[measurements[2]]])) +
      ggplot2::scale_x_continuous(breaks = axisBreaks, limits = axisLimits) +
      ggplot2::scale_y_continuous(breaks = axisBreaks, limits = axisLimits) +
      ggplot2::geom_abline(col = "gray", linetype = "dashed") +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()

    if (options[["scatterPlotMeasurementFitLine"]])
      p <- p + ggplot2::geom_smooth(method = "lm", se = FALSE, data = dataset, ggplot2::aes(x = .data[[measurements[1]]], y = .data[[measurements[2]]]))

    if (options[["scatterPlotMeasurementAllValues"]])
      p <- p + ggplot2::geom_jitter(size = 2, width = jitterWidth, height = jitterHeight, data = dataset, ggplot2::aes(x = .data[[measurements[1]]], y = .data[[measurements[2]]]))

    plot$plotObject <- p
  }

  return(plot)
}

.d2Value <- function(n) {
  d2table <- data.frame(n = 1:20, d2 = c(1.41421, 1.27931, 1.23105, 1.20621, 1.19105, 1.18083, 1.17348, 1.16794, 1.16361, 1.16014,
                                         1.15729, 1.15490, 1.15289, 1.15115, 1.14965, 1.14833, 1.14717, 1.14613, 1.14520, 1.14437))
  if(n <= 20){
    return(d2table$d2[d2table$n == n])
  }else{
    return(1.12838)
  }
}
