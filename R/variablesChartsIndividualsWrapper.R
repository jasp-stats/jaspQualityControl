#
# Copyright (C) 2013-2025 University of Amsterdam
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

# This is a generated file. Don't change it!

#' Variables Charts for Individuals
#'
#' A control chart (also called a Shewhart control chart) is a graph used to study how a process changes over time. The data are plotted in time order. Each chart always has a central line for the average, an upper line for the upper control limit, and a lower line for the lower control limit. These lines are determined based on historical data. By comparing current data to these lines, conclusions can be drawn about whether the process variation is consistent (in control) or is unpredictable (out of control, and affected by special causes of variation). Control charts for variables data are always used in pairs. The top chart monitors the average, or the centring of the data from the process. The bottom chart monitors the range, or the spread of the distribution.
#' 
#' For low volume production runs the best alternative for X-bar & R and X-bar & s control charts is an individual moving range (X-mR) chart. An X-mR chart is also useful when there is no obvious source of variation related to a rational subgroup or when there is no practical subgroup. It is used in the absence of subgroups and/or when the source of process variation is unclear, and is therefore an alternative to the X-bar & R and X-bar & s control charts when analyzing small-scale production data.
#' 
#' An autocorrelation chart models the pairwise correlation of values returned from a certain function. The correlation can be based on values following one another (lag of 1) or on every second value (lag of 2).
#'
#' @param autocorrelationPlot, Display the autocorrelation chart of the measurements across lags.
#'    Defaults to \code{FALSE}.
#' @param autocorrelationPlotCiLevel, Size of the confidence interval used to calculate the autocorrelation limits.
#' @param autocorrelationPlotLagsNumber, Number of lags shown on the autocorrelation chart.
#' @param axisLabels, Optional labels for each observation, used as x-axis labels.
#' @param controlLimitsNumberOfSigmas, Number of standard deviations from the central line used to compute the control limits.
#' @param measurement, The observations collected from the process.
#' @param report, Display a formatted report of the control charts combining the selected metadata and charts.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, chart name, measurement, date, etc.) in the report.
#'    Defaults to \code{TRUE}.
#' @param rule1, Test 1 (beyond limit): flag one point beyond the control limits (a sporadic issue).
#'    Defaults to \code{TRUE}.
#' @param rule2, Test 2 (shift): flag N consecutive points on the same side of the central line (a mean shift).
#'    Defaults to \code{TRUE}.
#' @param rule3, Test 3 (trend): flag N consecutive points all increasing or all decreasing (a trend).
#'    Defaults to \code{TRUE}.
#' @param rule4, Test 4 (oscillation): flag N consecutive points alternating up and down.
#'    Defaults to \code{FALSE}.
#' @param rule5, Test 5 (beyond 2 sigma, same side): flag when k out of k+1 consecutive points are more than two standard deviations from the central line on the same side (a shift).
#'    Defaults to \code{TRUE}.
#' @param rule6, Test 6 (beyond 1 sigma, same side): flag when k out of k+1 consecutive points are more than one standard deviation from the central line on the same side (a shift).
#'    Defaults to \code{FALSE}.
#' @param rule7, Test 7 (reducing variation): flag N consecutive points within one standard deviation of the central line (hugging the central line).
#'    Defaults to \code{TRUE}.
#' @param rule8, Test 8 (bimodal distribution): flag N consecutive points more than one standard deviation from the central line, on either side.
#'    Defaults to \code{TRUE}.
#' @param stage, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change.
#' @param testSet, Predefined set of out-of-control tests, or a custom selection that can be individually modified.
#' @param xmrChart, Display the individual moving range (X-mR) chart of the process value and moving range over time.
#'    Defaults to \code{TRUE}.
#' @param xmrChartMovingRangeLength, Number of consecutive observations spanned by each moving range.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
variablesChartsIndividuals <- function(
          data = NULL,
          version = "1",
          autocorrelationPlot = FALSE,
          autocorrelationPlotCiLevel = 0.95,
          autocorrelationPlotLagsNumber = 25,
          axisLabels = list(types = list(), value = ""),
          controlLimitsNumberOfSigmas = 3,
          measurement = list(types = list(), value = ""),
          plotHeight = 320,
          plotWidth = 480,
          report = FALSE,
          reportAutocorrelationChart = FALSE,
          reportChartName = TRUE,
          reportChartNameText = "",
          reportDate = TRUE,
          reportDateText = "",
          reportFootnote = TRUE,
          reportFootnoteText = "",
          reportIMRChart = TRUE,
          reportLocation = TRUE,
          reportLocationText = "",
          reportMeasurementName = TRUE,
          reportMeasurementNameText = "",
          reportMetaData = TRUE,
          reportPerformedBy = TRUE,
          reportPerformedByText = "",
          reportPrintDate = TRUE,
          reportPrintDateText = "",
          reportSubtitle = TRUE,
          reportSubtitleText = "",
          reportTitle = TRUE,
          reportTitleText = "",
          rule1 = TRUE,
          rule2 = TRUE,
          rule2Value = 7,
          rule3 = TRUE,
          rule3Value = 7,
          rule4 = FALSE,
          rule4Value = 14,
          rule5 = TRUE,
          rule5Value = 2,
          rule6 = FALSE,
          rule6Value = 4,
          rule7 = TRUE,
          rule7Value = 15,
          rule8 = TRUE,
          rule8Value = 8,
          stage = list(types = list(), value = ""),
          testSet = "jaspDefault",
          xmrChart = TRUE,
          xmrChartMovingRangeLength = 2,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to variablesChartsIndividuals must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("variablesChartsIndividuals has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("axisLabels", "measurement", "stage", "testSet")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "variablesChartsIndividuals", "variablesChartsIndividuals.qml", options, version, FALSE))
}