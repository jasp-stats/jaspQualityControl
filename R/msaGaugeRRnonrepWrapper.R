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

#' Gauge r&R Study (Non-replicable Measurements)
#'
#' Gauge Repeatability and Reproducibility for non-replicable (destructive) measurements quantifies the variation in measurements attributable to the measurement system, split into repeatability (equipment variation) and reproducibility (operator variation). This is the version of the analysis for measurements that cannot be replicated, using a nested model.
#'
#' @param anova, Display the Gauge r&R tables based on a nested analysis of variance.
#'    Defaults to \code{TRUE}.
#' @param dataFormat, Layout of the measurement data: all observations in one column ("Single column") or spread across rows with a part identification ("Across rows").
#' @param historicalSdValue, The historically known process standard deviation. Only used when the std. dev. source is set to Historical.
#' @param measurementLongFormat, The repeated measurements of each part.
#' @param measurementsWideFormat, The measurement columns (repeated measurements of each part).
#' @param operatorLongFormat, The appraisers using the measurement system.
#' @param operatorMeasurementPlot, Display the main effect for the operators (average measurement per operator).
#'    Defaults to \code{FALSE}.
#' @param operatorWideFormat, The appraisers using the measurement system.
#' @param partLongFormat, The parts selected from the process, representing its entire operating range.
#' @param partMeasurementPlot, Display the main effect for the parts (average measurement per part).
#'    Defaults to \code{FALSE}.
#' @param partMeasurementPlotAllValues, Display all measurement values across parts.
#'    Defaults to \code{FALSE}.
#' @param partWideFormat, The parts selected from the process, representing its entire operating range.
#' @param processVariationReference, Source of the process standard deviation: estimated from the data (Study std. dev.) or a historically known value (Historical std. dev.).
#' @param rChart, Display the variation in the measurements made by each operator, for comparison across operators.
#'    Defaults to \code{FALSE}.
#' @param report, Display a formatted Gauge r&R report combining the selected metadata and output components.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, part, gauge, operator, date, etc.) in the report.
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
#' @param studyVarianceMultiplierType, Whether the study variation multiplier is expressed in standard deviations or as a percentage.
#' @param studyVarianceMultiplierValue, Value of the study variation multiplier.
#' @param testSet, Predefined set of out-of-control tests, or a custom selection that can be individually modified.
#' @param tolerance, Include a tolerance (specification) width in the analysis.
#'    Defaults to \code{FALSE}.
#' @param trafficLightChart, Display the total Gauge r&R in relation to the tolerance and process variation as a percentage.
#'    Defaults to \code{FALSE}.
#' @param varianceComponentsGraph, Display the components of variation (contribution, study variation, and tolerance) plot.
#'    Defaults to \code{TRUE}.
#' @param xBarChart, Display the measurements relative to the overall average for each operator, for comparison across operators.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
msaGaugeRRnonrep <- function(
          data = NULL,
          version = "1",
          anova = TRUE,
          dataFormat = "longFormat",
          historicalSdValue = 3,
          measurementLongFormat = list(types = list(), value = ""),
          measurementsWideFormat = list(types = list(), value = list()),
          operatorLongFormat = list(types = list(), value = ""),
          operatorMeasurementPlot = FALSE,
          operatorWideFormat = list(types = list(), value = ""),
          partLongFormat = list(types = list(), value = ""),
          partMeasurementPlot = FALSE,
          partMeasurementPlotAllValues = FALSE,
          partWideFormat = list(types = list(), value = ""),
          plotHeight = 320,
          plotWidth = 480,
          processVariationReference = "studySd",
          rChart = FALSE,
          report = FALSE,
          reportAverageChartByOperator = TRUE,
          reportCharacteristic = TRUE,
          reportCharacteristicText = "",
          reportDate = TRUE,
          reportDateText = "",
          reportGaugeName = TRUE,
          reportGaugeNameText = "",
          reportGaugeNumber = TRUE,
          reportGaugeNumberText = "",
          reportGaugeTable = TRUE,
          reportLocation = TRUE,
          reportLocationText = "",
          reportMeasurementsByOperatorPlot = TRUE,
          reportMetaData = TRUE,
          reportPartName = TRUE,
          reportPartNameText = "",
          reportPerformedBy = TRUE,
          reportPerformedByText = "",
          reportRChartByOperator = TRUE,
          reportTitle = TRUE,
          reportTitleText = "",
          reportTolerance = TRUE,
          reportToleranceText = "",
          reportTrafficLightChart = TRUE,
          reportVariationComponents = TRUE,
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
          studyVarianceMultiplierType = "sd",
          studyVarianceMultiplierValue = 6,
          testSet = "jaspDefault",
          tolerance = FALSE,
          toleranceValue = 1,
          trafficLightChart = FALSE,
          varianceComponentsGraph = TRUE,
          xBarChart = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to msaGaugeRRnonrep must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("msaGaugeRRnonrep has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("dataFormat", "measurementLongFormat", "measurementsWideFormat", "operatorLongFormat", "operatorWideFormat", "partLongFormat", "partWideFormat", "processVariationReference", "studyVarianceMultiplierType", "testSet")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "msaGaugeRRnonrep", "msaGaugeRRnonrep.qml", options, version, FALSE))
}