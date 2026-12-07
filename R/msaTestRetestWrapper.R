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

#' Test-retest (Range method)
#'
#' The Test-retest (range method) study approximates an overall picture of the measurement system's variability. It does not separate the variability into its repeatability and reproducibility components.
#'
#' @param dataFormat, Layout of the measurement data: all observations in one column ("Single column") or spread across rows with a subgroup index ("Across rows"). The paired range method requires exactly two measurement sets. In across-rows format, select two measurement columns and use one row per unique part; rows with a missing value are excluded. In single-column format, use exactly two operator/repetition levels, with one reading for every part at each level; the first level is plotted as the 1st measurement. Rows with missing values are excluded, and a part left without a reading in both levels produces an error, as do duplicate readings and extra levels.
#' @param manualProcessSd, Specify the historical process standard deviation.
#'    Defaults to \code{FALSE}.
#' @param measurementLongFormat, The observations/data collected from the process.
#' @param measurementsWideFormat, The measurement columns (repeated observations of each part).
#' @param operator, The operators of the measurement system (or repetition index).
#' @param partLongFormat, The parts of the measurement system.
#' @param partWideFormat, The parts of the measurement system.
#' @param rChart, Plot the range chart by part.
#'    Defaults to \code{FALSE}.
#' @param repeatabilityAndReproducibilityTable, Output the short gauge study table.
#'    Defaults to \code{TRUE}.
#' @param runChartPart, Plot the measurement values against the parts.
#'    Defaults to \code{FALSE}.
#' @param scatterPlotMeasurement, Plot a scatter plot of the measurements.
#'    Defaults to \code{TRUE}.
#' @param scatterPlotMeasurementAllValues, Display all measurement values on the scatter plot.
#'    Defaults to \code{FALSE}.
#' @param scatterPlotMeasurementFitLine, Fit a regression line to the scatter plot.
#'    Defaults to \code{TRUE}.
#' @param tolerance, Include a tolerance (specification) value in the analysis.
#'    Defaults to \code{FALSE}.
#' @param trafficLightChart, Plot the traffic light graph: GRR as a percentage of each selected positive reference (process standard deviation or tolerance), one panel each.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
msaTestRetest <- function(
          data = NULL,
          version = "1",
          dataFormat = "longFormat",
          manualProcessSd = FALSE,
          manualProcessSdValue = 1,
          measurementLongFormat = list(types = list(), value = ""),
          measurementsWideFormat = list(types = list(), value = list()),
          operator = list(types = list(), value = ""),
          partLongFormat = list(types = list(), value = ""),
          partWideFormat = list(types = list(), value = ""),
          plotHeight = 320,
          plotWidth = 480,
          rChart = FALSE,
          repeatabilityAndReproducibilityTable = TRUE,
          runChartPart = FALSE,
          scatterPlotMeasurement = TRUE,
          scatterPlotMeasurementAllValues = FALSE,
          scatterPlotMeasurementFitLine = TRUE,
          tolerance = FALSE,
          toleranceValue = 1,
          trafficLightChart = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to msaTestRetest must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("msaTestRetest has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("dataFormat", "measurementLongFormat", "measurementsWideFormat", "operator", "partLongFormat", "partWideFormat")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "msaTestRetest", "msaTestRetest.qml", options, version, FALSE))
}