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

#' Type 1 Instrument Capability Study
#'
#' A Type 1 Instrument Capability Study (Type 1 Gauge) is performed before a Gauge r&R study to assess the capability of a measurement instrument using bias and repeatability. A single part with a known reference value is measured repeatedly by one operator.
#'
#' @param biasTable, Display the basic statistics and capability tables.
#'    Defaults to \code{TRUE}.
#' @param histogram, Display a histogram of the measurements (bias).
#'    Defaults to \code{FALSE}.
#' @param histogramBinBoundaryDirection, Whether the histogram bin intervals are left-open or right-open.
#' @param histogramBinWidthType, Method used to determine the histogram bin width.
#' @param histogramManualNumberOfBins, Number of bins to use when the bin width type is set to Manual.
#' @param histogramMeanCi, Show a confidence interval for the mean; set its width below.
#'    Defaults to \code{TRUE}.
#' @param histogramMeanLine, Show the mean value of the measurements on the histogram.
#'    Defaults to \code{TRUE}.
#' @param histogramReferenceValueLine, Show the reference value on the histogram.
#'    Defaults to \code{TRUE}.
#' @param measurement, The observations/data collected from the process. Repeated measurements of a single reference part.
#' @param percentToleranceForCg, Percentage of the tolerance used to compute the capability index Cg.
#' @param referenceValue, The known reference (master) value of the measured part.
#' @param runChart, Display the run chart of the measurements across observations.
#'    Defaults to \code{TRUE}.
#' @param runChartIndividualMeasurementDots, Show the individual measurement values as dots on the run chart.
#'    Defaults to \code{TRUE}.
#' @param runChartToleranceLimitLines, Show the boundaries of the reference interval (tolerance limits) on the run chart.
#'    Defaults to \code{TRUE}.
#' @param studyVarianceMultiplier, Number of standard deviations used to express the instrument (study) variation.
#' @param tTest, Display the one-sample t-test table for the observed bias against zero.
#'    Defaults to \code{TRUE}.
#' @param tTestCiLevel, Width of the confidence interval for the bias.
#' @param toleranceRange, The width of the tolerance (specification) range of the process.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
msaType1Gauge <- function(
          data = NULL,
          version = "1",
          biasTable = TRUE,
          histogram = FALSE,
          histogramBinBoundaryDirection = "left",
          histogramBinWidthType = "sturges",
          histogramManualNumberOfBins = 30,
          histogramMeanCi = TRUE,
          histogramMeanCiLevel = 0.95,
          histogramMeanLine = TRUE,
          histogramReferenceValueLine = TRUE,
          measurement = list(types = list(), value = ""),
          percentToleranceForCg = 20,
          plotHeight = 320,
          plotWidth = 480,
          referenceValue = 0,
          runChart = TRUE,
          runChartIndividualMeasurementDots = TRUE,
          runChartToleranceLimitLines = TRUE,
          studyVarianceMultiplier = "6",
          tTest = TRUE,
          tTestCiLevel = 0.95,
          toleranceRange = 1,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to msaType1Gauge must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("msaType1Gauge has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("histogramBinBoundaryDirection", "histogramBinWidthType", "measurement", "studyVarianceMultiplier")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "msaType1Gauge", "msaType1Gauge.qml", options, version, FALSE))
}