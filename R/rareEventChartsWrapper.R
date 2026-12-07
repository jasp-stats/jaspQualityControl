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

#' Rare Event Charts
#'
#' Two very effective alternatives to the Shewhart control chart may be used when monitoring rare events or when small process shifts are of interest: the g chart and the t chart. These charts are particularly useful for situations where events occur infrequently and traditional Shewhart control charts may not be as effective. The g and t charts belong to the broader category of rare event control charts and are designed to handle scenarios where monitoring the time between events or the number of opportunities between events is more meaningful than tracking continuous data points.
#' - **G chart**: used to monitor the number of opportunities (such as units produced or time intervals) between rare events. It is particularly effective in processes where defects are infrequent and the main interest is in the distance between these occurrences.
#' - **T chart**: used to monitor the time between rare events. This chart is suitable for processes where time intervals are of interest, such as monitoring the time between machine breakdowns, customer complaints, or other rare events.
#' 
#' The g and t charts are essential tools in Statistical Quality Control (SQC) when dealing with rare events, providing a more sensitive approach to detect shifts in processes where events do not occur frequently enough for traditional methods to be effective.
#'
#' @param dataType, Whether the variable contains the timepoint at which each event occurred or the interval between events.
#' \itemize{
#'   \item \code{"dataTypeDates"}: The data specify a timepoint at which each event took place.
#'   \item \code{"dataTypeInterval"}: The data specify the time or number of opportunities between events.
#' }
#' @param dataTypeDatesFormatDate, The date format in the data, where D = day, M = month, Y = year (e.g. DMY = 30/12/2024). The separator symbol does not matter.
#' @param dataTypeDatesFormatTime, The time format in the data, where H = hour, M = minute, S = second (e.g. HMS = 01:02:03). Ip and IMp refer to integer hours with am/pm (e.g. 12pm, 12:30pm). The separator symbol does not matter.
#' @param dataTypeDatesStructure, The structure of the timepoints: date only, time only, date and time, or time and date.
#' @param dataTypeIntervalTimeFormat, The time format of the interval, where H = hour, M = minute, S = second.
#' @param dataTypeIntervalType, The unit in which the interval is expressed. Opportunities, hours, and days are read as is (times treated as decimal, e.g. 1.25 hours = 1 hour 15 minutes). Select Time to specify a time format.
#' @param gChart, Display the g chart, monitoring the number of opportunities between rare events.
#'    Defaults to \code{TRUE}.
#' @param gChartHistoricalProportion, The historical proportion value. Only used when the proportion source is Historical.
#' @param gChartProportionSource, Source of the proportion used in the g chart calculations: estimated from the data or a historical value.
#' @param report, Display a formatted report of the rare event charts combining the selected metadata and charts.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, chart name, measurement, date, etc.) in the report.
#'    Defaults to \code{TRUE}.
#' @param rule1, Test 1 (beyond limit): flag one point beyond the control limits.
#'    Defaults to \code{TRUE}.
#' @param rule2, Test 2 (shift): flag N consecutive points on the same side of the central line.
#'    Defaults to \code{FALSE}.
#' @param rule3, Test 3 (trend): flag N consecutive points all increasing or all decreasing.
#'    Defaults to \code{FALSE}.
#' @param rule4, Test 4 (oscillation): flag N points in a row alternating up and down.
#'    Defaults to \code{FALSE}.
#' @param rule9, Test 9 (Benneyan test): flag N points in a row equal to 0.
#'    Defaults to \code{FALSE}.
#' @param stage, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change.
#' @param tChart, Display the t chart, monitoring the time between rare events.
#'    Defaults to \code{FALSE}.
#' @param tChartDistribution, Distribution used to calculate the t chart control limits.
#' @param tChartDistributionParameterSource, Source of the distribution parameters: best-fit estimate from the data or historical values.
#' @param tChartHistoricalParametersScale, Historical scale parameter of the distribution. Only used with historical parameters.
#' @param tChartHistoricalParametersWeibullShape, Historical Weibull shape parameter. Only used with a Weibull distribution and historical parameters.
#' @param testSet, Predefined JASP test set, or a custom selection of tests that can be individually modified.
#' @param variable, Either the timepoint at which each event took place or the interval between events.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
rareEventCharts <- function(
          data = NULL,
          version = "1",
          dataType = "dataTypeDates",
          dataTypeDatesFormatDate = "dm",
          dataTypeDatesFormatTime = "HM",
          dataTypeDatesStructure = "dateTime",
          dataTypeIntervalTimeFormat = "HM",
          dataTypeIntervalType = "opportunities",
          gChart = TRUE,
          gChartHistoricalProportion = 0.5,
          gChartProportionSource = "data",
          plotHeight = 320,
          plotWidth = 480,
          report = FALSE,
          reportChartName = TRUE,
          reportChartNameText = "",
          reportDate = TRUE,
          reportDateText = "",
          reportFootnote = TRUE,
          reportFootnoteText = "",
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
          rule2 = FALSE,
          rule2Value = 9,
          rule3 = FALSE,
          rule3Value = 6,
          rule4 = FALSE,
          rule4Value = 14,
          rule9 = FALSE,
          rule9Value = 3,
          stage = list(types = list(), value = ""),
          tChart = FALSE,
          tChartDistribution = "weibull",
          tChartDistributionParameterSource = "data",
          tChartHistoricalParametersScale = 2,
          tChartHistoricalParametersWeibullShape = 2,
          testSet = "jaspDefault",
          variable = list(types = list(), value = ""),
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to rareEventCharts must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("rareEventCharts has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("dataTypeDatesFormatDate", "dataTypeDatesFormatTime", "dataTypeDatesStructure", "dataTypeIntervalTimeFormat", "dataTypeIntervalType", "gChartProportionSource", "stage", "tChartDistribution", "tChartDistributionParameterSource", "testSet", "variable")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "rareEventCharts", "rareEventCharts.qml", options, version, FALSE))
}