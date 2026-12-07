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

#' Variables Charts for Subgroups
#'
#' Control charts are a set of tools used to model the variation of a process, thereby indicating its stability and establishing a state of statistical control. Variable charts for subgroups are used to monitor the behaviour of a dimensional (continuous) variable. Depending on the data collected from a given process, the analysis can be executed using historical data (Phase 2) or new data (Phase 1).
#'
#' @param axisLabels, Optional subgroup names for each row, used as x-axis labels.
#' @param chartType, Which pair of control charts to display.
#' \itemize{
#'   \item \code{"xBarAndS"}: Plot the process mean (X-bar) and the process standard deviation (s).
#'   \item \code{"xBarAndR"}: Plot the process mean (X-bar) and the process range (R).
#' }
#' @param controlLimitsNumberOfSigmas, Number of standard deviations from the central line used to compute the control limits.
#' @param dataFormat, Layout of the data: all observations in one column ("Single column") or one subgroup per row ("Across rows").
#' @param groupingVariableMethod, How to group when identical subgroup values are not adjacent in the dataset (top to bottom). "Subgroup value change" groups only series of identical and adjacent values; "Same subgroup value" groups all identical values regardless of adjacency. For instance, for the subgroup values [A, A, B, B, A], "Subgroup value change" yields three groups, [A, A], [B, B] and [A], whereas "Same subgroup value" yields two groups, [A, A, A] and [B, B].
#' @param knownParameters, Enables the use of known historical parameter values (Phase 2) for the mean and standard deviation.
#'    Defaults to \code{FALSE}.
#' @param measurementLongFormat, The observations collected from the process.
#' @param measurementsWideFormat, The measurement columns, with one subgroup per row.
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
#' @param stagesLongFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. Only the first specified stage of each subgroup is considered.
#' @param stagesWideFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. Only one stage per subgroup (row) is possible.
#' @param subgroup, The subgroup each observation is assigned to, when all observations are in a single column.
#' @param subgroupSizeType, How subgroups are formed from a single column of observations.
#' \itemize{
#'   \item \code{"manual"}: Assign observations in order of appearance to subgroups of the specified size. If the count is not divisible, the last subgroup holds the remaining observations.
#'   \item \code{"groupingVariable"}: Use a single-column subgroup variable that assigns each observation to a subgroup.
#' }
#' @param subgroupSizeUnequal, The size of the subgroups is relevant for the calculation of the process variance and subsequently the control limits. If not all subgroups have the same size, choose how this is handled.
#' \itemize{
#'   \item \code{"actualSizes"}: Calculate the control limits per subgroup, using the actual subgroup sizes.
#'   \item \code{"fixedSubgroupSize"}: Assume that all subgroups have the same size, producing the same control limits for all groups. The size of the largest subgroup is used for the calculation.
#' }
#' @param testSet, Predefined set of out-of-control tests, or a custom selection that can be individually modified.
#' @param warningLimits, Plot limits one and two standard deviations from the central line.
#'    Defaults to \code{FALSE}.
#' @param xBarAndSUnbiasingConstant, Apply the unbiasing constant when estimating the standard deviation for the X-bar & s control chart.
#'    Defaults to \code{TRUE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
variablesChartsSubgroups <- function(
          data = NULL,
          version = "1",
          axisLabels = list(types = list(), value = ""),
          chartType = "xBarAndS",
          controlLimitsNumberOfSigmas = 3,
          dataFormat = "longFormat",
          fixedSubgroupSizeValue = 5,
          groupingVariableMethod = "newLabel",
          knownParameters = FALSE,
          knownParametersMean = 0,
          knownParametersSd = 3,
          manualSubgroupSizeValue = 5,
          measurementLongFormat = list(types = list(), value = ""),
          measurementsWideFormat = list(types = list(), value = list()),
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
          stagesLongFormat = list(types = list(), value = ""),
          stagesWideFormat = list(types = list(), value = ""),
          subgroup = list(types = list(), value = ""),
          subgroupSizeType = "manual",
          subgroupSizeUnequal = "actualSizes",
          testSet = "jaspDefault",
          warningLimits = FALSE,
          xBarAndSUnbiasingConstant = TRUE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to variablesChartsSubgroups must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("variablesChartsSubgroups has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("axisLabels", "dataFormat", "groupingVariableMethod", "measurementLongFormat", "measurementsWideFormat", "stagesLongFormat", "stagesWideFormat", "subgroup", "testSet")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "variablesChartsSubgroups", "variablesChartsSubgroups.qml", options, version, FALSE))
}