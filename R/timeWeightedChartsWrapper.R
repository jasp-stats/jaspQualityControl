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

#' Time Weighted Charts
#'
#' Two very effective alternatives to the Shewhart control chart may be used when small process shifts are of interest: the cumulative sum (CUSUM) control chart and the exponentially weighted moving average (EWMA) control chart. CUSUM and EWMA control charts are excellent alternatives to the Shewhart control chart for Phase II process monitoring situations. Collectively, they are sometimes called time-weighted control charts. Like X-bar charts, they monitor the mean of the process, but, unlike X-bar charts, they take the previous values into account at each point. Moreover, these charts are considered a reliable estimate when the correct standard deviation is available.
#'
#' @param axisLabels, Optional subgroup names for each row, used as x-axis labels.
#' @param cumulativeSumChart, Display the cumulative sum (CUSUM) chart, sensitive to small shifts in the process mean.
#'    Defaults to \code{TRUE}.
#' @param cumulativeSumChartAverageMovingRangeLength, Number of consecutive observations spanned by each moving range when estimating the standard deviation.
#' @param cumulativeSumChartNumberSd, Standardised decision interval (h), the number of standard deviations defining the control limits. The choice of h and k has a substantial impact on the performance of the CUSUM. The decision interval is generally set to 4 (sometimes 5) standard deviations.
#' @param cumulativeSumChartSdMethod, Method used to estimate the standard deviation from the data.
#' @param cumulativeSumChartSdSource, Source of the standard deviation used to form the CUSUM: estimated from the data or a historical value.
#' @param cumulativeSumChartSdValue, The historical standard deviation value. Only used when the std. dev. source is Historical.
#' @param cumulativeSumChartShiftSize, Reference value (k, also called the allowance or slack value), often chosen about halfway between the target (μ0) and the out-of-control value of the mean (μ1) that should be detected quickly. Since the CUSUM chart is used to monitor small shifts, generally 0.5 to 1 standard deviation is used (k = 0.5).
#' @param cumulativeSumChartTarget, Value used as the target (nominal) from which cumulative deviations are computed. CUSUM statistics are cumulative deviations from the target.
#' @param dataFormat, Layout of the data: all observations in one column ("Single column") or one subgroup per row ("Across rows").
#' @param exponentiallyWeightedMovingAverageChart, Display the exponentially weighted moving average (EWMA) chart, which weights recent observations more heavily to detect small shifts.
#'    Defaults to \code{FALSE}.
#' @param exponentiallyWeightedMovingAverageChartLambda, Smoothing parameter (lambda) between 0 and 1; smaller values give more weight to past observations.
#' @param exponentiallyWeightedMovingAverageChartMovingRangeLength, Number of consecutive observations spanned by each moving range when estimating the standard deviation.
#' @param exponentiallyWeightedMovingAverageChartSdMethod, Method used to estimate the standard deviation from the data.
#' @param exponentiallyWeightedMovingAverageChartSdSource, Source of the in-control standard deviation: estimated from the data or a historical value.
#' @param exponentiallyWeightedMovingAverageChartSdValue, The historical standard deviation value. Only used when the std. dev. source is Historical.
#' @param exponentiallyWeightedMovingAverageChartSigmaControlLimits, Number of standard deviations from the central line used to compute the EWMA control limits.
#' @param groupingVariableMethod, How to group when identical subgroup values are not adjacent in the dataset (top to bottom). "Subgroup value change" groups only series of identical and adjacent values; "Same subgroup value" groups all identical values regardless of adjacency. For instance, for the subgroup values [A, A, B, B, A], "Subgroup value change" yields three groups, [A, A], [B, B] and [A], whereas "Same subgroup value" yields two groups, [A, A, A] and [B, B].
#' @param measurementLongFormat, The observations collected from the process.
#' @param measurementsWideFormat, The measurement columns, with one subgroup per row.
#' @param report, Display a formatted report of the time-weighted charts combining the selected metadata and charts.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, chart name, measurement, date, etc.) in the report.
#'    Defaults to \code{TRUE}.
#' @param rule1, Flag any point beyond the control limits.
#'    Defaults to \code{TRUE}.
#' @param stagesLongFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. Only the first specified stage of each subgroup is considered.
#' @param stagesWideFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. Only one stage per subgroup is possible.
#' @param subgroup, The subgroup each observation is assigned to, or (for individual observations) an optional timestamp used as x-axis labels.
#' @param subgroupSizeType, How subgroups are formed from a single column of observations.
#' \itemize{
#'   \item \code{"individual"}: Treat each observation as an individual measurement (subgroup size of one).
#'   \item \code{"manual"}: Assign observations in order of appearance (from top to bottom) to subgroups of the specified size. If the number of observations cannot be equally divided into subgroups of the specified size, the last subgroup has the size of the remaining observations.
#'   \item \code{"groupingVariable"}: Use a single-column subgroup variable that assigns each observation to a subgroup.
#' }
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
timeWeightedCharts <- function(
          data = NULL,
          version = "1",
          axisLabels = list(types = list(), value = ""),
          cumulativeSumChart = TRUE,
          cumulativeSumChartAverageMovingRangeLength = 2,
          cumulativeSumChartNumberSd = 4,
          cumulativeSumChartSdMethod = "averageMovingRange",
          cumulativeSumChartSdSource = "data",
          cumulativeSumChartSdValue = 3,
          cumulativeSumChartShiftSize = 0.5,
          cumulativeSumChartTarget = 0,
          dataFormat = "longFormat",
          exponentiallyWeightedMovingAverageChart = FALSE,
          exponentiallyWeightedMovingAverageChartLambda = 0.3,
          exponentiallyWeightedMovingAverageChartMovingRangeLength = 2,
          exponentiallyWeightedMovingAverageChartSdMethod = "averageMovingRange",
          exponentiallyWeightedMovingAverageChartSdSource = "data",
          exponentiallyWeightedMovingAverageChartSdValue = 3,
          exponentiallyWeightedMovingAverageChartSigmaControlLimits = 3,
          groupingVariableMethod = "newLabel",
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
          stagesLongFormat = list(types = list(), value = ""),
          stagesWideFormat = list(types = list(), value = ""),
          subgroup = list(types = list(), value = ""),
          subgroupSizeType = "individual",
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to timeWeightedCharts must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("timeWeightedCharts has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("axisLabels", "cumulativeSumChartSdMethod", "cumulativeSumChartSdSource", "dataFormat", "exponentiallyWeightedMovingAverageChartSdMethod", "exponentiallyWeightedMovingAverageChartSdSource", "groupingVariableMethod", "measurementLongFormat", "measurementsWideFormat", "stagesLongFormat", "stagesWideFormat", "subgroup")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "timeWeightedCharts", "timeWeightedCharts.qml", options, version, FALSE))
}