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

#' Process Capability Study
#'
#' A process capability study analyses a process to determine whether it is capable of producing good quality products, using data from an initial run of parts to predict whether the manufacturing process can repeatably produce parts that meet specifications. A subgroup is a group of parts that are produced under the same set of conditions.
#' 
#' Rational subgroup: "A subgroup gathered in such a manner as to give the maximum chance for the measurements in each subgroup to be alike and the maximum chance for the subgroups to differ from the other. This subgrouping scheme enables a determination of whether the process variation includes special cause variation." [1]
#'
#' @param axisLabels, Optional subgroup names for each row, used as x-axis labels.
#' @param controlChart, Display a control chart of the process to assess its stability; select the chart type below.
#'    Defaults to \code{TRUE}.
#' @param controlChartSdEstimationMethodGroupSize, Whether the within-subgroup standard deviation is estimated for subgroups larger than one or for individual observations (size of one).
#' @param controlChartSdEstimationMethodGroupSizeLargerThanOne, Estimator for the within-subgroup standard deviation. Pooled is a common default for capability analysis and is the most efficient estimate of the within-subgroup variation, especially for larger or unequal subgroups.
#' @param controlChartSdEstimationMethodMeanMovingRangeLength, Number of consecutive observations spanned by each moving range when estimating the standard deviation for individuals data.
#' @param controlChartSdUnbiasingConstant, Apply the unbiasing constant when estimating the standard deviation.
#'    Defaults to \code{TRUE}.
#' @param controlLimitsNumberOfSigmas, Number of standard deviations from the central line used to compute the control limits.
#' @param dataFormat, Layout of the data: all observations in one column ("Single column") or one subgroup per row ("Across rows").
#' @param dataTransformation, Transformation applied to the data before any analysis. The available transformations are described under Data transformation below.
#' @param dataTransformationContinuityAdjustment, If enabled, the Box-Cox transform includes a continuity adjustment term (see Data transformation below).
#'    Defaults to \code{FALSE}.
#' @param dataTransformationLambda, Numerical value of the lambda parameter of the transforms. This option is disabled for transforms which automatically estimate their parameter(s).
#' @param dataTransformationMethod, Method for selecting the best lambda value. 'Log-Lik' maximises the normal likelihood of the transformed variable. 'SD' minimises the sums of squares of the power-transformed variable. 'Average moving range' minimises the estimate of variability based on the average moving range of the power-transformed variable. 'Log-Lik' and 'SD' are appropriate for grouped data: they use the variation within subgroups (with subgroup size 1, the overall variation). 'Average moving range' is appropriate for individuals data.
#' @param dataTransformationShift, Numerical value of the shift parameter used for transforms that accept bounded data. This option is disabled for unbounded transforms (Yeo-Johnson, Johnson).
#' @param groupingVariableMethod, How to group when identical subgroup values are not adjacent in the dataset (top to bottom). "Subgroup value change" groups only series of identical and adjacent values; "Same subgroup value" groups all identical values regardless of adjacency. For instance, for the subgroup values [A, A, B, B, A], "Subgroup value change" yields three groups, [A, A], [B, B] and [A], whereas "Same subgroup value" yields two groups, [A, A, A] and [B, B].
#' @param histogram, Display a histogram of the process values.
#'    Defaults to \code{TRUE}.
#' @param histogramBinBoundaryDirection, Whether the histogram bin intervals are left-open or right-open.
#' @param histogramBinNumber, Number of bins used for the histogram.
#' @param histogramDensityLine, Add a line representing the fitted distribution to the histogram.
#'    Defaults to \code{TRUE}.
#' @param historicalMean, Use a fixed historical mean instead of estimating it from the data.
#'    Defaults to \code{FALSE}.
#' @param historicalStdDev, Use a fixed historical standard deviation instead of estimating it from the data.
#'    Defaults to \code{FALSE}.
#' @param lowerSpecificationLimit, The value used as the lower tolerance limit.
#'    Defaults to \code{FALSE}.
#' @param lowerSpecificationLimitBoundary, Whether the lower specification limit is a physical boundary that cannot be exceeded.
#'    Defaults to \code{FALSE}.
#' @param measurementLongFormat, The observations/data collected from a process parameter.
#' @param measurementsWideFormat, The measurement columns, with one subgroup per row.
#' @param nonNormalDistribution, The non-normal distribution used to model the data. The two-parameter Weibull, log-normal, gamma and log-logistic fits require positive measurements. If a measurement is zero or negative, consider the 3-parameter Weibull for capability estimates when a lower threshold is appropriate for the process. To keep the selected distribution, you can use Transform data to select a suitable transformation that yields positive measurements. The probability table and plot use their own selected distribution and the same measurements after any selected transformation.
#' @param nonNormalMethod, Method used to calculate the capability statistics for non-normally distributed data. Historical parameter fields below let you fix selected distribution parameters instead of estimating them. If not all parameters are set historically, JASP keeps the historical parameters fixed while estimating the remaining parameters freely.
#' @param nullDistribution, The distribution used to examine the data in the probability plot.
#' @param probabilityPlot, Display the probability table and plot, examining whether the data follow the chosen distribution.
#'    Defaults to \code{TRUE}.
#' @param probabilityPlotGridLines, Add grid lines to the probability plot.
#'    Defaults to \code{FALSE}.
#' @param probabilityPlotRankMethod, Method used to calculate the rank of the data in the probability plot. Benard's median rank is the most common and very close to the exact method.
#' @param processCapabilityPlot, Plot the frequency distribution with the fitted distribution based on the overall and within process variation, compared to the specification limits.
#'    Defaults to \code{TRUE}.
#' @param processCapabilityPlotBinNumber, Number of classes (bins) plotted in the process capability plot.
#' @param processCapabilityPlotDistributions, Overlay the fitted distribution curves (within and overall) on the plot.
#'    Defaults to \code{TRUE}.
#' @param processCapabilityPlotSpecificationLimits, Display the specification limits as vertical lines on the plot.
#'    Defaults to \code{TRUE}.
#' @param processCapabilityPlotXAxisModification, Optional modifications to the x-axis labelling of the plot.
#' \itemize{
#'   \item \code{"none"}
#'   \item \code{"thin"}
#'   \item \code{"compress"}
#' }
#' @param processCapabilityTable, Display the process capability and performance tables (Cp, Cpk, Pp, Ppk, Cpm, and non-conformance statistics).
#'    Defaults to \code{TRUE}.
#' @param processCapabilityTableCi, Display confidence intervals for the capability statistics (normal distribution only); set the confidence level alongside.
#'    Defaults to \code{TRUE}.
#' @param processCapabilityTableZ, Display the short-term Z (ST) and long-term Z (LT) sigma-level statistics. Z (ST) is equal to 3 * Cpk and Z (LT) is equal to 3 * Ppk; they correspond to the distance of the process mean to the nearest bound in standard deviation units.
#'    Defaults to \code{FALSE}.
#' @param processCapabilityTableZBench, Sigma level based on total defect probability across both specification limits, as opposed to Z (ST)/Z (LT) which equal 3·Cpk/3·Ppk (distance to the nearest bound). Z.bench (ST) uses the within and Z.bench (LT) the overall standard deviation; it is the standard normal quantile of one minus the total defect probability. It equals Z (ST) / Z (LT) only for one-sided tolerances; for two-sided tolerances it is smaller because both tails contribute.
#'    Defaults to \code{FALSE}.
#' @param report, Display a formatted process capability report combining the selected metadata and components.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, location, machine, variable, date, etc.) in the report.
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
#' @param stagesLongFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. The first stage is the baseline for reported changes. Only the first specified stage of each subgroup is considered.
#' @param stagesWideFormat, Column that assigns a stage to each subgroup. A new stage starts each time the stage value changes from one row to the next, so a recurring value (e.g., A, B, A) forms separate stages, plotted in row order and each with its own limits and estimates. Moving ranges do not span a stage change. The first stage is the baseline for reported changes. Only one stage per subgroup is possible.
#' @param subgroup, The subgroup each observation is assigned to, when all observations are in a single column.
#' @param subgroupSizeType, How subgroups are formed from a single column of observations.
#' \itemize{
#'   \item \code{"manual"}: Assign observations in order of appearance (from top to bottom) to subgroups of the specified size. If the number of observations cannot be equally divided into subgroups of the specified size, the last subgroup has the size of the remaining observations.
#'   \item \code{"groupingVariable"}: Use a single-column subgroup variable that assigns each observation to a subgroup.
#' }
#' @param subgroupSizeUnequal, The size of the subgroups is relevant for the calculation of the process variance and subsequently the control limits. If not all subgroups have the same size, choose how this is handled.
#' \itemize{
#'   \item \code{"actualSizes"}: Calculate the control limits per subgroup, using the actual subgroup sizes.
#'   \item \code{"fixedSubgroupSize"}: Assume that all subgroups have the same size, producing the same control limits for all groups. The size of the largest subgroup is used for the calculation.
#' }
#' @param target, The value used as the target.
#'    Defaults to \code{FALSE}.
#' @param testSet, Predefined set of out-of-control tests, or a custom selection that can be individually modified.
#' @param upperSpecificationLimit, The value used as the upper tolerance limit.
#'    Defaults to \code{FALSE}.
#' @param upperSpecificationLimitBoundary, Whether the upper specification limit is a physical boundary that cannot be exceeded.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
processCapabilityStudies <- function(
          data = NULL,
          version = "1",
          axisLabels = list(types = list(), value = ""),
          capabilityStudyType = "normalCapabilityAnalysis",
          controlChart = TRUE,
          controlChartSdEstimationMethodGroupSize = "equalOne",
          controlChartSdEstimationMethodGroupSizeEqualOne = "meanMovingRange",
          controlChartSdEstimationMethodGroupSizeLargerThanOne = "rBar",
          controlChartSdEstimationMethodMeanMovingRangeLength = 2,
          controlChartSdUnbiasingConstant = TRUE,
          controlChartType = "xmr",
          controlLimitsNumberOfSigmas = 3,
          dataFormat = "longFormat",
          dataTransformation = "none",
          dataTransformationContinuityAdjustment = FALSE,
          dataTransformationLambda = 0,
          dataTransformationMethod = "loglik",
          dataTransformationShift = 0,
          fixedSubgroupSizeValue = 5,
          groupingVariableMethod = "newLabel",
          histogram = TRUE,
          histogramBinBoundaryDirection = "left",
          histogramBinNumber = 10,
          histogramDensityLine = TRUE,
          historicalLocation = FALSE,
          historicalLocationValue = 1,
          historicalLogMean = FALSE,
          historicalLogMeanValue = 1,
          historicalLogStdDev = FALSE,
          historicalLogStdDevValue = 1,
          historicalMean = FALSE,
          historicalMeanValue = 0,
          historicalScale = FALSE,
          historicalScaleValue = 1,
          historicalShape = FALSE,
          historicalShapeValue = 1,
          historicalStdDev = FALSE,
          historicalStdDevValue = 1,
          historicalThreshold = FALSE,
          historicalThresholdValue = 1,
          lowerSpecificationLimit = FALSE,
          lowerSpecificationLimitBoundary = FALSE,
          lowerSpecificationLimitValue = -1,
          manualSubgroupSizeValue = 1,
          measurementLongFormat = list(types = list(), value = ""),
          measurementsWideFormat = list(types = list(), value = list()),
          nonNormalDistribution = "weibull",
          nonNormalMethod = "percentile",
          nullDistribution = "normal",
          plotHeight = 320,
          plotWidth = 480,
          probabilityPlot = TRUE,
          probabilityPlotGridLines = FALSE,
          probabilityPlotRankMethod = "bernard",
          processCapabilityPlot = TRUE,
          processCapabilityPlotBinNumber = 10,
          processCapabilityPlotDistributions = TRUE,
          processCapabilityPlotSpecificationLimits = TRUE,
          processCapabilityPlotXAxisModification = "none",
          processCapabilityTable = TRUE,
          processCapabilityTableCi = TRUE,
          processCapabilityTableCiLevel = 0.9,
          processCapabilityTableZ = FALSE,
          processCapabilityTableZBench = FALSE,
          report = FALSE,
          reportConclusion = TRUE,
          reportConclusionText = "",
          reportDate = TRUE,
          reportDateText = "",
          reportLine = TRUE,
          reportLineText = "",
          reportLocation = TRUE,
          reportLocationText = "",
          reportMachine = TRUE,
          reportMachineText = "",
          reportMetaData = TRUE,
          reportProbabilityPlot = TRUE,
          reportProcess = TRUE,
          reportProcessCapabilityPlot = TRUE,
          reportProcessCapabilityTables = TRUE,
          reportProcessStability = TRUE,
          reportProcessText = "",
          reportReportedBy = TRUE,
          reportReportedByText = "",
          reportTitle = TRUE,
          reportTitleText = "",
          reportVariable = TRUE,
          reportVariableText = "",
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
          target = FALSE,
          targetValue = 0,
          testSet = "jaspDefault",
          upperSpecificationLimit = FALSE,
          upperSpecificationLimitBoundary = FALSE,
          upperSpecificationLimitValue = 1,
          xBarMovingRangeLength = 2,
          xmrChartMovingRangeLength = 2,
          xmrChartSpecificationLimits = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to processCapabilityStudies must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("processCapabilityStudies has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("axisLabels", "controlChartSdEstimationMethodGroupSize", "controlChartSdEstimationMethodGroupSizeEqualOne", "controlChartSdEstimationMethodGroupSizeLargerThanOne", "controlChartType", "dataFormat", "dataTransformation", "dataTransformationMethod", "groupingVariableMethod", "histogramBinBoundaryDirection", "measurementLongFormat", "measurementsWideFormat", "nonNormalDistribution", "nonNormalMethod", "nullDistribution", "probabilityPlotRankMethod", "stagesLongFormat", "stagesWideFormat", "subgroup", "testSet")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "processCapabilityStudies", "processCapabilityStudies.qml", options, version, FALSE))
}