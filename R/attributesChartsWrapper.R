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

#' Control Charts for Attributes
#'
#' A Shewhart control chart is a graph used to study how a process changes over time. The obtained measurements can be either variables or attributes data, and subgroups are taken from the process at regular intervals. From each subgroup one or more statistical measures (such as average, dispersion, or proportion) are plotted in time order. Each chart always has a central line, usually the average of the subgroup statistic (or based on past experience, if the process is in a state of statistical control). The control chart has two statistically determined boundaries, one on either side of the central line, called the upper control limit (UCL) and the lower control limit (LCL). They are typically placed at a distance of three times the standard deviation of the statistic being plotted. By comparing current data to these lines, conclusions can be drawn about whether the process variation is consistent (i.e., in control) or is unpredictable (i.e., out of control, and affected by special causes of variation).
#' 
#' Control charts for variables data are always used in pairs: the top chart monitors the averages (the centring of the data from the process) and the bottom chart monitors the ranges (the spread of the distribution). Control charts for attributes data consist of a single chart. Attributes data represent observations obtained by noting the presence or absence of some characteristic (attribute) in each of the items in the subgroup under consideration, then counting how many items do or do not possess the attribute, or how many such events occur in the item, group or area. Attributes data are generally rapid and inexpensive to obtain and often do not require specialised collection skills.
#' 
#' The assumed distribution for attributes data has only one independent parameter, the average level. The p and np control charts are based on the binomial distribution (for defectives), while the u and c control charts are based on the Poisson distribution (for defects). There are many types of count-based data that cannot be characterised by either a binomial (p and np) or a Poisson (u and c) distribution. When such data are placed on p, np, u, or c control charts the limits based on these models would be wrong. The Laney p' (p prime) and u' (u prime) charts are used to monitor attributes data if the sample sizes are variable and often very large. In such cases, it is common for the average proportion or rate to vary over the sampling period, a phenomenon known as overdispersion. Overdispersion means the sample-to-sample variation (i.e., the between-sample variation) is much larger than the variation within the sample. Underdispersion is the opposite.
#' 
#' Unlike the attributes control charts, the X-mR control chart makes no assumptions about the relationship between the location and the dispersion parameter. It directly measures the location with the average and the dispersion with the moving ranges. Thus, while the p, np, u, and c control charts use "theoretical" limits, the X-mR control chart uses "empirical" limits. X-mR control charts are used if the sample sizes are reasonably constant. Laney control charts are used if sample sizes vary; if the sample size is constant the Laney control chart is exactly the same as the X-mR control chart.
#'
#' @param attributesChart, Type of attributes chart to display.
#' \itemize{
#'   \item \code{"defectives"}: Charts for products that are either defective or not defective (binary).
#'   \item \code{"defects"}: Charts for products that can have multiple defects per unit.
#'   \item \code{"xmr"}: Charts the process values (individuals) and moving range (mR) over time using empirical limits.
#' }
#' @param defectiveOrDefect, The number of items that do or do not possess the attribute (defectives), or the number of defects per subgroup.
#' @param report, Display a formatted report of the attribute control charts combining the selected metadata.
#'    Defaults to \code{FALSE}.
#' @param reportMetaData, Include a metadata header (title, name, appraiser, ID, etc.) in the report.
#'    Defaults to \code{TRUE}.
#' @param timeStamp, Optional column used as x-axis labels.
#' @param total, The sample (subgroup) size of each observation.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
attributesCharts <- function(
          data = NULL,
          version = "1",
          attributesChart = "defectives",
          attributesChartDefectivesChartType = "npChart",
          attributesChartDefectsChartType = "cChart",
          defectiveOrDefect = list(types = list(), value = ""),
          plotHeight = 320,
          plotWidth = 480,
          report = FALSE,
          reportAppraiser = TRUE,
          reportAppraiserText = "",
          reportFrequency = TRUE,
          reportFrequencyText = "",
          reportId = TRUE,
          reportIdText = "",
          reportMeasurementName = TRUE,
          reportMeasurementNameText = "",
          reportMeasusrementSystemName = TRUE,
          reportMeasusrementSystemNameText = "",
          reportMetaData = TRUE,
          reportPerformedBy = TRUE,
          reportPerformedByText = "",
          reportSubgroupSize = TRUE,
          reportSubgroupSizeText = "",
          reportTime = TRUE,
          reportTimeText = "",
          reportTitle = TRUE,
          reportTitleText = "",
          timeStamp = list(types = list(), value = ""),
          total = list(types = list(), value = ""),
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to attributesCharts must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("attributesCharts has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("defectiveOrDefect", "timeStamp", "total")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspQualityControl", "attributesCharts", "attributesCharts.qml", options, version, FALSE))
}