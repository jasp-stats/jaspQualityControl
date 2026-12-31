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
processCapabilityStudiesInternal <- function(jaspResults, dataset, options) {
  wideFormat <- options[["dataFormat"]] == "wideFormat"
  # In wide format we have one subgroup per row, else we need a either a grouping variable or later specify subgroup size manually
  if (wideFormat) {
    measurements <- unlist(options[["measurementsWideFormat"]])
    axisLabels <- options[["axisLabels"]]
    stages <- options[["stagesWideFormat"]]
    factorVariables <- c(axisLabels, stages)
  } else {
    measurements <- options[["measurementLongFormat"]]
    subgroupVariable <- options[["subgroup"]]
    stages <- options[["stagesLongFormat"]]
    factorVariables <- c(subgroupVariable, stages)
  }

  measurements <- measurements[measurements != ""]
  factorVariables <- factorVariables[factorVariables != ""]

  # Check if analysis is ready
  if (wideFormat) {
    ready <- length(measurements) > 0
  } else if (!wideFormat && options[["subgroupSizeType"]] == "manual") {
    ready <- length(measurements) == 1
  } else if (!wideFormat && options[["subgroupSizeType"]] == "groupingVariable") {
    ready <- length(measurements) == 1 && !identical(subgroupVariable, "")
  }

  # Data reading
  if (is.null(dataset) && ready) {
    if (length(factorVariables) >= 1) {
      dataset <- .readDataSetToEnd(columns.as.numeric = measurements, columns.as.factor = factorVariables)
    } else {
      dataset <- .readDataSetToEnd(columns.as.numeric = measurements)
    }
  }

  # Some error handling and messages
  if (ready) {
    if (wideFormat || options[["subgroupSizeType"]] == "manual")
      dataset <- .qcRemoveTrailingEmptyRows(dataset, measurements, labelColumns = if (wideFormat) factorVariables else stages)
    plotNotes <- ""
    if (!identical(stages, "")) {
      if ((!wideFormat && options[["subgroupSizeType"]] == "manual" &&
           any(lapply(split(dataset[[stages]], ceiling(seq_along(dataset[[stages]])/options[["manualSubgroupSizeValue"]])), FUN = function(x)length(unique(na.omit(x)))) > 1)) ||
          (!wideFormat && options[["subgroupSizeType"]] == "groupingVariable" &&
           any(table(dplyr::count(dataset, dplyr::across(dplyr::all_of(c(stages, subgroupVariable))))[[subgroupVariable]]) > 1))) {
        plotNotes <- paste0(plotNotes, gettext("One or more subgroups are assigned to more than one stage, only first stage is considered.<br>"))
      }
      if (anyNA(dataset[[stages]])) {
        nDroppedStageRows <- sum(is.na(dataset[[stages]]))
        if (!wideFormat && options[["subgroupSizeType"]] == "manual") {
          dataset <- .removeObservationsWithoutStageManualSubgroups(dataset, measurements, stages, options[["manualSubgroupSizeValue"]])
        } else {
          dataset <- dataset[!is.na(dataset[[stages]]),]
        }
        removalNote <- if (wideFormat) {
          ngettext(nDroppedStageRows,
                   "Removed %i subgroup that was not assigned to any stage.<br>",
                   "Removed %i subgroups that were not assigned to any stage.<br>")
        } else {
          ngettext(nDroppedStageRows,
                   "Removed %i observation that was not assigned to any stage.<br>",
                   "Removed %i observations that were not assigned to any stage.<br>")
        }
        plotNotes <- paste0(plotNotes, sprintf(removalNote, nDroppedStageRows))
      }
    }
    if (!wideFormat && options[["subgroupSizeType"]] == "groupingVariable" && (anyNA(dataset[[subgroupVariable]]) ||
                                                                               any(dataset[[subgroupVariable]] == ""))) {
      nDroppedSubgroupRows <- sum(is.na(dataset[[subgroupVariable]]) | dataset[[subgroupVariable]] == "")
      dataset <- dataset[!is.na(dataset[[subgroupVariable]]),]
      dataset <- dataset[dataset[[subgroupVariable]] != "",]
      plotNotes <- paste0(plotNotes, gettextf("Removed %i observation(s) that were not assigned to any subgroups.<br>", nDroppedSubgroupRows))
    }
  }

  # Rearrange data if not already wide format (one group per row)
  if (!wideFormat && ready) {
    reshapeOutputList <- .reshapeSubgroupDataLongToWide(dataset, measurements, stages = stages, subgroupVariable = subgroupVariable,
                                                        subgroupSizeType = options[["subgroupSizeType"]],
                                                        manualSubgroupSizeValue = options[["manualSubgroupSizeValue"]],
                                                        subgroupVariableMethod = options[["groupingVariableMethod"]])
    dataset <- reshapeOutputList$dataset
    measurements <- reshapeOutputList$measurements
    axisLabels <- reshapeOutputList$axisLabels
    xAxisTitle <- reshapeOutputList$xAxisTitle
  } else if (wideFormat && ready) {
    if (axisLabels != "") {
      xAxisTitle <- options[["axisLabels"]]
      axisLabels <- dataset[[axisLabels]]
    } else {
      xAxisTitle <- gettext("Sample")
    }
  }


  # Error Handling
  if (ready) {
    .hasErrors(dataset, type = c('infinity'),
               all.target = measurements, exitAnalysisIfErrors = TRUE)
  }

  # Transform data as needed
  if (ready) {
    results <- .qcDataTransformations(jaspResults, dataset, measurements, options)
    dataset <- results[["dataset"]]
    # change specifications (limits + target value)
    transformedSpecs <- results[["transformedSpecs"]]
    options <- modifyList(options, transformedSpecs)
  }

  # Plot note about R/S chart recommendation
  if (length(measurements) > 5 && options[["controlChartType"]] == "xBarR") # if the subgroup size is above 5, R chart is not recommended
    plotNotes <- paste0(plotNotes, gettext("Subgroup size is >5, results may be biased. An s-chart is recommended."))

  # Report
  if (options[["report"]]) {
    nElements <- sum(options[["reportProcessStability"]]*2, options[["reportProcessCapabilityPlot"]], options[["reportProbabilityPlot"]],
      options[["reportProcessCapabilityTables"]], options[["reportMetaData"]])
    plotHeight <- ceiling(nElements/2) * 500
    reportPlot <- createJaspPlot(title = gettext("Process Capability Report"), width = 1250, height = plotHeight)
    jaspResults[["report"]] <- reportPlot
    jaspResults[["report"]]$dependOn(c(
      "subgroups", "controlChartType", "controlLimitsNumberOfSigmas",
      "capabilityStudyType", "nonNormalDistribution", "nonNormalMethod",
      "lowerSpecificationLimitBoundary", "upperSpecificationLimitBoundary",
      "processCapabilityPlotBinNumber", "processCapabilityPlotDistributions",
      "processCapabilityPlotSpecificationLimits", "processCapabilityPlotXAxisModification", "xBarMovingRangeLength",
      "xmrChartMovingRangeLength", "xmrChartSpecificationLimits", "probabilityPlotRankMethod",
      "histogramBinBoundaryDirection", "nullDistribution", "controlChartSdEstimationMethodGroupSizeLargerThanOne",
      "controlChartSdEstimationMethodGroupSizeEqualOne", "controlChartSdUnbiasingConstant",
      .qcDataOptionNames(), .qcReportOptionNames(), .getDependenciesControlChartRules()
    ))

    if((!options[["upperSpecificationLimit"]] && !options[["lowerSpecificationLimit"]]) && options[["reportProcessCapabilityTables"]]) {
      reportPlot$setError(gettext("Set at least one specification limit (upper or lower) to start the analysis."))
      return()
    }

    if (!options[["reportProcessStability"]] && !options[["reportProcessCapabilityPlot"]] && !options[["reportProbabilityPlot"]] &&
        !options[["reportProcessCapabilityTables"]]) {
      reportPlot$setError(gettext("No report components selected."))
      return()
    }

    if(!ready)
      return()

    # Plot meta data
    if (options[["reportTitle"]] ) {
      title <- if (options[["reportTitleText"]] == "") gettext("Process Capability Report") else options[["reportTitleText"]]
    } else {
      title <- ""
    }

    if (options[["reportMetaData"]]) {
      text <- c()
      text <- if (options[["reportLocation"]]) c(text, gettextf("Location: %s", options[["reportLocationText"]])) else text
      text <- if (options[["reportLine"]]) c(text, gettextf("Line: %s", options[["reportLineText"]])) else text
      text <- if (options[["reportMachine"]]) c(text, gettextf("Machine: %s", options[["reportMachineText"]])) else text
      text <- if (options[["reportVariable"]]) c(text, gettextf("Variable: %s", options[["reportVariableText"]])) else text
      text <- if (options[["reportProcess"]]) c(text, gettextf("Process: %s", options[["reportProcessText"]])) else text
      text <- if (options[["reportDate"]]) c(text, gettextf("Date: %s", options[["reportDateText"]])) else text
      text <- if (options[["reportReportedBy"]]) c(text, gettextf("Reported by: %s", options[["reportReportedByText"]])) else text
      text <- if (options[["reportConclusion"]]) c(text, gettextf("Conclusion: %s", options[["reportConclusionText"]])) else text
    } else {
      text <- NULL
    }

    plots <- list()
    tables <- list()
    plotIndexCounter <- 1
    if (options[["reportProcessStability"]]) {
      controlCharts <- list()
      # X-bar and second chart OR ImR Chart
      if (options[["controlChartType"]] == "xmr") {
        xmrCharts <- .qcCapabilityXmrCharts(options, dataset, measurements, stages)
        controlCharts[[1]] <- xmrCharts[["individualChart"]]$plotObject
        controlCharts[[2]] <- xmrCharts[["mrChart"]]$plotObject
      } else {
        secondPlotType <- switch(options[["controlChartType"]],
                                 "xBarR" = "R",
                                 "xBarS" = "s",
                                 "xBarMR" = "MMR")
        sdType <- switch(options[["controlChartType"]],
                         "xBarR" = "r",
                         "xBarS" = "s",
                         "xBarMR" = "r")
        columnsToPass <- c(measurements, stages)
        columnsToPass <- columnsToPass[columnsToPass != ""]
        fixedSubgroupSize <- if (options[["subgroupSizeUnequal"]] == "fixedSubgroupSize") options[["fixedSubgroupSizeValue"]] else ""
        unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
        # Create the rule list for the out-of-control signals
        ruleList1 <- .getRuleListSubgroupCharts(options, type = "xBar")
        ruleList2 <- .getRuleListSubgroupCharts(options, type = secondPlotType)
        controlCharts[[1]] <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = "xBar", xBarSdType = sdType,
                                            nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], stages = stages,
                                            xAxisLabels = axisLabels, tableLabels = axisLabels, fixedSubgroupSize = fixedSubgroupSize,
                                            unbiasingConstantUsed = unbiasingConstantUsed, ruleList = ruleList1)$plotObject
        controlCharts[[2]] <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = secondPlotType,
                                            nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], xAxisLabels = axisLabels,
                                            tableLabels = axisLabels, stages = stages, movingRangeLength = options[["xBarMovingRangeLength"]],
                                            fixedSubgroupSize = fixedSubgroupSize, unbiasingConstantUsed = unbiasingConstantUsed, ruleList = ruleList2)$plotObject
      }
      plots[[plotIndexCounter]] <- controlCharts
      plotIndexCounter <- plotIndexCounter + 1
    }
    if (options[["reportProcessCapabilityPlot"]]) {
      distribution <- if (options[["capabilityStudyType"]] == "normalCapabilityAnalysis") "normal" else options[["nonNormalDistribution"]]
      # a failed fit becomes an error panel, so the other report elements remain
      processCapabilityPlots <- try(.qcProcessCapabilityPlots(options, dataset, measurements, stages, distribution = distribution),
                                    silent = TRUE)
      if (jaspBase::isTryError(processCapabilityPlots))
        processCapabilityPlots <- list(.qcReportErrorPanel(gettext("Capability of the process"),
                                                           conditionMessage(attr(processCapabilityPlots, "condition"))))
      for (i in seq_along(processCapabilityPlots)) {
        plots[[plotIndexCounter]] <- processCapabilityPlots[[i]]
        plotIndexCounter <- plotIndexCounter + 1
      }
    }
    if (options[["reportProbabilityPlot"]]) {
      probabilityPlots <- try(.qcProbabilityPlotObject(options, dataset, measurements, stages), silent = TRUE)
      if (jaspBase::isTryError(probabilityPlots))
        probabilityPlots <- list(.qcReportErrorPanel(gettext("Probability plot"), conditionMessage(attr(probabilityPlots, "condition"))))
      if (identical(stages, "")) {
        plots[[plotIndexCounter]] <- probabilityPlots[[1]]
        plotIndexCounter <- plotIndexCounter + 1
      } else {
        for (j in seq_along(probabilityPlots)) {
          plots[[plotIndexCounter]] <- probabilityPlots[[j]]
          plotIndexCounter <- plotIndexCounter + 1
        }
      }
    }
    if (options[["reportProcessCapabilityTables"]]) {
      if (options[["capabilityStudyType"]] == "normalCapabilityAnalysis") {
        processSummaryDF <- .qcProcessSummaryTable(options, dataset, ready, container, measurements, stages, returnDataframe = TRUE)
        overallCapDF <- .qcProcessCapabilityTableOverall(options, dataset, ready, container, measurements, stages, returnOverallCapDataframe = TRUE)
        performanceDF <- .qcProcessCapabilityTableOverall(options, dataset, ready, container, measurements, stages, returnPerformanceDataframe = TRUE)

        if (.qcWithinProcessValid(options)) {
          potentialWithinDF <- .qcProcessCapabilityTableWithin(options, dataset, ready, container, measurements, stages, returnDataframe = TRUE)
          if (identical(stages, "")) {
            tables[[1]] <- list(potentialWithinDF, overallCapDF, performanceDF, processSummaryDF)
            tableTitles <- list(list("Process capability (within)", "Process performance (total)", "Non-conformance statistics", "Process summary"))
            tableSize <- 6
          } else {
            tables[[1]] <- list(potentialWithinDF, overallCapDF)
            tables[[2]] <- processSummaryDF
            tables[[3]] <- performanceDF
            tableTitles <- list(list("Process capability (within)", "Process performance (total)"), "Process summary", "Non-conformance statistics")
            tableSize <- 5
          }
        } else { # leave out within tables
          if (identical(stages, "")) {
            tables[[1]] <- list(overallCapDF, performanceDF, processSummaryDF)
            tableTitles <- list(list("Process performance (total)", "Non-conformance statistics", "Process summary"))
            tableSize <- 6
          } else {
            tables[[1]] <- list(overallCapDF)
            tables[[2]] <- processSummaryDF
            tables[[3]] <- performanceDF
            tableTitles <- list(list("Process performance (total)"), "Process summary", "Non-conformance statistics")
            tableSize <- 5
          }
        }

      } else if ((identical(stages, "") || .qcNumberOfStages(dataset[[stages]]) == 1) &&
                 !is.null(fitError <- .qcNonNormalFitError(options, dataset, measurements, stages))) {
        plots[[plotIndexCounter]] <- .qcReportErrorPanel(gettext("Process capability tables"), fitError)
      } else {
        processSummaryDF <- .qcProcessCapabilityTableNonNormal(options, dataset, ready, container, measurements, stages, returnSummaryDF = TRUE)
        overallCapDF <- .qcProcessCapabilityTableNonNormal(options, dataset, ready, container, measurements, stages, returnCapabilityDF = TRUE)
        performanceDF <- .qcProcessCapabilityTableNonNormal(options, dataset, ready, container, measurements, stages, returnPerformanceDF = TRUE)
        tableSize <- 6
        if (identical(stages, "")) {
          tables[[1]] <- list(overallCapDF, performanceDF, processSummaryDF)
          tableTitles <- list(list("Process performance (total)", "Non-conformance statistics", "Process summary"))
        } else {
          tables[[1]] <- overallCapDF
          tables[[2]] <- processSummaryDF
          tables[[3]] <- performanceDF
          tableTitles <- list("Process performance (total)", "Process summary", "Non-conformance statistics")
          fitError <- .qcNonNormalFitError(options, dataset, measurements, stages)
          if (!is.null(fitError)) {
            plots[[plotIndexCounter]] <- .qcReportErrorPanel(gettext("Some process capability estimates are unavailable"), fitError)
            plotIndexCounter <- plotIndexCounter + 1
          }
        }
      }
    }
    reportPlotObject <- .qcReport(text = text, plots = plots, tables = tables, textMaxRows = 8, tableTitles = tableTitles,
                                  reportTitle = title, tableSize = tableSize)
    reportElements <- length(plots) + length(tables) + !is.null(text) + sum(!vapply(plots, ggplot2::is.ggplot, logical(1)))
    reportPlot$height <- max(plotHeight, ceiling(reportElements / 2) * 500)
    reportPlot$plotObject <- reportPlotObject
  } else {
    # X-bar and R Chart OR ImR OR X-bar and mR Chart
    if((options[["controlChartType"]] == "xBarR" | options[["controlChartType"]] == "xBarMR"  | options[["controlChartType"]] == "xBarS") &&
       options[["controlChart"]]) {
      secondPlotType <- switch(options[["controlChartType"]],
                               "xBarR" = "R",
                               "xBarS" = "s",
                               "xBarMR" = "MMR")
      sdType <- switch(options[["controlChartType"]],
                       "xBarR" = "r",
                       "xBarS" = "s",
                       "xBarMR" = "r")
      secondPlotTitle <- switch(options[["controlChartType"]],
                                "xBarR" = "R",
                                "xBarS" = "s",
                                "xBarMR" = "mR")
      # first chart is always xBar-chart, second is either R-, mR-, or s-chart
      jaspResults[["xBar"]] <- createJaspContainer(gettextf("X-bar & %s control chart", secondPlotTitle))
      jaspResults[["xBar"]]$dependOn(c(
        "subgroups", "controlChartType", "report", "controlChartSdUnbiasingConstant",
        "controlChart", "controlLimitsNumberOfSigmas",
        .qcDataOptionNames(), .getDependenciesControlChartRules()
      ))
      jaspResults[["xBar"]]$position <- 1


      if (ready && is.null(jaspResults[["xBar"]][["plot"]])) {
        jaspResults[["xBar"]][["plot"]] <- createJaspPlot(title = gettextf("X-bar & %s control chart", secondPlotTitle),
                                                          width = 1200, height = 500)
        jaspResults[["xBar"]][["plot"]]$info <- switch(secondPlotTitle,
          "R"  = gettext("Charts the process average (X-bar) and process range (R = maximum - minimum) over time."),
          "s"  = gettext("Charts the process average (X-bar) and standard deviation (s) over time."),
          "mR" = gettext("Charts the process average (X-bar) and the moving range (mR) of two consecutive subgroup means over time.")
        )
        # Error conditions
        if (secondPlotType == "R" && length(measurements) > 50) { # if the subgroup size is above 50, the R package cannot calculate R charts.
          jaspResults[["xBar"]][["plot"]]$setError(gettext("Subgroup size is >50, R chart calculation is not possible. Use S-chart instead."))
          return()
        } else if(length(measurements) < 2) {
          jaspResults[["xBar"]][["plot"]]$setError(gettext("Subgroup size is 1, calculation of selected control chart not possible. Use x-mR chart."))
          return()
        }
        columnsToPass <- c(measurements, stages)
        columnsToPass <- columnsToPass[columnsToPass != ""]
        fixedSubgroupSize <- if (options[["subgroupSizeUnequal"]] == "fixedSubgroupSize") options[["fixedSubgroupSizeValue"]] else ""
        unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
        # Create the rule list for the out-of-control signals
        ruleList1 <- .getRuleListSubgroupCharts(options, type = "xBar")
        ruleList2 <- .getRuleListSubgroupCharts(options, type = secondPlotType)
        xBarChart <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = "xBar", xBarSdType = sdType,
                                   nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], stages = stages,
                                   xAxisLabels = axisLabels, tableLabels = axisLabels, fixedSubgroupSize = fixedSubgroupSize,
                                   unbiasingConstantUsed = unbiasingConstantUsed, ruleList = ruleList1)
        secondPlot <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = secondPlotType,
                                    nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], xAxisLabels = axisLabels,
                                    tableLabels = axisLabels, stages = stages, movingRangeLength = options[["xBarMovingRangeLength"]],
                                    fixedSubgroupSize = fixedSubgroupSize, unbiasingConstantUsed = unbiasingConstantUsed, ruleList = ruleList2)
        .qcCapabilityControlChartPlot(jaspResults[["xBar"]], upperChart = xBarChart, lowerChart = secondPlot, plotNotes = plotNotes)
        jaspResults[["xBar"]][["tableXBar"]] <- xBarChart$table
        jaspResults[["xBar"]][["tableSecondPlot"]] <- secondPlot$table
      }
    } else if (options[["controlChartType"]] == "xmr" && options[["controlChart"]]) {
      jaspResults[["xmr"]] <- createJaspContainer(gettext("X-mR control chart"))
      jaspResults[["xmr"]]$dependOn(c(
        "subgroups", "controlChartType", "report", "controlChart",
        "controlLimitsNumberOfSigmas",
        .qcDataOptionNames(), .getDependenciesControlChartRules()
      ))

      jaspResults[["xmr"]]$position <- 1
      if (ready && is.null(jaspResults[["xmr"]][["plot"]])) {
        jaspResults[["xmr"]][["plot"]] <- createJaspPlot(title =  gettext("X-mR control chart"), width = 1200, height = 500)
        jaspResults[["xmr"]][["plot"]]$info <- gettext("Charts the individual measurement and the moving range (mR) of consecutive measurements over time. Moving range length sets the number of measurements per moving range (2 by default); the limits of both charts use the standard deviation estimated from these moving ranges. Display specification limits adds the specification limits to the individuals chart.")
        xmrCharts <- .qcCapabilityXmrCharts(options, dataset, measurements, stages)
        individualChart <- xmrCharts[["individualChart"]]
        mrChart <- xmrCharts[["mrChart"]]
        .qcCapabilityControlChartPlot(jaspResults[["xmr"]], upperChart = individualChart, lowerChart = mrChart, plotNotes = plotNotes)
        jaspResults[["xmr"]][["tableIndividual"]] <- individualChart$table
        jaspResults[["xmr"]][["tableMR"]] <- mrChart$table
      }
    }

    # Distribution plot - moved jaspResults ref here to avoid big files
    .qcDistributionPlot(options, dataset, ready, jaspResults, measurements, stages)

    # Probability plots section
    .qcProbabilityPlotContainer(options, dataset, ready, jaspResults, measurements, stages)

    # Perform capability analysis
    .qcCapabilityAnalysis(options, dataset, ready, jaspResults, measurements, stages)
  }
}

# The individuals and moving range chart of the X-mR control chart, used by the control chart output and the report
.qcCapabilityXmrCharts <- function(options, dataset, measurements, stages) {
  columnsToPass <- c(measurements, stages)
  columnsToPass <- columnsToPass[columnsToPass != ""]
  if (options[["xmrChartSpecificationLimits"]]) {
    specificationLimitsControlChart <- c(if (options[["lowerSpecificationLimit"]]) options[["lowerSpecificationLimitValue"]] else NA,
                                         if (options[["target"]]) options[["targetValue"]] else NA,
                                         if (options[["upperSpecificationLimit"]]) options[["upperSpecificationLimitValue"]] else NA)
  } else {
    specificationLimitsControlChart <- NA
  }
  ruleList1 <- .getRuleListIndividualCharts(options, type = "I")
  ruleList2 <- .getRuleListIndividualCharts(options, type = "MR")
  # the axis labels are chart positions, the same numbers as in the test results tables
  individualChart <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = "I",
                                               nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], stages = stages,
                                               xAxisLabels = seq_along(unlist(dataset[measurements])), labelsInDataOrder = FALSE,
                                               specificationLimits = specificationLimitsControlChart,
                                               movingRangeLength = options[["xmrChartMovingRangeLength"]], ruleList = ruleList1)
  mrChart <- .qcCapabilityControlChart(dataset = dataset[columnsToPass], plotType = "MR",
                                       nSigmasControlLimits = options[["controlLimitsNumberOfSigmas"]], stages = stages,
                                       xAxisLabels = seq_along(unlist(dataset[measurements])), labelsInDataOrder = FALSE,
                                       movingRangeLength = options[["xmrChartMovingRangeLength"]], ruleList = ruleList2)
  return(list(individualChart = individualChart, mrChart = mrChart))
}

# Keep a missing moving range local to its chart. On a report, the chart becomes an error panel; elsewhere,
# .qcCapabilityControlChartPlot() leaves it out and notes the error.
.qcCapabilityControlChart <- function(plotType, ...) {
  tryCatch(.controlChart(plotType = plotType, ...), qcDataError = function(error) {
    # only the moving range based charts can fail this way
    chartTitle <- switch(plotType, "I" = gettext("Individual value"), "MR" = , "MMR" = gettext("Moving range"), "")
    list(plotObject = .qcReportErrorPanel(chartTitle, conditionMessage(error)), table = NULL,
         chartTitle = chartTitle, errorMessage = conditionMessage(error))
  })
}

# Messages for stages whose non-normal distribution cannot be fitted, or NULL if all stages can be fitted
.qcNonNormalFitError <- function(options, dataset, measurements, stages) {
  if (identical(stages, "")) {
    dataset[["stage"]] <- 1
    stages <- "stage"
  }
  fixArg <- .buildFixArg(options[["nonNormalDistribution"]], options)
  messages <- character()
  for (i in seq_len(.qcNumberOfStages(dataset[[stages]]))) {
    stageData <- as.vector(na.omit(unlist(dataset[.qcStageRows(dataset[[stages]], i), measurements])))
    fit <- try(.distributionParameters(data = stageData, distribution = options[["nonNormalDistribution"]], fix.arg = fixArg),
               silent = TRUE)
    if (jaspBase::isTryError(fit)) {
      message <- conditionMessage(attr(fit, "condition"))
      if (.qcNumberOfStages(dataset[[stages]]) > 1)
        message <- gettextf("Stage %1$s: %2$s", .qcStageValue(dataset[[stages]], i), message)
      messages <- c(messages, message)
    }
  }
  if (length(messages)) return(paste(messages, collapse = " "))
  return(NULL)
}

# Upper and lower chart of the control chart plot (outside the report). A failed chart is left out and its error is
# noted below the plot; if both failed, the plot shows the error.
.qcCapabilityControlChartPlot <- function(container, upperChart, lowerChart, plotNotes) {
  charts <- list(upperChart, lowerChart)
  failed <- vapply(charts, function(chart) !is.null(chart[["errorMessage"]]), logical(1))
  notes  <- if (identical(plotNotes, "")) character(0) else sub("<br>$", "", plotNotes)
  notes  <- c(notes, .controlChartEmptyStagesNote(unique(unlist(lapply(charts, function(chart) chart[["controlChartData"]][["emptyStages"]])))))

  if (all(failed)) {
    container[["plot"]]$setError(paste(unique(vapply(charts, `[[`, character(1), "errorMessage")), collapse = " "))
  } else if (any(failed)) {
    container[["plot"]]$plotObject <- charts[[which(!failed)]][["plotObject"]]
    failedChart <- charts[[which(failed)]]
    notes <- c(notes, gettextf("%1$s chart not shown. %2$s", failedChart[["chartTitle"]], failedChart[["errorMessage"]]))
  } else {
    container[["plot"]]$plotObject <- jaspGraphs::ggMatrixPlot(plotList = list(lowerChart$plotObject, upperChart$plotObject),
                                                               layout = matrix(2:1, 2), removeXYlabels = "x",
                                                               shareX = TRUE, shareY = FALSE)
  }

  if (length(notes) > 0)
    container[["plotNote"]] <- createJaspHtml(paste0("<i>Note.</i> ", paste(notes, collapse = "<br>")))
}

# Capability tables already represent an unavailable within SD as missing. Keep the
# overall estimates available; the process summary explains the missing within SD.
.qcCapabilityMovingRangeSd <- function(dataset, k) {
  tryCatch(.movingRangeSigma(dataset, k)[["sigma"]], qcDataError = function(error) NA_real_)
}

# Degrees of freedom of the within-subgroup std. dev. for the Cp and Cpk confidence intervals, by estimation method.
# Subgroups with fewer than 2 observations do not contribute.
#   pooled:       sum(n_i - 1)
#   R-bar:        0.9 * sum(n_i - 1)        (= 0.9 * m * (nBar - 1) with m subgroups of mean size nBar)
#   S-bar:        f(nBar) * sum(n_i - 1)
#   moving range: number of complete moving ranges (= N - w + 1 without missing values)
# Returns NA if there are no degrees of freedom.
.qcCapabilityWithinSdDf <- function(dataset, sdType = c("pooled", "r", "s", "movingRange"), movingRangeLength = 2) {
  sdType <- match.arg(sdType)
  if (sdType == "movingRange") {
    x          <- unlist(dataset, use.names = FALSE)
    windowEnds <- if (length(x) >= movingRangeLength) seq.int(movingRangeLength, length(x)) else integer(0)
    df         <- sum(vapply(windowEnds, function(end) !anyNA(x[(end - movingRangeLength + 1):end]), logical(1)))
  } else {
    subgroupSizes <- rowSums(!is.na(as.matrix(dataset)))
    subgroupSizes <- subgroupSizes[subgroupSizes >= 2]
    df <- sum(subgroupSizes - 1)
    if (sdType == "r")
      df <- 0.9 * df
    else if (sdType == "s" && df > 0)
      df <- .qcSBarDfFactor(mean(subgroupSizes)) * df
  }
  if (df > 0) df else NA_real_
}

# Factor f(n) for the degrees of freedom of the S-bar estimate; a non-integer mean subgroup size uses the factor of the
# next smaller integer size (the smaller, more conservative factor).
.qcSBarDfFactor <- function(subgroupSize) {
  sizes   <- c(2,    3,    4,    5,    6,    8,    10,   18,   65)
  factors <- c(0.88, 0.92, 0.94, 0.95, 0.96, 0.97, 0.98, 0.99, 1)
  factors[findInterval(floor(subgroupSize), sizes)]
}

# Functions for capability analysis section ####

## Containers ####


.qcCapabilityAnalysis <- function(options, dataset, ready, jaspResults, measurements, stages) {
  container <- createJaspContainer(gettext("Capability study"))
  container$dependOn(c(
    "capabilityStudyType", "processCapabilityPlot", "processCapabilityTable",
    "processCapabilityTableZ", "processCapabilityTableZBench",
    "manualSubgroupSize", "report", "controlChartSdUnbiasingConstant",
    "lowerSpecificationLimitBoundary", "upperSpecificationLimitBoundary",
    "controlChartSdEstimationMethodGroupSizeLargerThanOne", "controlChartSdEstimationMethodGroupSizeEqualOne",
    "controlChartSdEstimationMethodMeanMovingRangeLength",
    .qcDataOptionNames()
  ))

  container$position <- 4
  jaspResults[["capabilityAnalysis"]] <- container

  if (!ready)
    return()

  if (sum(options[["upperSpecificationLimit"]], options[["lowerSpecificationLimit"]], options[["target"]]) >= 2) {
    if (options[["lowerSpecificationLimit"]]) {
      if (options[["upperSpecificationLimit"]] && options[["upperSpecificationLimitValue"]] < options[["lowerSpecificationLimitValue"]]){
        p <- createJaspPlot(title = gettext("Process capability study"), width = 400, height = 400)
        p$setError(gettext("Lower specification limit must be smaller than upper specification limit."))
        container[["p"]] <- p
        return()
      }
    }
    if (options[["target"]]) {
      if ((options[["upperSpecificationLimit"]] && options[["upperSpecificationLimitValue"]] < options[["targetValue"]]) ||
          (options[["lowerSpecificationLimit"]] && options[["lowerSpecificationLimitValue"]] > options[["targetValue"]])) {
        p <- createJaspPlot(title = gettext("Process capability study"), width = 400, height = 400)
        p$setError(gettext("Target outside of specification limits."))
        container[["p"]] <- p
        return()
      }
    }
  }

  ready <- (length(measurements) > 0)

  # the logistic distribution is defined for negative values
  if (options[["capabilityStudyType"]] == "nonNormalCapabilityAnalysis" && ready &&
      options[["nonNormalDistribution"]] != "logistic" && any(na.omit(unlist(dataset[measurements])) < 0)) {
    p <- createJaspPlot(title = gettext("Process capability study"), width = 400, height = 400)
    p$setError(gettext("Dataset contains negative numbers. Not compatible with the selected distribution."))
    container[["p"]] <- p
    return()
  }

  if (options[["capabilityStudyType"]] == "normalCapabilityAnalysis") {
    normalContainer <- createJaspContainer(gettext("Process capability"))
    normalContainer$position <- 1
    container[["normalCapabilityAnalysis"]] <- normalContainer
    .qcProcessSummaryTable(options, dataset, ready, normalContainer, measurements, stages)
    if (options[["processCapabilityPlot"]])
      .qcProcessCapabilityPlot(options, dataset, ready, normalContainer, measurements, stages, "normal")
    if (options[["processCapabilityTable"]]) {
      if (.qcWithinProcessValid(options))
        .qcProcessCapabilityTableWithin(options, dataset, ready, normalContainer, measurements, stages)

      .qcProcessCapabilityTableOverall(options, dataset, ready, normalContainer, measurements, stages)
    }
  }

  if (options[["capabilityStudyType"]] == "nonNormalCapabilityAnalysis") {
    nonNormalContainer <- createJaspContainer(gettext("Process capability (non-normal capability analysis)"))
    nonNormalContainer$position <- 2
    container[["nonNormalCapabilityAnalysis"]] <- nonNormalContainer
    if (options[["processCapabilityPlot"]])
      .qcProcessCapabilityPlot(options, dataset, ready, nonNormalContainer, measurements, stages, options[["nonNormalDistribution"]])
    if (options[["processCapabilityTable"]])
      .qcProcessCapabilityTableNonNormal(options, dataset, ready, nonNormalContainer, measurements, stages)
  }
}

## Output ####

.qcDataTransformations <- function(jaspResults, dataset, measurements, options) {
  # this function transforms `dataset`, lower and upper specification limits, and target (in the options list)
  # transformed `dataset` and `options` are returned in a list
  # as a side product, this function generates output that shows to the user how was the data transformed

  # if no transform, don't show anything and return unchanged inputs
  if (options[["dataTransformation"]] == "none") return(list(dataset=dataset, transformedSpecs=list()))

  # create the main output (fill later)
  dataTransformationContainer <- jaspResults[["dataTransformationContainer"]] %setOrRetrieve%
    createJaspContainer(
      title = gettext("Data transformation"),
      dependencies = .qcDataOptionNames(),
      position=0
    )

  # return state if available
  if (!is.null(jaspResults[["dataTransformationState"]])) return(jaspResults[["dataTransformationState"]]$object)

  # Box-Cox is only defined for x + shift > 0; stop instead of silently dropping the other values
  if (options[["dataTransformation"]] %in% c("boxCox", "boxCoxAuto")) {
    shift <- options[["dataTransformationShift"]]
    nOutside <- sum(unlist(dataset[measurements]) + shift <= 0, na.rm = TRUE)
    if (nOutside > 0)
      .quitAnalysis(sprintf(ngettext(nOutside,
        "The Box-Cox transformation requires measurement + shift > 0, but %1$i measurement is smaller than or equal to -shift (%2$s). Increase the shift or use the Yeo-Johnson or Johnson transformation.",
        "The Box-Cox transformation requires measurement + shift > 0, but %1$i measurements are smaller than or equal to -shift (%2$s). Increase the shift or use the Yeo-Johnson or Johnson transformation."),
        nOutside, format(-shift)))
  }

  # transform data and return parameters of the transform
  result <- try(.qcTransformData(dataset = dataset, measurements = measurements, options = options))

  if (isTryError(result)) {
    message <- gettextf("Data could not be transformed: %1$s", .extractErrorMessage(result))
    .quitAnalysis(message)
  }

  # retrieve data and parameters
  dataset <- result[["dataset"]]
  parameters <- result[["parameters"]]

  errors <- .hasErrors(
    dataset, type = c('infinity', 'variance'),
    all.target = measurements)

  if (!isFALSE(errors)) {
    message <- gettext("The data after transformations appears to be invalid. This could be caused by unsuitable data transformation (transformation type or extreme parameter used to transform the data).")
    .quitAnalysis(message)
  }

  # transform lower and upper spec limits, target
  transformedSpecs <- try(.qcTransformSpecs(options = options, parameters = parameters), silent=TRUE)

  if(isTryError(transformedSpecs)) {
    message <- gettextf("Specification limits could not be transformed: %1$s", .extractErrorMessage(transformedSpecs))
    .quitAnalysis(message)
  }

  .qcFillTransformOutput(dataTransformationContainer, options=options, parameters=parameters)

  output <- list(dataset=dataset, transformedSpecs=transformedSpecs)

  # the axis labels decide which trailing rows without measurements are kept (.qcRemoveTrailingEmptyRows)
  jaspResults[["dataTransformationState"]] <- createJaspState(object = output, dependencies = c(.qcDataOptionNames(), "axisLabels"))

  return(output)
}

.qcProcessSummaryTable <- function(options, dataset, ready, container, measurements, stages, returnDataframe = FALSE) {
  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  table <- createJaspTable(title = gettext("Process summary"))
  table$info <- .infoProcessSummary()
  footnotes <- c()
  table$position <- 1
  if (nStages > 1) {
    table$addColumnInfo(name = "stage", title = gettext("Stage"), type = "string")
    table$transpose <- TRUE
  }
  if (options[["lowerSpecificationLimit"]]) {
    lslTitle <- if (options[["lowerSpecificationLimitBoundary"]]) gettext("LB") else gettext("LSL")
    table$addColumnInfo(name = "lsl", type = "number", title = lslTitle)
  }
  if (options[["target"]])
    table$addColumnInfo(name = "target", type = "number", title = gettext("Target"))
  if (options[["upperSpecificationLimit"]]) {
    uslTitle <- if (options[["upperSpecificationLimitBoundary"]]) gettext("UB") else gettext("USL")
    table$addColumnInfo(name = "usl", type = "number", title = uslTitle)
  }
  table$addColumnInfo(name = "n", type = "integer", title = gettext("Sample size"))
  table$addColumnInfo(name = "mean", type = "number", title = gettext("Mean"))
  table$addColumnInfo(name = "sd", type = "number", title = gettext("Std. dev. (total)"))
  if (.qcWithinProcessValid(options))
    table$addColumnInfo(name = "sdw", type = "number", title = gettext("Std. dev. (within)"))
  table$showSpecifiedColumnsOnly <- TRUE

  if (!ready)
    return()

  tableColNames <- c("lsl", "target", "usl", "mean", "n", "sd", "sdw")
  if (nStages > 1) {
    tableColNames <- c("stage", tableColNames)
    footnotes <- paste0(footnotes, gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL). "))
  }
  tableDf <- data.frame(matrix(ncol = length(tableColNames), nrow = 0))
  colnames(tableDf) <- tableColNames
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]

    ## ----- Std. dev. calculation ----------
    if (options[["historicalStdDev"]]) {
      sdw <- options[["historicalStdDevValue"]]
    } else {
      if (length(measurements) < 2) {
        k <- options[["controlChartSdEstimationMethodMeanMovingRangeLength"]]
        sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .qcCapabilityMovingRangeSd(dataCurrentStage[measurements], k)
      } else {
        sdType <- switch(options[["controlChartSdEstimationMethodGroupSizeLargerThanOne"]], rBar = "r", sBar = "s", pooled = "pooled")
        unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
        sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .sdXbar(dataCurrentStage[measurements], type = sdType, unbiasingConstantUsed = unbiasingConstantUsed)
      }
      if (is.na(sdw))
        footnotes <- paste0(footnotes, gettext("The within std. dev. could not be calculated. "))
    }

    allData <- na.omit(unlist(dataCurrentStage[, measurements]))

    processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)

    processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)

    # the limits as entered: the table format shows them, also small ones (rounding here gave 0 for e.g. 0.0001)
    tableDfCurrentStage <- data.frame(lsl    = options[["lowerSpecificationLimitValue"]],
                                      target = options[["targetValue"]],
                                      usl    = options[["upperSpecificationLimitValue"]],
                                      mean   = processMean,
                                      n      = length(allData),
                                      sd     = sd(allData, na.rm = TRUE),
                                      sdw    = sdw)
    if (i == 1 && nStages > 1)
      baseLineDf <- tableDfCurrentStage
    if (i > 1) {
      changeDf <- tableDfCurrentStage - baseLineDf
      changeDf$stage <- gettextf("Change (%s vs. BL)", stage)
      # Differences in specification limits are not relevant
      changeDf$lsl <- "-"
      changeDf$target <- "-"
      changeDf$usl <- "-"
    }
    if(nStages > 1)
      tableDfCurrentStage$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf <- rbind(tableDf, tableDfCurrentStage)
    if (i > 1)
      tableDf <- rbind(tableDf, changeDf)
  }
  tableList <- as.list(tableDf)
  table$setData(tableList)

  # Add remaining footnotes
  if (options[["historicalStdDev"]])
    footnotes <- paste0(footnotes, gettext("The within std. dev. is based on a historical value. "))
  if (options[["historicalMean"]])
    footnotes <- paste0(footnotes, gettext("The mean is based on a historical value. "))
  if (!is.null(footnotes))
    table$addFootnote(footnotes)

  nDecimals <- .numDecimals

  if (returnDataframe) {
    lslTitle <- if (options[["lowerSpecificationLimitBoundary"]]) gettext("LB") else gettext("LSL")
    uslTitle <- if (options[["upperSpecificationLimitBoundary"]]) gettext("UB") else gettext("USL")
    sourceVector <- c(lslTitle, "Target", uslTitle, "N", "Mean", "SD (total)")
    if (nStages > 1)
      sourceVector <- c("Stage", sourceVector)
    if (.qcWithinProcessValid(options)) {
      sourceVector <- c(sourceVector, "SD (within)")
    }
    tableNRows <- if (nStages > 1) nStages * 2 - 1 else 1
    formattedTableDf <- data.frame(matrix(nrow = tableNRows, ncol = 0))
    if (nStages > 1) {
      formattedStages <- tableList[["stage"]]
      changeNames <- formattedStages[grep("Change", formattedStages)]
      formattedChangeNames <- unlist(sapply(changeNames, function(x) strsplit(unlist(strsplit(x, "\\("))[2], "\\)"))) # removing the word "Change" and the brackets because it makes the table too big in the report
      formattedStages[grep("Change", formattedStages)] <- formattedChangeNames
      formattedTableDf[["stage"]] <- formattedStages
    }
    formattedTableDf[["lsl"]] <- if (options[["lowerSpecificationLimit"]]) tableList[["lsl"]] else rep("*", tableNRows)
    formattedTableDf[["target"]] <- if (options[["target"]]) tableList[["target"]] else rep("*", tableNRows)
    formattedTableDf[["usl"]] <- if (options[["upperSpecificationLimit"]]) tableList[["usl"]] else rep("*", tableNRows)
    formattedTableDf[["n"]] <- tableList[["n"]]
    formattedTableDf[["mean"]] <- round(tableList[["mean"]], nDecimals)
    formattedTableDf[["sd"]] <- round(tableList[["sd"]], nDecimals)
    if (.qcWithinProcessValid(options)) formattedTableDf[["sdw"]] <- round(tableList[["sdw"]], nDecimals)
    colnames(formattedTableDf) <- sourceVector
    return(formattedTableDf)
  }
  container[["processSummaryTable"]] <- table
}

.qcProcessCapabilityPlot <- function(options, dataset, ready, container, measurements, stages,
                                     distribution = c('normal', "weibull", "lognormal", "3ParameterLognormal", "3ParameterWeibull")) {
  # calculating plot dimensions based on number of stages
  if (identical(stages, "")) {
    nStages <- 1
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  # making this explicit in case we want to change it at some point
  nCol <- 1
  nRow <- nStages
  plotWidth <- nCol * 800
  plotHeight <- nRow * 500
  plot <- createJaspPlot(title = gettext("Capability of the process"), width = plotWidth, height = plotHeight)
  plot$info <- gettext("Plots the frequency distribution with the fitted distribution based on the overall (total) process variation and the inherent (within) process variation. It compares the process spread to the customer requirements (the upper and lower specification limits displayed as red vertical lines). The two curved lines indicate how well the selected distribution fits the data. The two distributions are based on the within (red curve) and overall (blue curve) process variation. With the Yeo-Johnson (auto) or Johnson transformation only the overall (blue) curve is shown.")
  plot$dependOn(c("processCapabilityPlotBinNumber", "histogramBinBoundaryDirection", "processCapabilityPlotXAxisModification"))
  plot$position <- 2
  container[["capabilityPlot"]] <- plot

  if (!options[["upperSpecificationLimit"]] && !options[["lowerSpecificationLimit"]]) {
    return()
  }
  if (!ready)
    return()
  if (sum(!is.na(dataset[measurements])) < 1) {
    plot$setError(gettext("No valid measurements detected."))
    return()
  }
  if (sum(!is.na(dataset[measurements])) < 2 && options[["processCapabilityPlotDistributions"]]) {
    plot$setError(gettextf("Need at least 2 measurements to fit distribution. %1$i measurement(s) detected.",
                           sum(!is.na(dataset[measurements]))))
    return()
  }
  if (nStages > 1 && .qcAnyStageWithoutMeasurements(dataset, stages, measurements)) {
    plot$setError(gettext("At least one of the stages contains no valid measurements."))
    return()
  }
  plotList <- try(.qcProcessCapabilityPlots(options, dataset, measurements, stages, distribution))
  if (jaspBase::isTryError(plotList)) {
    plot$setError(plotList[1])
    return()
  }
  plotMat <- matrix(plotList, ncol = nCol, nrow = nRow, byrow = TRUE)
  plot$plotObject <- jaspGraphs::ggMatrixPlot(plotMat)
}

.qcProcessCapabilityPlots <- function(options, dataset, measurements, stages, distribution) {
  plots <- try(.qcProcessCapabilityPlotObject(options, dataset, measurements, stages, distribution), silent = TRUE)
  if (!jaspBase::isTryError(plots))
    return(plots)
  if (identical(stages, "") || .qcNumberOfStages(dataset[[stages]]) <= 1)
    stop(conditionMessage(attr(plots, "condition")), call. = FALSE)

  lapply(seq_len(.qcNumberOfStages(dataset[[stages]])), function(i) {
    stage <- .qcStageValue(dataset[[stages]], i)
    stageData <- dataset[.qcStageRows(dataset[[stages]], i), , drop = FALSE]
    stagePlot <- try(.qcProcessCapabilityPlotObject(options, stageData, measurements, stages, distribution), silent = TRUE)
    if (jaspBase::isTryError(stagePlot))
      .qcReportErrorPanel(as.character(stage), conditionMessage(attr(stagePlot, "condition")))
    else
      stagePlot[[1]] + ggplot2::ggtitle(as.character(stage))
  })
}


.buildFixArg <- function(distribution, options) {

  fix.arg <- list()


  # SHAPE
  if (distribution %in% c("weibull", "3ParameterWeibull", "gamma")) {
    if (options[["historicalShape"]]) {
      fix.arg[["shape"]] <- options[["historicalShapeValue"]]
    }
  }

  # LOGLOGISTIC SPECIAL CASE
  if (distribution == "loglogistic") {

    # GUI scale → shape
    if (options[["historicalScale"]]) {
      fix.arg[["shape"]] <- 1/options[["historicalScaleValue"]] # to match the parameters of other software
    }

    # GUI location → scale
    if (options[["historicalLocation"]]) {
      fix.arg[["scale"]] <- options[["historicalLocationValue"]] # to match the parameters of other software
    }
  }

  # SCALE / RATE (standard cases)
  if (distribution %in% c("weibull", "3ParameterWeibull", "logistic")) {
    if (options[["historicalScale"]]) {
      fix.arg[["scale"]] <- options[["historicalScaleValue"]]
    }
  }

  if (distribution %in% c("gamma", "exponential")) {
    if (options[["historicalScale"]]) {
      fix.arg[["rate"]] <- 1 / options[["historicalScaleValue"]] # transformed scale to rate
    }
  }

  # LOCATION
  if (distribution == "logistic") {
    if (options[["historicalLocation"]]) {
      fix.arg[["location"]] <- options[["historicalLocationValue"]]
    }
  }

  # LOGNORMAL PARAMETERS
  if (distribution %in% c("lognormal", "3ParameterLognormal")) {

    if (options[["historicalLogMean"]]) {
      fix.arg[["meanlog"]] <- options[["historicalLogMeanValue"]]
    }

    if (options[["historicalLogStdDev"]]) {
      fix.arg[["sdlog"]] <- options[["historicalLogStdDevValue"]]
    }
  }

  # THRESHOLD
  if (distribution == "3ParameterLognormal") {
    if (options[["historicalThreshold"]]) {
      fix.arg[["threshold"]] <- options[["historicalThresholdValue"]]
    }
  }

  if (distribution == "3ParameterWeibull") {
    if (options[["historicalThreshold"]]) {
      fix.arg[["thres"]] <- options[["historicalThresholdValue"]]
    }
  }

  fix.arg <- if (length(fix.arg) == 0) NULL else fix.arg
  return(fix.arg)
}

# Two formatters are needed because axis label mode changes based on compression/thinning:
#
# .qcFormatCapabilityAxisLabels (below): strips trailing zeros (e.g. 1.50 -> 1.5). Used
#   on the plain uncompressed axis where every break gets a label -- trailing zeros add
#   visual clutter without aiding readability. It shows at least the set decimals, more when
#   the step between the breaks needs them (small units: 0.0001 used to read 0).
#
# .qcCapabilityAxisLabelDecimals: computes the minimum decimal places needed so that
#   adjacent tick values remain distinguishable given their step size. The cap (against tiny
#   gaps between a limit and a break) is relative to the size of the values, so that the
#   labels of small values keep 3 significant digits.
#
# .qcFormatCapabilityAxisLabelsFixed: always shows exactly `decimals` places, no stripping.
#   Used in thin/compressed mode where only a sparse subset of breaks gets labels. Consistent
#   precision is required so that e.g. 1.500 and 1.505 don't both render as "1.5", and so
#   all visible labels share the same visual weight.
.qcFormatCapabilityAxisLabels <- function(x) {
  decimals <- max(.numDecimals, .qcCapabilityAxisLabelDecimals(x))
  formatC(round(x, decimals) + 0, format = "f", digits = decimals, drop0trailing = TRUE)
}

.qcCapabilityAxisLabelDecimals <- function(breaks) {
  if (length(breaks) < 2)
    return(.numDecimals)

  step <- min(diff(sort(unique(breaks))))
  if (!is.finite(step) || step <= 0)
    return(.numDecimals)

  decimals <- ceiling(pmax(0, -log10(step) - 1e-8))
  largest <- max(abs(breaks))
  significantDecimals <- if (largest > 0) 2 - floor(log10(largest)) else 0 # 3 significant digits of the largest value
  min(decimals, max(.numDecimals, significantDecimals) + 2)
}

.qcFormatCapabilityAxisLabelsFixed <- function(x, decimals) {
  formatC(round(x, decimals), format = "f", digits = decimals)
}

.qcThinCapabilityAxisLabels <- function(breaks, labels, limits, panelWidthPx = 560, charWidthPx = 8.5, paddingPx = 16) {
  if (length(breaks) <= 2 || diff(limits) <= 0)
    return(labels)

  positions <- (breaks - limits[1]) / diff(limits) * panelWidthPx
  widths <- pmax(nchar(labels), 1) * charWidthPx + paddingPx

  chooseEvenIndices <- function(nLabels, nBreaks) {
    if (nLabels >= nBreaks)
      return(seq_len(nBreaks))
    if (nLabels <= 1)
      return(round((nBreaks + 1) / 2))

    stride <- nBreaks / nLabels
    candidateOffsets <- seq_len(max(1, ceiling(stride)))
    candidateIndices <- lapply(candidateOffsets, function(offset) {
      indices <- unique(round(offset + (0:(nLabels - 1)) * stride))
      indices <- indices[indices >= 1 & indices <= nBreaks]
      if (length(indices) == nLabels) indices else NULL
    })
    candidateIndices <- Filter(Negate(is.null), candidateIndices)

    if (length(candidateIndices) == 0)
      return(unique(round(seq(1, nBreaks, length.out = nLabels + 2)[-c(1, nLabels + 2)])))

    candidateScores <- lapply(candidateIndices, function(indices) {
      diffs <- diff(indices)
      list(
        spread = max(diffs) - min(diffs),
        edgeMargin = min(indices[1] - 1, nBreaks - indices[length(indices)]),
        centerDistance = abs(mean(indices) - (nBreaks + 1) / 2)
      )
    })

    orderVector <- order(
      vapply(candidateScores, `[[`, numeric(1), "spread"),
      -vapply(candidateScores, `[[`, numeric(1), "edgeMargin"),
      vapply(candidateScores, `[[`, numeric(1), "centerDistance")
    )
    candidateIndices[[orderVector[1]]]
  }

  labelsFit <- function(indices) {
    if (length(indices) <= 1)
      return(TRUE)

    gaps <- diff(positions[indices])
    minRequired <- (widths[indices[-length(indices)]] + widths[indices[-1]]) / 2
    all(gaps >= minRequired)
  }

  maxVisibleLabels <- min(length(labels), max(1, floor(panelWidthPx / max(widths))))
  selectedIndices <- round((length(labels) + 1) / 2)
  for (nVisible in seq(maxVisibleLabels, 1, by = -1)) {
    candidateIndices <- chooseEvenIndices(nVisible, length(labels))
    if (labelsFit(candidateIndices)) {
      selectedIndices <- candidateIndices
      break
    }
  }

  output <- rep("", length(labels))
  output[selectedIndices] <- labels[selectedIndices]
  output
}

.qcCapabilityPlotAxisConfig <- function(allData, xLimits, occupiedRange = NULL, compress = FALSE, thinLabels = FALSE) {
  if (!isTRUE(compress)) {
    xBreaks <- jaspGraphs::getPrettyAxisBreaks(c(allData))
    xStep <- diff(xBreaks)[1]
    loExt <- min(xBreaks) - pmax(0, ceiling((min(xBreaks) - min(xLimits)) / xStep) * xStep)
    hiExt <- max(xBreaks) + pmax(0, ceiling((max(xLimits) - max(xBreaks)) / xStep) * xStep)
    nBreaks <- floor((hiExt - loExt) / xStep) + 1
    if (nBreaks < 100)
      xBreaks <- seq(loExt, hiExt, by = xStep)

    xLimits <- range(xLimits, xBreaks)
    xLabels <- if (isTRUE(thinLabels)) {
      decimals <- .qcCapabilityAxisLabelDecimals(xBreaks)
      .qcThinCapabilityAxisLabels(
        xBreaks,
        .qcFormatCapabilityAxisLabelsFixed(xBreaks, decimals),
        xLimits
      )
    } else {
      ggplot2::waiver()
    }

    return(list(
      transform = function(x) x,
      xBreaks = xBreaks,
      xLabels = xLabels,
      xLimits = xLimits,
      breakMarkers = c(),
      curveRange = xLimits,
      hasBreak = FALSE
    ))
  }

  if (is.null(occupiedRange))
    occupiedRange <- range(allData, na.rm = TRUE)

  occupiedRange <- range(occupiedRange, na.rm = TRUE)
  occupiedSpan <- max(diff(occupiedRange), 1e-8)
  dataBreaks <- unique(pretty(allData, n = 5))
  baseStep  <- diff(dataBreaks)
  baseStep  <- if (length(baseStep) > 0) min(baseStep[baseStep > 0], na.rm = TRUE) else NA_real_
  if (!is.finite(baseStep))
    baseStep <- occupiedSpan / 4

  focusPadding <- max(baseStep * 1.5, occupiedSpan * 0.12)
  focusRange <- c(max(xLimits[1], occupiedRange[1] - focusPadding), min(xLimits[2], occupiedRange[2] + focusPadding))
  if (focusRange[1] >= focusRange[2])
    focusRange <- occupiedRange

  focusSpan <- max(diff(focusRange), 1e-8)
  leftGap   <- max(0, focusRange[1] - xLimits[1])
  rightGap  <- max(0, xLimits[2] - focusRange[2])
  compressThreshold <- max(focusSpan * 0.6, baseStep * 3)
  compressedGap     <- max(focusSpan * 0.18, baseStep * 1.5)
  compressLeft      <- isTRUE(compress) && leftGap > compressThreshold
  compressRight     <- isTRUE(compress) && rightGap > compressThreshold
  leftDisplay       <- if (compressLeft) min(leftGap, compressedGap) else leftGap
  rightDisplay      <- if (compressRight) min(rightGap, compressedGap) else rightGap

  # Piecewise linear transform that compresses large empty regions on either side of the
  # data, so the interesting region (data + padding) fills most of the plot width.
  #
  # Motivation: spec limits often extend far beyond the actual data range (e.g. limits
  # 0-200 but measurements all in 95-105). A linear axis wastes most of the space on
  # empty territory, making the histogram and curves nearly invisible.
  #
  # What it does: points inside focusRange are translated (shifted left/right) by however
  # much space was reclaimed from the gaps. Points inside a compressed gap are scaled toward
  # the axis edge by the ratio (leftDisplay / leftGap) or (rightDisplay / rightGap), so the
  # gap shrinks from its original width to a small compressedGap fraction. Break markers
  # ("||" symbols) drawn at the focusRange boundaries signal the discontinuity to the viewer.
  #
  # The same transform is applied to histogram bar positions AND distribution curve x-values
  # (via axisConfig$transform), so both remain aligned in display coordinates.
  transform_x <- function(x) {
    transformed <- x

    if (leftGap > 0) {
      if (compressLeft) {
        transformed[x <= focusRange[1]] <- xLimits[1] + (x[x <= focusRange[1]] - xLimits[1]) * (leftDisplay / leftGap)
      }
      transformed[x > focusRange[1]] <- x[x > focusRange[1]] - leftGap + leftDisplay
    }

    if (rightGap > 0 && compressRight) {
      rightIndex <- x >= focusRange[2]
      transformed[rightIndex] <- focusRange[2] - leftGap + leftDisplay +
        (x[rightIndex] - focusRange[2]) * (rightDisplay / rightGap)
    }

    transformed
  }

  centerBreaks <- unique(pretty(occupiedRange, n = 5))
  centerBreaks <- centerBreaks[centerBreaks >= focusRange[1] & centerBreaks <= focusRange[2]]

  if (compressLeft || compressRight) {
    # Outside the focus region: only the axis boundary (spec limit) gets a tick+label.
    # Intermediate breaks in the gap are omitted — the // marker communicates the scale break.
    shoulderBreaks <- numeric(0)
    if (compressLeft)
      shoulderBreaks <- c(shoulderBreaks, focusRange[1])
    if (compressRight)
      shoulderBreaks <- c(shoulderBreaks, focusRange[2])
    breaksOriginal <- sort(unique(c(xLimits[1], shoulderBreaks, centerBreaks, xLimits[2])))
    breaksOriginal <- breaksOriginal[breaksOriginal >= xLimits[1] & breaksOriginal <= xLimits[2]]

    centerLabelBreaks <- centerBreaks[centerBreaks > focusRange[1] & centerBreaks < focusRange[2]]
    if (length(centerLabelBreaks) < 2)
      centerLabelBreaks <- centerBreaks

    # Thin center labels to however many fit in the focus region display width.
    if (length(centerLabelBreaks) > 0) {
      tmpDecimals   <- .qcCapabilityAxisLabelDecimals(centerLabelBreaks)
      tmpLabels     <- .qcFormatCapabilityAxisLabelsFixed(centerLabelBreaks, tmpDecimals)
      focusDisplay  <- range(transform_x(focusRange))
      thinnedLabels <- .qcThinCapabilityAxisLabels(transform_x(centerLabelBreaks), tmpLabels, focusDisplay)
      centerLabelBreaks <- centerLabelBreaks[thinnedLabels != ""]
    }

    # Always label both axis boundaries; label center breaks in the data region.
    visibleBreaks  <- sort(unique(c(xLimits[1], centerLabelBreaks, xLimits[2])))
    decimals       <- .qcCapabilityAxisLabelDecimals(visibleBreaks)
    xLabels        <- rep("", length(breaksOriginal))
    visibleIndices <- which(breaksOriginal %in% visibleBreaks)
    xLabels[visibleIndices] <- .qcFormatCapabilityAxisLabelsFixed(breaksOriginal[visibleIndices], decimals)
  } else {
    breaksOriginal <- sort(unique(c(
      pretty(c(xLimits[1], focusRange[1]), n = 2),
      centerBreaks,
      pretty(c(focusRange[2], xLimits[2]), n = 2)
    )))
    breaksOriginal <- breaksOriginal[breaksOriginal >= xLimits[1] & breaksOriginal <= xLimits[2]]
    xLabels <- .qcFormatCapabilityAxisLabels(breaksOriginal)
  }

  displayLimits <- range(transform_x(xLimits))
  breakMarkers <- c()
  if (compressLeft)
    breakMarkers <- c(breakMarkers, transform_x(focusRange[1]))
  if (compressRight)
    breakMarkers <- c(breakMarkers, transform_x(focusRange[2]))

  list(
    transform = transform_x,
    xBreaks = transform_x(breaksOriginal),
    xLabels = xLabels,
    xLimits = displayLimits,
    breakMarkers = breakMarkers,
    curveRange = if (compressLeft || compressRight) focusRange else xLimits,
    hasBreak = compressLeft || compressRight
  )
}

# Clips a pre-computed density curve to the visible range and maps its x-coordinates to
# display space using the axis transform.
#
# When compression is active, axisConfig$curveRange == focusRange (the data region only).
# Curve points outside that range are dropped: in the compressed gaps the transform distorts
# distances, so the curve shape would be visually misleading there.
#
# The density values are NOT a statistical refit. The caller evaluates the fitted
# distribution's PDF (e.g. dnorm, dweibull) at 500 evenly-spaced points across the full
# xLimits -- this just produces a smooth curve. This function then filters those points to
# curveRange and applies the axis transform to their x-coordinates so the curve aligns with
# the (possibly compressed) histogram.
.qcCapabilityCurveData <- function(x, density, axisConfig, curveName) {
  visible <- x >= axisConfig$curveRange[1] & x <= axisConfig$curveRange[2]
  data.frame(
    x = axisConfig$transform(x[visible]),
    density = density[visible],
    curve = curveName
  )
}

.qcDensityCurveData <- function(fun, args, xGrid, curve) {
  # Evaluate a density function over an x-grid so the curve survives ggplotly translation
  # (stat_function is re-evaluated over the wrong x-range by plotly and renders flat).
  y <- try(do.call(fun, c(list(xGrid), args)), silent = TRUE)
  if (jaspBase::isTryError(y)) return(NULL)
  data.frame(x = xGrid, y = y, curve = curve)
}

.qcProcessCapabilityPlotObject <- function(options, dataset, measurements, stages, distribution = c('normal', "weibull", "lognormal", "3ParameterLognormal", "3ParameterWeibull")) {
  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  plotList <- list()
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    if (length(measurements) < 2) {
      k <- options[["controlChartSdEstimationMethodMeanMovingRangeLength"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .qcCapabilityMovingRangeSd(dataCurrentStage[measurements], k)
    } else {
      sdType <- switch(options[["controlChartSdEstimationMethodGroupSizeLargerThanOne"]], rBar = "r", sBar = "s", pooled = "pooled")
      unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .sdXbar(dataCurrentStage[measurements], type = sdType, unbiasingConstantUsed = unbiasingConstantUsed)
    }
    allData <- as.vector(na.omit(unlist(dataCurrentStage[, measurements])))
    sdo <- sd(allData, na.rm = TRUE)
    if (!is.finite(sdo) || sdo == 0)
      sdo <- max(diff(range(allData, na.rm = TRUE)) * 0.25, abs(mean(allData, na.rm = TRUE)) * 0.05, 1e-8)

    if (options[["processCapabilityPlotXAxisModification"]] == "none") {
      # --- Unmodified axis path: identical output to pre-feature baseline ---
      xLimits <- c(min(allData) - sdo, max(allData) + sdo)
      if (options[["lowerSpecificationLimit"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["lowerSpecificationLimitValue"]] - 0.5 * sdo)
      if (options[["upperSpecificationLimit"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["upperSpecificationLimitValue"]] + 0.5 * sdo)
      if (options[["target"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["targetValue"]])

      # Addition to consider that if distributions are set historically, they may fall outside the usual limits
      if (distribution == "normal" && options[["historicalMean"]])
        xLimits <- range(xLimits, options[["historicalMeanValue"]] - 1.5 * sdo, options[["historicalMeanValue"]] + 1.5 * sdo)
      if ((distribution == "weibull" || distribution == "3ParameterWeibull") && options[["historicalScale"]])
        xLimits <- range(xLimits, options[["historicalScaleValue"]] - 1.5 * sdo, options[["historicalScaleValue"]] + 1.5 * sdo)
      if ((distribution == "lognormal" || distribution == "3ParameterLognormal") && options[["historicalLogMean"]])
        xLimits <- range(xLimits, exp(options[["historicalLogMeanValue"]]) - 1.5 * sdo,
                         exp(options[["historicalLogMeanValue"]]) + 1.5 * sdo)
      if (distribution == "exponential")
        xLimits <- range(xLimits, 0)
      if (distribution == "gamma" && options[["historicalShape"]] && options[["historicalScale"]])
        xLimits <- range(xLimits, options[["historicalScaleValue"]] * (options[["historicalShapeValue"]] - 1))
      if ((distribution == "logistic" || distribution == "loglogistic") && options[["historicalLocation"]])
        xLimits <- range(xLimits, options[["historicalLocationValue"]])

      xBreaks <- jaspGraphs::getPrettyAxisBreaks(c(allData))
      xStep <- diff(xBreaks)[1]
      loExt <- min(xBreaks) - pmax(0, ceiling((min(xBreaks) - min(xLimits)) / xStep) * xStep)
      hiExt <- max(xBreaks) + pmax(0, ceiling((max(xLimits) - max(xBreaks)) / xStep) * xStep)
      nBreaks <- floor((hiExt - loExt) / xStep) + 1
      if (nBreaks < 100)
        xBreaks <- seq(loExt, hiExt, by = xStep)
      xLimits <- range(xLimits, xBreaks)

      # x-grid for distribution curves drawn via geom_line (plotly-compatible, unlike stat_function)
      xGrid <- seq(xLimits[1], xLimits[2], length.out = 512)

      nBins <- options[["processCapabilityPlotBinNumber"]]
      h <- hist(allData, plot = FALSE, breaks = nBins)
      binWidth <- (h$breaks[2] - h$breaks[1])

      plotData <- data.frame(x = allData)
      p <- ggplot2::ggplot(data = plotData, mapping = ggplot2::aes(x = x)) +
        ggplot2::geom_histogram(ggplot2::aes(y = ..density..), closed = options[["histogramBinBoundaryDirection"]],
                                fill = "grey", col = "black", linewidth = .7, binwidth = binWidth, center = binWidth / 2, na.rm = TRUE) +
        ggplot2::scale_y_continuous(name = gettext("Density")) +
        ggplot2::scale_x_continuous(name = gettext("Measurement"), breaks = xBreaks, limits = xLimits)

      legendColors <- c()
      legendLty <- c()
      legendLabels <- c()

      if (distribution != "normal")
        fix.arg <- .buildFixArg(distribution, options)

      if (options[["processCapabilityPlotDistributions"]]) {
        densDf <- NULL
        if (distribution == "normal") {
          processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)
          # the total curve is valid for every transformation, the within curve only if .qcWithinProcessValid()
          densDf <- .qcDensityCurveData(dnorm, list(mean = processMean, sd = sd(allData)), xGrid, "sdoDist")
          legendColors <- c(legendColors, "dodgerblue")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Normal dist.\n(std. dev. total)"))
          if (.qcWithinProcessValid(options)) {
            densDf <- rbind(densDf, .qcDensityCurveData(dnorm, list(mean = processMean, sd = sdw), xGrid, "sdwDist"))
            legendColors <- c(legendColors, "red")
            legendLty <- c(legendLty, "solid")
            legendLabels <- c(legendLabels, gettext("Normal dist.\n(std. dev. within)"))
          }
        } else if (distribution == "weibull") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          densDf <- .qcDensityCurveData(dweibull, list(shape = shape, scale = scale), xGrid, "weibull")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Weibull dist."))
        } else if (distribution == "lognormal") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          meanlog <- distParameters$beta
          sdlog <- distParameters$theta
          densDf <- .qcDensityCurveData(dlnorm, list(meanlog = meanlog, sdlog = sdlog), xGrid, "lognormal")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, "Lognormal dist.")
        } else if (distribution == "3ParameterLognormal") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          meanlog <- distParameters$beta
          sdlog <- distParameters$theta
          threshold <- distParameters$threshold
          densDf <- .qcDensityCurveData(EnvStats::dlnorm3, list(meanlog = meanlog, sdlog = sdlog, threshold = threshold), xGrid, "lognormal3")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("3-parameter\nlognormal dist."))
        } else if (distribution == "3ParameterWeibull") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          threshold <- distParameters$threshold
          densDf <- .qcDensityCurveData(FAdist::dweibull3, list(shape = shape, scale = scale, thres = threshold), xGrid, "weibull3")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("3-parameter Weibull dist."))
        } else if (distribution == "gamma") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          densDf <- .qcDensityCurveData(dgamma, list(shape = shape, scale = scale), xGrid, "gamma")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Gamma dist."))
        } else if (distribution == "exponential") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          scale <- distParameters$theta
          rate <- 1 / scale
          densDf <- .qcDensityCurveData(dexp, list(rate = rate), xGrid, "exp")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Exponential dist."))
        } else if (distribution == "logistic") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          location <- distParameters$beta
          scale <- distParameters$theta
          densDf <- .qcDensityCurveData(dlogis, list(location = location, scale = scale), xGrid, "logis")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Logistic dist."))
        } else if (distribution == "loglogistic") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          loglocation <- distParameters$beta
          scale <- exp(loglocation)
          shape <- 1 / distParameters$theta
          densDf <- .qcDensityCurveData(flexsurv::dllogis, list(shape = shape, scale = scale), xGrid, "llogis")
          legendColors <- c(legendColors, "red")
          legendLty <- c(legendLty, "solid")
          legendLabels <- c(legendLabels, gettext("Log-logistic dist."))
        }
        if (!is.null(densDf)) {
          densDf$curve <- factor(densDf$curve, levels = unique(densDf$curve))
          p <- p + ggplot2::geom_line(data = densDf,
                                      mapping = ggplot2::aes(x = x, y = y, color = curve, linetype = curve),
                                      linewidth = 1, na.rm = TRUE)
        }
      }

      if (options[["processCapabilityPlotSpecificationLimits"]]) {
        specLimitsDf <- data.frame(matrix(ncol = 5, nrow = 0))
        colnames(specLimitsDf) <- c("label", "xIntercept", "lty", "yPosLabel", "color")
        yPosLabel <- max(ggplot2::layer_scales(p)$y$range$range)
        if (options[["target"]]) {
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = gettextf("Target = %s", .controlChartLabelValue(options[["targetValue"]])),
                                                         xIntercept = options[["targetValue"]], lty = "solid", yPosLabel = yPosLabel,
                                                         color = "darkgreen"))
        }
        if (options[["lowerSpecificationLimit"]]) {
          lslLty <- if (options[["lowerSpecificationLimitBoundary"]]) "solid" else "dotted"
          lslLabel <- if (options[["lowerSpecificationLimitBoundary"]]) gettextf("LB = %s", .controlChartLabelValue(options[["lowerSpecificationLimitValue"]])) else gettextf("LSL = %s", .controlChartLabelValue(options[["lowerSpecificationLimitValue"]]))
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = lslLabel, xIntercept = options[["lowerSpecificationLimitValue"]],
                                                         lty = lslLty, yPosLabel = yPosLabel, color = "darkred"))
        }
        if (options[["upperSpecificationLimit"]]) {
          uslLty <- if (options[["upperSpecificationLimitBoundary"]]) "solid" else "dotted"
          uslLabel <- if (options[["upperSpecificationLimitBoundary"]]) gettextf("UB = %s", .controlChartLabelValue(options[["upperSpecificationLimitValue"]])) else gettextf("USL = %s", .controlChartLabelValue(options[["upperSpecificationLimitValue"]]))
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = uslLabel, xIntercept = options[["upperSpecificationLimitValue"]],
                                                         lty = uslLty, yPosLabel = yPosLabel, color = "darkred"))
        }
        p <- p + ggplot2::geom_vline(data = specLimitsDf,
                                     mapping = ggplot2::aes(xintercept = xIntercept), color = specLimitsDf$color,
                                     linetype = specLimitsDf$lty, linewidth = 1, na.rm = TRUE) +
          ggplot2::geom_label(specLimitsDf, mapping = ggplot2::aes(x = xIntercept, y = yPosLabel, label = label), inherit.aes = FALSE,
                              size = 4.5, na.rm = TRUE)
      }

      if (options[["processCapabilityPlotDistributions"]] || options[["processCapabilityPlotSpecificationLimits"]]) {
        p <- p + ggplot2::scale_color_manual("", values = legendColors, labels = legendLabels) +
          ggplot2::scale_linetype_manual("", values = legendLty, labels = legendLabels)
      }
      if (nStages > 1)
        p <- p + ggplot2::ggtitle(stage) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
      p <- p + jaspGraphs::geom_rangeframe() +
        jaspGraphs::themeJaspRaw() +
        ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(), legend.position = "right")

    } else {
      # --- Modified axis path: compress or thin labels ---
      xLimits <- c(min(allData) - sdo, max(allData) + sdo)
      if (options[["lowerSpecificationLimit"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["lowerSpecificationLimitValue"]])
      if (options[["upperSpecificationLimit"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["upperSpecificationLimitValue"]])
      if (options[["target"]] && options[["processCapabilityPlotSpecificationLimits"]])
        xLimits <- range(xLimits, options[["targetValue"]])

      # Addition to consider that if distributions are set historically, they may fall outside the usual limits
      if (distribution == "normal" && options[["historicalMean"]])
        xLimits <- range(xLimits, options[["historicalMeanValue"]] - 1.5 * sdo, options[["historicalMeanValue"]] + 1.5 * sdo)
      if ((distribution == "weibull" || distribution == "3ParameterWeibull") && options[["historicalScale"]])
        xLimits <- range(xLimits, options[["historicalScaleValue"]] - 1.5 * sdo, options[["historicalScaleValue"]] + 1.5 * sdo)
      if ((distribution == "lognormal" || distribution == "3ParameterLognormal") && options[["historicalLogMean"]])
        xLimits <- range(xLimits, exp(options[["historicalLogMeanValue"]]) - 1.5 * sdo,
                         exp(options[["historicalLogMeanValue"]]) + 1.5 * sdo)
      if (distribution == "exponential")
        xLimits <- range(xLimits, 0)
      if (distribution == "gamma" && options[["historicalShape"]] && options[["historicalScale"]])
        xLimits <- range(xLimits, options[["historicalScaleValue"]] * (options[["historicalShapeValue"]] - 1))
      if ((distribution == "logistic" || distribution == "loglogistic") && options[["historicalLocation"]])
        xLimits <- range(xLimits, options[["historicalLocationValue"]])

      nBins <- options[["processCapabilityPlotBinNumber"]]
      h <- hist(allData, plot = FALSE, breaks = nBins,
                right = !identical(options[["histogramBinBoundaryDirection"]], "left"),
                include.lowest = TRUE)
      occupiedBins <- which(h$counts > 0)
      occupiedRange <- if (length(occupiedBins) > 0) {
        c(h$breaks[min(occupiedBins)], h$breaks[max(occupiedBins) + 1])
      } else {
        range(allData, na.rm = TRUE)
      }
      axisConfig <- .qcCapabilityPlotAxisConfig(
        allData = allData,
        xLimits = xLimits,
        occupiedRange = occupiedRange,
        compress   = options[["processCapabilityPlotXAxisModification"]] == "compress",
        thinLabels = options[["processCapabilityPlotXAxisModification"]] == "thin"
      )
      xTransform <- axisConfig$transform

      histDf <- data.frame(
        xmin = xTransform(h$breaks[-length(h$breaks)]),
        xmax = xTransform(h$breaks[-1]),
        density = h$density
      )
      curveDf <- data.frame()
      legendColors <- c()
      legendLty <- c()
      legendLabels <- c()
      densityX <- seq(xLimits[1], xLimits[2], length.out = 500)

      if (distribution != "normal")
        fix.arg <- .buildFixArg(distribution, options)

      if (options[["processCapabilityPlotDistributions"]]) {
        if (distribution == "normal") {
          processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)
          # the total curve is valid for every transformation, the within curve only if .qcWithinProcessValid()
          curveDf <- rbind(
            curveDf,
            .qcCapabilityCurveData(densityX, dnorm(densityX, mean = processMean, sd = sd(allData)), axisConfig, "sdoDist")
          )
          legendColors <- c(legendColors, sdoDist = "dodgerblue")
          legendLty <- c(legendLty, sdoDist = "solid")
          legendLabels <- c(legendLabels, sdoDist = gettext("Normal dist.\n(std. dev. total)"))
          if (.qcWithinProcessValid(options)) {
            curveDf <- rbind(
              curveDf,
              .qcCapabilityCurveData(densityX, dnorm(densityX, mean = processMean, sd = sdw), axisConfig, "sdwDist")
            )
            legendColors <- c(legendColors, sdwDist = "red")
            legendLty <- c(legendLty, sdwDist = "solid")
            legendLabels <- c(legendLabels, sdwDist = gettext("Normal dist.\n(std. dev. within)"))
          }
        } else if (distribution == "weibull") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, dweibull(densityX, shape = shape, scale = scale), axisConfig, "weibull"))
          legendColors <- c(legendColors, weibull = "red")
          legendLty <- c(legendLty, weibull = "solid")
          legendLabels <- c(legendLabels, weibull = gettext("Weibull dist."))
        } else if (distribution == "lognormal") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          meanlog <- distParameters$beta
          sdlog <- distParameters$theta
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, dlnorm(densityX, meanlog = meanlog, sdlog = sdlog), axisConfig, "lognormal"))
          legendColors <- c(legendColors, lognormal = "red")
          legendLty <- c(legendLty, lognormal = "solid")
          legendLabels <- c(legendLabels, lognormal = gettext("Lognormal dist."))
        } else if (distribution == "3ParameterLognormal") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          meanlog <- distParameters$beta
          sdlog <- distParameters$theta
          threshold <- distParameters$threshold
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, EnvStats::dlnorm3(densityX, meanlog = meanlog, sdlog = sdlog, threshold = threshold), axisConfig, "lognormal3"))
          legendColors <- c(legendColors, lognormal3 = "red")
          legendLty <- c(legendLty, lognormal3 = "solid")
          legendLabels <- c(legendLabels, lognormal3 = gettext("3-parameter\nlognormal dist."))
        } else if (distribution == "3ParameterWeibull") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          threshold <- distParameters$threshold
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, FAdist::dweibull3(densityX, shape = shape, scale = scale, thres = threshold), axisConfig, "weibull3"))
          legendColors <- c(legendColors, weibull3 = "red")
          legendLty <- c(legendLty, weibull3 = "solid")
          legendLabels <- c(legendLabels, weibull3 = gettext("3-parameter Weibull dist."))
        } else if (distribution == "gamma") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          shape <- distParameters$beta
          scale <- distParameters$theta
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, dgamma(densityX, shape = shape, scale = scale), axisConfig, "gamma"))
          legendColors <- c(legendColors, gamma = "red")
          legendLty <- c(legendLty, gamma = "solid")
          legendLabels <- c(legendLabels, gamma = gettext("Gamma dist."))
        } else if (distribution == "exponential") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          scale <- distParameters$theta
          rate <- 1 / scale
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, dexp(densityX, rate = rate), axisConfig, "exp"))
          legendColors <- c(legendColors, exp = "red")
          legendLty <- c(legendLty, exp = "solid")
          legendLabels <- c(legendLabels, exp = gettext("Exponential dist."))
        } else if (distribution == "logistic") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          location <- distParameters$beta
          scale <- distParameters$theta
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, dlogis(densityX, location = location, scale = scale), axisConfig, "logis"))
          legendColors <- c(legendColors, logis = "red")
          legendLty <- c(legendLty, logis = "solid")
          legendLabels <- c(legendLabels, logis = gettext("Logistic dist."))
        } else if (distribution == "loglogistic") {
          distParameters <- .distributionParameters(data = allData, distribution = distribution, fix.arg = fix.arg)
          if (jaspBase::isTryError(distParameters))
            stop(distParameters[1], call. = FALSE)
          loglocation <- distParameters$beta
          scale <- exp(loglocation)
          shape <- 1 / distParameters$theta
          curveDf <- rbind(curveDf,
                           .qcCapabilityCurveData(densityX, flexsurv::dllogis(densityX, shape = shape, scale = scale), axisConfig, "llogis"))
          legendColors <- c(legendColors, llogis = "red")
          legendLty <- c(legendLty, llogis = "solid")
          legendLabels <- c(legendLabels, llogis = gettext("Log-logistic dist."))
        }
      }

      yUpper <- max(c(histDf$density, curveDf$density), na.rm = TRUE)
      if (!is.finite(yUpper) || yUpper <= 0)
        yUpper <- 1

      p <- ggplot2::ggplot() +
        ggplot2::geom_rect(data = histDf,
                           mapping = ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = density),
                           fill = "grey", col = "black", linewidth = .7, na.rm = TRUE)

      if (nrow(curveDf) > 0) {
        p <- p + ggplot2::geom_line(data = curveDf,
                                    mapping = ggplot2::aes(x = x, y = density, color = curve, linetype = curve),
                                    linewidth = 1, na.rm = TRUE)
      }

      p <- p +
        ggplot2::scale_y_continuous(name = gettext("Density"), expand = ggplot2::expansion(mult = c(0, 0.14))) +
        ggplot2::scale_x_continuous(name = gettext("Measurement"), breaks = axisConfig$xBreaks,
                                    labels = axisConfig$xLabels, limits = axisConfig$xLimits)

      if (options[["processCapabilityPlotSpecificationLimits"]]) {
        specLimitsDf <- data.frame(matrix(ncol = 6, nrow = 0))
        colnames(specLimitsDf) <- c("label", "xIntercept", "lty", "yPosLabel", "color", "hjust")
        yPosLabel <- yUpper * 1.03
        if (options[["target"]]) {
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = gettextf("Target = %s", .controlChartLabelValue(options[["targetValue"]])),
                                                         xIntercept = xTransform(options[["targetValue"]]), lty = "solid", yPosLabel = yPosLabel,
                                                         color = "darkgreen", hjust = 0.5))
        }
        if (options[["lowerSpecificationLimit"]]) {
          lslLty <- if (options[["lowerSpecificationLimitBoundary"]]) "solid" else "dotted"
          lslLabel <- if (options[["lowerSpecificationLimitBoundary"]]) gettextf("LB = %s", .controlChartLabelValue(options[["lowerSpecificationLimitValue"]])) else gettextf("LSL = %s", .controlChartLabelValue(options[["lowerSpecificationLimitValue"]]))
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = lslLabel, xIntercept = xTransform(options[["lowerSpecificationLimitValue"]]),
                                                         lty = lslLty, yPosLabel = yPosLabel, color = "darkred", hjust = 0))
        }
        if (options[["upperSpecificationLimit"]]) {
          uslLty <- if (options[["upperSpecificationLimitBoundary"]]) "solid" else "dotted"
          uslLabel <- if (options[["upperSpecificationLimitBoundary"]]) gettextf("UB = %s", .controlChartLabelValue(options[["upperSpecificationLimitValue"]])) else gettextf("USL = %s", .controlChartLabelValue(options[["upperSpecificationLimitValue"]]))
          specLimitsDf <- rbind(specLimitsDf, data.frame(label = uslLabel, xIntercept = xTransform(options[["upperSpecificationLimitValue"]]),
                                                         lty = uslLty, yPosLabel = yPosLabel, color = "darkred", hjust = 1))
        }
        p <- p + ggplot2::geom_vline(data = specLimitsDf,
                                     mapping = ggplot2::aes(xintercept = xIntercept), color = specLimitsDf$color,
                                     linetype = specLimitsDf$lty, linewidth = 1, na.rm = TRUE) +
          ggplot2::geom_label(specLimitsDf, mapping = ggplot2::aes(x = xIntercept, y = yPosLabel, label = label, hjust = hjust), inherit.aes = FALSE,
                              size = 4.5, na.rm = TRUE)
      }

      if (axisConfig$hasBreak) {
        slashHeight <- yUpper * 0.04
        slashDepth <- yUpper * 0.02
        slashWidth <- diff(axisConfig$xLimits) * 0.012
        slashGap <- slashWidth * 0.9
        axisCutDf <- do.call(rbind, lapply(axisConfig$breakMarkers, function(marker) {
          data.frame(
            x = marker - (slashGap + slashWidth) * 1.4,
            xend = marker + (slashGap + slashWidth) * 1.4,
            y = 0,
            yend = 0
          )
        }))
        breakMarkerDf <- do.call(rbind, lapply(axisConfig$breakMarkers, function(marker) {
          data.frame(
            x = c(marker - slashGap - slashWidth / 2, marker + slashGap - slashWidth / 2),
            xend = c(marker - slashGap + slashWidth / 2, marker + slashGap + slashWidth / 2),
            y = c(-slashDepth, -slashDepth),
            yend = c(slashHeight, slashHeight)
          )
        }))
        p <- p +
          ggplot2::geom_segment(data = axisCutDf,
                                mapping = ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                inherit.aes = FALSE, linewidth = 2.2, color = "white") +
          ggplot2::geom_segment(data = breakMarkerDf,
                                mapping = ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                inherit.aes = FALSE, linewidth = 1.1, color = "black")
      }

      if (length(legendColors) > 0) {
        p <- p + ggplot2::scale_color_manual("", values = legendColors, labels = legendLabels, breaks = names(legendLabels)) +
          ggplot2::scale_linetype_manual("", values = legendLty, labels = legendLabels, breaks = names(legendLabels))
      }
      if (nStages > 1)
        p <- p + ggplot2::ggtitle(stage) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
      p <- p + jaspGraphs::geom_rangeframe() +
        ggplot2::coord_cartesian(clip = "off") +
        jaspGraphs::themeJaspRaw() +
        ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
                       legend.position = "right", plot.margin = ggplot2::margin(12, 18, 8, 8))
    }

    plotList[[i]] <- p
  }
  return(plotList)
}

.qcProcessCapabilityTableWithin <- function(options, dataset, ready, container, measurements, stages, returnDataframe = FALSE) {
  if (!options[["lowerSpecificationLimit"]] && !options[["upperSpecificationLimit"]]) {
    table <- createJaspTable(title = gettext("Process capability (within)"))
    table$info <- .infoCapabilityWithin()
    table$addFootnote(gettext("Set at least one specification limit (upper or lower) to start the analysis."))
    container[["capabilityTableWithin"]] <- table
    return()
  }
  if (!ready)
    return()

  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  table <- createJaspTable(title = gettext("Process capability (within)"))
  table$info <- .infoCapabilityWithin()
  sourceVector <- c()
  if (nStages > 1) {
    table$addColumnInfo(name = "stage",      	title = gettext("Stage"),  		type = "string")
    table$transpose <- TRUE
    table$addFootnote(gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
    sourceVector <- c(sourceVector, "Stage")
  }
  tableColNames <- c()
  ciLevel <- options[["processCapabilityTableCiLevel"]]
  ciLevelPercent <- ciLevel * 100

  if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
    table$addColumnInfo(name = "cp", type = "integer", title = gettext("Cp"))
    sourceVector <- c(sourceVector, 'Cp')
    tableColNames <- c(tableColNames, "cp")
    if (options[["processCapabilityTableCi"]] &&
        !(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
      table$addColumnInfo(name = "cplci", title = gettext("Lower"), type = "integer", overtitle = gettextf("%s CI for Cp", paste(ciLevelPercent, "%")))
      table$addColumnInfo(name = "cpuci", title = gettext("Upper"), type = "integer", overtitle = gettextf("%s CI for Cp", paste(ciLevelPercent, "%")))
      tableColNames <- c(tableColNames, "cplci", "cpuci")
      sourceVector <- c(sourceVector, paste0(ciLevelPercent, "% CI Cp"))
    }
  }
  if (options[["lowerSpecificationLimit"]]) {
    table$addColumnInfo(name = "cpl",   type = "integer", title = gettext("CpL"))
    sourceVector <- c(sourceVector, 'CpL')
    tableColNames <- c(tableColNames, "cpl")
  }
  if (options[["upperSpecificationLimit"]]) {
    table$addColumnInfo(name = "cpu",   type = "integer", title = gettext("CpU"))
    sourceVector <- c(sourceVector, 'CpU')
    tableColNames <- c(tableColNames, "cpu")
  }
  table$addColumnInfo(name = "cpk",   type = "integer", title = gettext("Cpk"))
  sourceVector <- c(sourceVector, 'Cpk')
  tableColNames <- c(tableColNames, "cpk")
  if (options[["processCapabilityTableCi"]] &&
      !(options[["upperSpecificationLimitBoundary"]] && options[["lowerSpecificationLimitBoundary"]])) {
    table$addColumnInfo(name = "cpklci", title = gettext("Lower"), type = "integer", overtitle = gettextf("%s CI for Cpk", paste(ciLevelPercent, "%")))
    table$addColumnInfo(name = "cpkuci", title = gettext("Upper"), type = "integer", overtitle = gettextf("%s CI for Cpk", paste(ciLevelPercent, "%")))
    tableColNames <- c(tableColNames, "cpklci", "cpkuci")
    sourceVector <- c(sourceVector, paste0(ciLevelPercent, "% CI Cpk"))
  }

  if (options[["processCapabilityTableZ"]]) {
    table$addColumnInfo(name="zSt", title=gettext("Z (ST)"), type="number")
    tableColNames <- c(tableColNames, "zSt")
    sourceVector <- c(sourceVector, "Z (ST)")
  }
  if (options[["processCapabilityTableZBench"]]) {
    table$addColumnInfo(name="zBenchSt", title=gettext("Z.bench (ST)"), type="number")
    tableColNames <- c(tableColNames, "zBenchSt")
    sourceVector <- c(sourceVector, "Z.bench (ST)")
  }

  table$showSpecifiedColumnsOnly <- TRUE
  if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])
    table$addFootnote(gettext("Statistics displayed as * were not calculated because the relevant specification limit is not set or set as boundary."))

  if (options[["processCapabilityTableCi"]] && options[["historicalStdDev"]])
    table$addFootnote(gettext("Confidence intervals for Cp and Cpk are not computed when a historical standard deviation is used."))

  if (nStages > 1)
    tableColNames <- c("stage", tableColNames)
  tableDf <- data.frame(matrix(ncol = length(tableColNames), nrow = 0))
  colnames(tableDf) <- tableColNames
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]

    if (length(measurements) < 2) {
      sdType <- "movingRange"
      k <- options[["controlChartSdEstimationMethodMeanMovingRangeLength"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .qcCapabilityMovingRangeSd(dataCurrentStage[measurements], k)
    } else {
      sdType <- switch(options[["controlChartSdEstimationMethodGroupSizeLargerThanOne"]], rBar = "r", sBar = "s", pooled = "pooled")
      unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .sdXbar(dataCurrentStage[measurements], type = sdType, unbiasingConstantUsed = unbiasingConstantUsed)
    }
    allData <- na.omit(unlist(dataCurrentStage[, measurements]))

    # Calculate capability indices
    usl <- options[["upperSpecificationLimitValue"]]
    lsl <- options[["lowerSpecificationLimitValue"]]
    n <- length(allData)
    processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)
    tolMultiplier <- 6
    cp <- if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]]) NA else (usl - lsl) / (tolMultiplier * sdw)
    cpl <-if (options[["lowerSpecificationLimitBoundary"]]) NA else (processMean - lsl) / ((tolMultiplier/2) * sdw)
    cpu <- if (options[["upperSpecificationLimitBoundary"]]) NA else (usl - processMean) / ((tolMultiplier/2) * sdw)
    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
      cpk <-if (is.na(sdw) || (options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) NA else min(cpu, cpl, na.rm = TRUE)
    } else if (options[["lowerSpecificationLimit"]] && !options[["upperSpecificationLimit"]]) {
      cpk <- cpl
    } else {
      cpk <- cpu
    }

    if (options[["processCapabilityTableCi"]]) {
      ciAlpha <- 1 - ciLevel
      # a historical std. dev. is not estimated from the data, so it has no degrees of freedom and no interval is computed
      dfWithin <- if (options[["historicalStdDev"]]) NA_real_ else .qcCapabilityWithinSdDf(dataCurrentStage[measurements], sdType, options[["controlChartSdEstimationMethodMeanMovingRangeLength"]])
      if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
        #CI for Cp
        dfCp <- dfWithin
        ciLbCp <- cp * sqrt( qchisq(p = ciAlpha/2, df = dfCp) /dfCp)
        ciUbCp <- cp * sqrt( qchisq(p = 1 - (ciAlpha/2), df = dfCp) /dfCp)
      }
      if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
        #CI for Cpk
        dfCpk <- dfWithin
        normCIrange <- qnorm(1 - (ciAlpha / 2))
        intervalCpk <- sqrt(1 / (((tolMultiplier / 2)^2) * n)  +  ((cpk^2)/ (2 * dfCpk)))
        ciLbCpk <- cpk - (normCIrange * intervalCpk)
        ciUbCpk <- cpk + (normCIrange * intervalCpk)
      }
    }
    # Kept unrounded until the change vs. baseline is computed, so that change is the rounded difference of the
    # exact values instead of the difference of rounded values (which can be off in the last decimal)
    tableDfCurrentStage <- data.frame(cp  = cp,
                                      cpl = cpl,
                                      cpu = cpu,
                                      cpk = cpk)

    if (options[["processCapabilityTableZ"]])
      tableDfCurrentStage[["zSt"]] <- 3*cpk

    if (options[["processCapabilityTableZBench"]]) {
      # upper-tail forms (lower.tail = FALSE) avoid 1 - pnorm() underflow for highly capable processes,
      # so Z.bench stays finite (qnorm(1 - p) == qnorm(p, lower.tail = FALSE))
      pLowW  <- if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) pnorm((processMean - lsl)/sdw, lower.tail = FALSE) else NA
      pHighW <- if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) pnorm((usl - processMean)/sdw, lower.tail = FALSE) else NA
      pTotW  <- if (all(is.na(c(pLowW, pHighW)))) NA else sum(c(pLowW, pHighW), na.rm = TRUE)
      tableDfCurrentStage[["zBenchSt"]] <- qnorm(pTotW, lower.tail = FALSE)
    }

    if (options[["processCapabilityTableCi"]]) {
      if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
        tableDfCurrentStage[["cplci"]] <- ciLbCp
        tableDfCurrentStage[["cpuci"]] <- ciUbCp
      }
      if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
        tableDfCurrentStage[["cpklci"]] <- ciLbCpk
        tableDfCurrentStage[["cpkuci"]] <- ciUbCpk
      }
    }
    if (i == 1 && nStages > 1)
      baseLineDf <- tableDfCurrentStage
    if (i > 1) {
      changeDf <- tableDfCurrentStage - baseLineDf
      changeDf <- round(changeDf, .numDecimals)
      changeDf$stage <- gettextf("Change (%s vs. BL)", stage)
      if (options[["processCapabilityTableCi"]]) {
        if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
          changeDf[["cplci"]] <- "-"
          changeDf[["cpuci"]] <- "-"
        }
        if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
          changeDf[["cpklci"]] <- "-"
          changeDf[["cpkuci"]] <- "-"
        }
      }
    }
    tableDfCurrentStage <- round(tableDfCurrentStage, .numDecimals)
    if (nStages > 1)
      tableDfCurrentStage$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf <- rbind(tableDf, tableDfCurrentStage)
    if (i > 1)
      tableDf <- rbind(tableDf, changeDf)
  }
  tableList <- as.list(tableDf)
  tableListAllNAIndices <- sapply(tableList, function(x)all(is.na(x)))
  tableListAllNANames <- names(tableListAllNAIndices)[tableListAllNAIndices]
  nStars <- if (nStages > 1) length(tableList[["stage"]]) else 1
  for (name in tableListAllNANames)
    tableList[[name]] <- rep("*", nStars) # This looks better in the table and makes clearer that there is not an error
  if (options[["historicalStdDev"]]) # intervals not computed (see footnote), also in the stage rows next to the "Change" rows
    for (name in intersect(c("cplci", "cpuci", "cpklci", "cpkuci"), names(tableList)))
      tableList[[name]][is.na(tableList[[name]])] <- "*"
  table$setData(tableList)

  if (returnDataframe) {
    tableNRows <- if (nStages > 1) nStages * 2 - 1 else 1
    formattedTableDf <- data.frame(matrix(nrow = tableNRows, ncol = 0))
    if (nStages > 1) {
      formattedStages <- tableList[["stage"]]
      changeNames <- formattedStages[grep("Change", formattedStages)]
      formattedChangeNames <- unlist(sapply(changeNames, function(x) strsplit(unlist(strsplit(x, "\\("))[2], "\\)"))) # removing the word "Change" and the brackets because it makes the table too big in the report
      formattedStages[grep("Change", formattedStages)] <- formattedChangeNames
      formattedTableDf[["stage"]] <- formattedStages
    }
    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
      formattedTableDf[["cp"]] <- tableList[["cp"]]
      if (options[["processCapabilityTableCi"]] &&
          !(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]]))
        formattedTableDf[["cpci"]] <- paste0("[", tableList[["cplci"]], ", ", tableList[["cpuci"]], "]")
    }
    if (options[["lowerSpecificationLimit"]])
      formattedTableDf[["cpl"]] <- tableList[["cpl"]]
    if (options[["upperSpecificationLimit"]])
      formattedTableDf[["cpu"]] <- tableList[["cpu"]]
    formattedTableDf[["cpk"]] <- tableList[["cpk"]]
    if (options[["processCapabilityTableCi"]] &&
                !(options[["upperSpecificationLimitBoundary"]] && options[["lowerSpecificationLimitBoundary"]]))
        formattedTableDf[["cpkci"]] <- paste0("[", tableList[["cpklci"]], ", ", tableList[["cpkuci"]], "]")
    if (options[["processCapabilityTableZ"]])
      formattedTableDf[["zSt"]] <- tableList[["zSt"]]
    if (options[["processCapabilityTableZBench"]])
      formattedTableDf[["zBenchSt"]] <- tableList[["zBenchSt"]]
    colnames(formattedTableDf) <- sourceVector
    return(formattedTableDf)
  }
  container[["capabilityTableWithin"]] <- table
}

.qcProcessCapabilityTableOverall <- function(options, dataset, ready, container, measurements, stages, returnOverallCapDataframe = FALSE,
                                             returnPerformanceDataframe = FALSE) {
  if (!ready)
    return()

  if (!options[["lowerSpecificationLimit"]] && !options[["upperSpecificationLimit"]]) {
    table <- createJaspTable(title = gettext("Process performance (total)"))
    table$info <- .infoPerformanceTotal()
    table$addFootnote(gettext("Set at least one specification limit (upper or lower) to start the analysis."))
    table2 <- createJaspTable(title = gettext("Non-conformance statistics"))
    table2$info <- .infoNonConformance()
    table2$addFootnote(gettext("Set at least one specification limit (upper or lower) to start the analysis."))
    container[["capabilityTableOverall"]] <- table
    container[["capabilityTablePerformance"]] <- table2
    return()
  }


  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  table <- createJaspTable(title = gettext("Process performance (total)"))
  table$info <- .infoPerformanceTotal()
  sourceVector1 <- c()
  if (nStages > 1) {
    table$addColumnInfo(name = "stage",      	title = gettext("Stage"),  		type = "string")
    table$transpose <- TRUE
    table$addFootnote(gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
    sourceVector1 <- c(sourceVector1, "Stage")
  }
  tableColNames <- c()
  ciLevel <- options[["processCapabilityTableCiLevel"]]
  ciLevelPercent <- ciLevel * 100
  ciAlpha <- 1 - ciLevel

  if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
    table$addColumnInfo(name = "pp",  type = "integer", title = gettext("Pp"))
    sourceVector1 <- c(sourceVector1, 'Pp')
    tableColNames <- c(tableColNames, "pp")
    if (options[["processCapabilityTableCi"]] &&
        !(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
      table$addColumnInfo(name = "pplci", title = gettext("Lower"), type = "integer", overtitle = gettextf("%s CI for Pp", paste(ciLevelPercent, "%")))
      table$addColumnInfo(name = "ppuci", title = gettext("Upper"), type = "integer", overtitle = gettextf("%s CI for Pp", paste(ciLevelPercent, "%")))
      tableColNames <- c(tableColNames, "pplci", "ppuci")
      sourceVector1 <- c(sourceVector1, paste0(ciLevelPercent, "% CI Pp"))
    }
  }
  if (options[["lowerSpecificationLimit"]]) {
    table$addColumnInfo(name = "ppl", type = "integer", title = gettext("PpL"))
    sourceVector1 <- c(sourceVector1, 'PpL')
    tableColNames <- c(tableColNames, "ppl")
  }
  if (options[["upperSpecificationLimit"]]) {
    table$addColumnInfo(name = "ppu", type = "integer", title = gettext("PpU"))
    sourceVector1 <- c(sourceVector1, 'PpU')
    tableColNames <- c(tableColNames, "ppu")
  }
  table$addColumnInfo(name = "ppk",   type = "integer", title = gettext("Ppk"))
  sourceVector1 <- c(sourceVector1, 'Ppk')
  tableColNames <- c(tableColNames, "ppk")
  if (options[["processCapabilityTableCi"]] &&
      !(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
    table$addColumnInfo(name = "ppklci", title = gettext("Lower"), type = "integer", overtitle = gettextf("%s CI for Ppk", paste(ciLevelPercent, "%")))
    table$addColumnInfo(name = "ppkuci", title = gettext("Upper"), type = "integer", overtitle = gettextf("%s CI for Ppk", paste(ciLevelPercent, "%")))
    tableColNames <- c(tableColNames, "ppklci", "ppkuci")
    sourceVector1 <- c(sourceVector1,  paste0(ciLevelPercent, "% CI Ppk"))
  }
  if (options[["processCapabilityTableZ"]]) {
    table$addColumnInfo(name="zLt", title=gettext("Z (LT)"), type="number")
    tableColNames <- c(tableColNames, "zLt")
    sourceVector1 <- c(sourceVector1, "Z (LT)")
  }
  if (options[["processCapabilityTableZBench"]]) {
    table$addColumnInfo(name="zBenchLt", title=gettext("Z.bench (LT)"), type="number")
    tableColNames <- c(tableColNames, "zBenchLt")
    sourceVector1 <- c(sourceVector1, "Z.bench (LT)")
  }
  if (options[["target"]]) {
    table$addColumnInfo(name = "cpm", type = "integer", title = gettext("Cpm"))
    sourceVector1 <- c(sourceVector1, 'Cpm')
    tableColNames <- c(tableColNames, "cpm")
    if (options[["processCapabilityTableCi"]] &&
        !(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
      table$addColumnInfo(name = "cpmlci", title = gettext("Lower"), type = "integer", overtitle = gettextf("%s CI for Cpm", paste(ciLevelPercent, "%")))
      table$addColumnInfo(name = "cpmuci", title = gettext("Upper"), type = "integer", overtitle = gettextf("%s CI for Cpm", paste(ciLevelPercent, "%")))
      tableColNames <- c(tableColNames, "cpmlci", "cpmuci")
      sourceVector1 <- c(sourceVector1,  paste0(ciLevelPercent, "% CI Cpm"))
    }
  }
  table$showSpecifiedColumnsOnly <- TRUE
  if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])
    table$addFootnote(gettext("Statistics displayed as * were not calculated because the relevant specification limit is not set or set as boundary."))

  if (nStages > 1)
    tableColNames <- c("stage", tableColNames)
  tableDf <- data.frame(matrix(ncol = length(tableColNames), nrow = 0))
  colnames(tableDf) <- tableColNames
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]

    if (length(measurements) < 2) {
      k <- options[["controlChartSdEstimationMethodMeanMovingRangeLength"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .qcCapabilityMovingRangeSd(dataCurrentStage[measurements], k)
    } else {
      sdType <- switch(options[["controlChartSdEstimationMethodGroupSizeLargerThanOne"]], rBar = "r", sBar = "s", pooled = "pooled")
      unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .sdXbar(dataCurrentStage[measurements], type = sdType, unbiasingConstantUsed = unbiasingConstantUsed)
    }
    allData <- na.omit(unlist(dataCurrentStage[, measurements]))
    sdo <- sd(allData)
    processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)
    usl <- options[["upperSpecificationLimitValue"]]
    lsl <- options[["lowerSpecificationLimitValue"]]
    m <- (options[["upperSpecificationLimitValue"]] + options[["lowerSpecificationLimitValue"]])/2
    n <- length(allData)
    t <- options[["targetValue"]]
    tolMultiplier <- 6
    pp <- if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]]) NA else (usl - lsl) / (tolMultiplier * sdo)
    ppl <- if (options[["lowerSpecificationLimitBoundary"]]) NA else (processMean - lsl) / ((tolMultiplier/2) * sdo)
    ppu <- if (options[["upperSpecificationLimitBoundary"]]) NA else (usl - processMean) / ((tolMultiplier/2) * sdo)

    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
      ppk <- if (options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]]) NA else min(ppu, ppl, na.rm = TRUE)
    } else if (options[["lowerSpecificationLimit"]] && !options[["upperSpecificationLimit"]]) {
      ppk <- ppl
    } else {
      ppk <- ppu
    }
    cp <- (usl - lsl) / (tolMultiplier * sdw)

    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]] && options[["target"]]) {
      if (t == m) {
        cpm <- (usl - lsl) / (tolMultiplier * sqrt((sum((allData - t)^2)) / n))
      } else {
        cpm <- min(c(t - lsl, usl - t)) / ((tolMultiplier / 2) * sqrt((sum((allData - t)^2)) / n))
      }
    } else if (options[["upperSpecificationLimit"]] && options[["target"]]) {
      cpm <- (usl - t) / ((tolMultiplier / 2) * sqrt((sum((allData - t)^2)) / n))
    } else if (options[["lowerSpecificationLimit"]] && options[["target"]]) {
      cpm <- (t - lsl) / ((tolMultiplier / 2) * sqrt((sum((allData - t)^2)) / n))
    }
    if (options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])
      cpm <- NA

    if (options[["processCapabilityTableCi"]]) {
      if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
        #CI for Pp
        dfPp <- n - 1
        ciLbPp <- pp * sqrt(qchisq(p = ciAlpha/2, df = dfPp) /dfPp)
        ciUbPp <- pp * sqrt(qchisq(p = 1 - (ciAlpha/2), df = dfPp) / dfPp)
      }
      if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
        #CI for Ppk
        dfPpk <- n - 1
        normCIrange <- qnorm(1 - (ciAlpha / 2))
        intervalPpk <- sqrt(1 / (((tolMultiplier / 2)^2) * n)  +  ((ppk^2)/ (2 * dfPpk)))
        ciLbPpk <- ppk - (normCIrange * intervalPpk)
        ciUbPpk <- ppk + (normCIrange * intervalPpk)
      }
      if (options[["target"]] &&
          !(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])){
        #CI for Cpm
        a <- (processMean - t) / sdo
        dfCpm <- (n * ((1 + (a^2))^2)) / (1 + (2 * (a^2)))
        ciLbCpm <- cpm * sqrt( qchisq(p = ciAlpha/2, df = dfCpm) /dfCpm)
        ciUbCpm <- cpm * sqrt(qchisq(p = 1 - (ciAlpha/2), df = dfCpm) / dfCpm)
      }
    }

    # Kept unrounded until the change vs. baseline is computed, so that change is the rounded difference of the
    # exact values instead of the difference of rounded values (which can be off in the last decimal)
    tableDfCurrentStage <- data.frame(pp  = pp,
                                      ppl = ppl,
                                      ppu = ppu,
                                      ppk = ppk)
    if (options[["processCapabilityTableZ"]])
      tableDfCurrentStage[["zLt"]] <- 3*ppk
    if (options[["processCapabilityTableZBench"]]) {
      # upper-tail forms (lower.tail = FALSE) avoid 1 - pnorm() underflow for highly capable processes,
      # so Z.bench stays finite (qnorm(1 - p) == qnorm(p, lower.tail = FALSE))
      pLowO  <- if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) pnorm((processMean - lsl)/sdo, lower.tail = FALSE) else NA
      pHighO <- if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) pnorm((usl - processMean)/sdo, lower.tail = FALSE) else NA
      pTotO  <- if (all(is.na(c(pLowO, pHighO)))) NA else sum(c(pLowO, pHighO), na.rm = TRUE)
      tableDfCurrentStage[["zBenchLt"]] <- qnorm(pTotO, lower.tail = FALSE)
    }
    if (options[["target"]])
      tableDfCurrentStage[["cpm"]] <- cpm
    if (options[["processCapabilityTableCi"]]) {
      if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
        tableDfCurrentStage[["pplci"]] <- ciLbPp
        tableDfCurrentStage[["ppuci"]] <- ciUbPp
      }
      if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
        tableDfCurrentStage[["ppklci"]] <- ciLbPpk
        tableDfCurrentStage[["ppkuci"]] <- ciUbPpk
        if (options[["target"]]) {
          tableDfCurrentStage[["cpmlci"]] <- ciLbCpm
          tableDfCurrentStage[["cpmuci"]] <- ciUbCpm
        }
      }
    }

    if (i == 1 && nStages > 1)
      baseLineDf <- tableDfCurrentStage
    if (i > 1) {
      changeDf <- tableDfCurrentStage - baseLineDf
      changeDf <- round(changeDf, .numDecimals)
      changeDf$stage <- gettextf("Change (%s vs. BL)", stage)
      if (options[["processCapabilityTableCi"]]) {
        if (!(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
          changeDf[["pplci"]] <- "-"
          changeDf[["ppuci"]] <- "-"
        }
        if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) {
          changeDf[["ppklci"]] <- "-"
          changeDf[["ppkuci"]] <- "-"
          if (options[["target"]]) {
            changeDf[["cpmlci"]] <- "-"
            changeDf[["cpmuci"]] <- "-"
          }
        }
      }
    }
    tableDfCurrentStage <- round(tableDfCurrentStage, .numDecimals)
    if (nStages > 1)
      tableDfCurrentStage$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf <- rbind(tableDf, tableDfCurrentStage)
    if (i > 1)
      tableDf <- rbind(tableDf, changeDf)
  }
  tableList <- as.list(tableDf)
  tableListAllNAIndices <- sapply(tableList, function(x)all(is.na(x)))
  tableListAllNANames <- names(tableListAllNAIndices)[tableListAllNAIndices]
  nStars <- if (nStages > 1) length(tableList[["stage"]]) else 1
  for (name in tableListAllNANames)
    tableList[[name]] <- rep("*", nStars) # This looks better in the table and makes clearer that there is not an error
  table$setData(tableList)

  if (returnOverallCapDataframe) {
    tableNRows <- if (nStages > 1) nStages * 2 - 1 else 1
    formattedTableDf <- data.frame(matrix(nrow = tableNRows, ncol = 0))
    if (nStages > 1) {
      formattedStages <- tableList[["stage"]]
      changeNames <- formattedStages[grep("Change", formattedStages)]
      formattedChangeNames <- unlist(sapply(changeNames, function(x) strsplit(unlist(strsplit(x, "\\("))[2], "\\)"))) # removing the word "Change" and the brackets because it makes the table too big in the report
      formattedStages[grep("Change", formattedStages)] <- formattedChangeNames
      formattedTableDf[["stage"]] <- formattedStages
    }
    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]]) {
      formattedTableDf[["pp"]] <- tableList[["pp"]]
      if (options[["processCapabilityTableCi"]] &&
          !(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]]))
        formattedTableDf[["ppci"]] <- paste0("[", tableList[["pplci"]], ", ",tableList[["ppuci"]], "]")
    }
    if (options[["lowerSpecificationLimit"]])
      formattedTableDf[["ppl"]] <- tableList[["ppl"]]
    if (options[["upperSpecificationLimit"]])
      formattedTableDf[["ppu"]] <- tableList[["ppu"]]
    formattedTableDf[["ppk"]] <- tableList[["ppk"]]
    if (options[["processCapabilityTableCi"]] &&
        !(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]]))
      formattedTableDf[["ppkci"]] <- paste0("[", tableList[["ppklci"]], ", ",tableList[["ppkuci"]], "]")
    if (options[["processCapabilityTableZ"]])
      formattedTableDf[["zLt"]] <- tableList[["zLt"]]
    if (options[["processCapabilityTableZBench"]])
      formattedTableDf[["zBenchLt"]] <- tableList[["zBenchLt"]]
    if (options[["target"]]) {
      formattedTableDf[["cpm"]] <- tableList[["cpm"]]
      if (options[["processCapabilityTableCi"]] &&
          !(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]]))
        formattedTableDf[["cpmci"]] <- paste0("[", tableList[["cpmlci"]], ", ",tableList[["cpmuci"]], "]")
    }
    colnames(formattedTableDf) <- sourceVector1
    return(formattedTableDf)
  }

  table2 <- createJaspTable(title = gettext("Non-conformance statistics"))
  table2$info <- .infoNonConformance()
  table2$addColumnInfo(name = "rowNames", type = "string", title = "")
  table2$showSpecifiedColumnsOnly <- TRUE
  if (nStages > 1) {
    table2$transpose <- TRUE
    table2$addFootnote(gettext("Rows titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
  }
  if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])
    table2$addFootnote(gettext("Statistics displayed as * were not calculated because the relevant specification limit is not set or set as boundary."))

  nDecimals <- .numDecimals
  tableList2 <- list()
  tableNCols <- if (nStages > 1) 5 else 4
  tableDf2 <- data.frame(matrix(nrow = 0, ncol = tableNCols))
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    stageTitle <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    colOvertitle <- if (nStages == 1) "" else stageTitle
    observedColName <- paste0("observed", i) # by stage number: stages can share a label
    expOverallColName <- paste0("expOverall", i)
    expWithinColName <- paste0("expWithin", i)
    table2$addColumnInfo(name = observedColName, type = "integer", title = gettext("Observed"), overtitle = colOvertitle)
    table2$addColumnInfo(name = expOverallColName, type = "integer", title = gettext("Expected total"), overtitle = colOvertitle)
    if (.qcWithinProcessValid(options))
      table2$addColumnInfo(name = expWithinColName, type = "integer", title = gettext("Expected within"), overtitle = colOvertitle)

    # Table columns for comparison
    if (i > 1) {
      colOvertitle2 <- gettextf("Change (%s vs. BL)", stage)
      observedComparisonColName <- paste0("observedComparison", i)
      expOverallComparisonColName <- paste0("expOverallComparison", i)
      expWithinComparisonColName <- paste0("expWithinComparison", i)
      table2$addColumnInfo(name = observedComparisonColName, type = "integer", title = gettext("Observed"), overtitle = colOvertitle2)
      table2$addColumnInfo(name = expOverallComparisonColName, type = "integer", title = gettext("Expected total"), overtitle = colOvertitle2)
      table2$addColumnInfo(name = expWithinComparisonColName, type = "integer", title = gettext("Expected within"), overtitle = colOvertitle2)
    }

    # Calculate performance
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    allData <- na.omit(unlist(dataCurrentStage[, measurements]))
    n <- length(allData)
    allDataVector <- as.vector(allData)
    lslTitle <- if (options[["lowerSpecificationLimitBoundary"]]) gettext("LB") else gettext("LSL")
    uslTitle <- if (options[["upperSpecificationLimitBoundary"]]) gettext("UB") else gettext("USL")
    rowNames <- c(sprintf("ppm < %s", lslTitle), sprintf("ppm > %s", uslTitle), "ppm total")
    sdo <- sd(allData)
    processMean <- if (options[["historicalMean"]]) options[["historicalMeanValue"]] else mean(allData, na.rm = TRUE)
    if (length(measurements) < 2) {
      k <- options[["controlChartSdEstimationMethodMeanMovingRangeLength"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .qcCapabilityMovingRangeSd(dataCurrentStage[measurements], k)
    } else {
      sdType <- switch(options[["controlChartSdEstimationMethodGroupSizeLargerThanOne"]], rBar = "r", sBar = "s", pooled = "pooled")
      unbiasingConstantUsed <- options[["controlChartSdUnbiasingConstant"]]
      sdw <- if (options[["historicalStdDev"]]) options[["historicalStdDevValue"]] else .sdXbar(dataCurrentStage[measurements], type = sdType, unbiasingConstantUsed = unbiasingConstantUsed)
    }

    # observed
    if (options[["lowerSpecificationLimit"]]) {
      oLSL <- (1e6*length(allDataVector[allDataVector < lsl])) / n
    } else {
      oLSL <- NA
    }
    if (options[["upperSpecificationLimit"]]) {
      oUSL <- (1e6*length(allDataVector[allDataVector > usl])) / n
    } else {
      oUSL <- NA
    }
    oTOT <- if (all(is.na(c(oLSL, oUSL)))) NA else sum(c(oLSL, oUSL), na.rm = TRUE)
    observed <- c(oLSL, oUSL, oTOT)

    # expected total
    if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
      eoLSL <- 1e6 * (1 - pnorm((processMean - lsl)/sdo))
    } else {
      eoLSL <- NA
    }
    if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
      eoUSL <- 1e6 * (1 - pnorm((usl - processMean)/sdo))
    } else {
      eoUSL <- NA
    }
    eoTOT <- if (all(is.na(c(eoLSL, eoUSL)))) NA else sum(c(eoLSL, eoUSL), na.rm = TRUE)
    expOverall <- c(eoLSL, eoUSL, eoTOT)

    # expected within
    if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
      ewLSL <- 1e6 * (1 - pnorm((processMean - lsl)/sdw))
    } else {
      ewLSL <- NA
    }
    if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
      ewUSL <- 1e6 * (1 - pnorm((usl - processMean)/sdw))
    } else {
      ewUSL <- NA
    }
    ewTOT <- if (all(is.na(c(ewLSL, ewUSL)))) NA else sum(c(ewLSL, ewUSL), na.rm = TRUE)
    expWithin <- c(ewLSL, ewUSL, ewTOT)

    if (i == 1 && nStages > 1) {
      observedBaseline <- observed
      expOverallBaseline <- expOverall
      expWithinBaseline <- expWithin
    }

    if (nStages > 1) {
      currentTableDf1 <- data.frame("Stage" = c(stageTitle, "", ""),
                                    "Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = .pcTableFormatNumbers(observed),
                                    "Expected Overall" = .pcTableFormatNumbers(expOverall),
                                    "Expected Within" = .pcTableFormatNumbers(expWithin))

    } else {
      currentTableDf1 <- data.frame("Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = .pcTableFormatNumbers(observed),
                                    "Expected Overall" =  .pcTableFormatNumbers(expOverall),
                                    "Expected Within" =  .pcTableFormatNumbers(expWithin))
    }

    tableDf2 <- rbind(tableDf2, currentTableDf1)

    if (i > 1) {
      observedComparison <- observed - observedBaseline
      expOverallComparison <- expOverall - expOverallBaseline
      expWithinComparison <- expWithin - expWithinBaseline
      tableList2[[observedComparisonColName]] <- round(observedComparison, nDecimals)
      tableList2[[expOverallComparisonColName]] <- round(expOverallComparison, nDecimals)
      tableList2[[expWithinComparisonColName]] <- round(expWithinComparison, nDecimals)
      tableList2[[expOverallComparisonColName]][is.na(tableList2[[expOverallComparisonColName]])] <- "*" # This looks better in the table and makes clearer that there is not an error
      tableList2[[expWithinComparisonColName]][is.na(tableList2[[expWithinComparisonColName]])] <- "*"
      tableList2[[observedComparisonColName]][is.na(tableList2[[observedComparisonColName]])] <- "*"

      currentTableDf2 <- data.frame("Stage" = c(gettextf("%s vs. BL", stage),"", "") ,
                                    "Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = .pcTableFormatNumbers(observedComparison),
                                    "Expected Overall" = .pcTableFormatNumbers(expOverallComparison),
                                    "Expected Within" = .pcTableFormatNumbers(expWithinComparison))
      tableDf2 <- rbind(tableDf2, currentTableDf2)


    }
    tableList2[[observedColName]] <- round(observed, nDecimals)
    tableList2[[expOverallColName]] <- round(expOverall, nDecimals)
    tableList2[[expWithinColName]] <- round(expWithin, nDecimals)
    tableList2[[expOverallColName]][is.na(tableList2[[expOverallColName]])] <- "*" # This looks better in the table and makes clearer that there is not an error
    tableList2[[expWithinColName]][is.na(tableList2[[expWithinColName]])] <- "*"
    tableList2[[observedColName]][is.na(tableList2[[observedColName]])] <- "*"
  }


  if (returnPerformanceDataframe) {
    tableDf2ColNames <- if (nStages > 1) c("Stage", "Source", "Observed", "Expected Overall", "Expected Within") else c("Source", "Observed", "Expected Overall", "Expected Within")
    colnames(tableDf2) <- tableDf2ColNames
    tableDf2$`Expected Overall`[is.na(tableDf2$`Expected Overall`)] <- "*" # This looks better in the table and makes clearer that there is not an error
    tableDf2$`Expected Within`[is.na(tableDf2$`Expected Within`)] <- "*"
    tableDf2$Observed[is.na(tableDf2$Observed)] <- "*"

    if (!.qcWithinProcessValid(options)) tableDf2$`Expected Within` <- "*"
    return(tableDf2)
  }

  tableList2[["rowNames"]] <- rowNames
  table2$setData(tableList2)

  container[["capabilityTableOverall"]] <- table
  container[["capabilityTablePerformance"]] <- table2
}

.qcProcessCapabilityTableNonNormal <- function(options, dataset, ready, container, measurements, stages,
                                               returnSummaryDF = FALSE, returnCapabilityDF = FALSE, returnPerformanceDF = FALSE) {
  if (!ready)
    return()

  nDecimals <- .numDecimals

  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  table <- createJaspTable(title = gettextf("Process summary"))
  table$info <- .infoProcessSummary()
  footnotes <- c()
  if (nStages > 1) {
    table$addColumnInfo(name = "stage",      	title = gettext("Stage"),  		type = "string")
    table$transpose <- TRUE
    footnotes <- paste0(footnotes, gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL). "))
  }

  if(!options[["upperSpecificationLimit"]] && !options[["lowerSpecificationLimit"]]){
    table$addFootnote(gettext("Set at least one specification limit (upper or lower) to start the analysis."))
    container[["summaryTableNonNormal"]] <- table
    return()
  }

  sourceVector1 <- c()

  lslTitle <- if (options[["lowerSpecificationLimitBoundary"]]) gettext("LB") else gettext("LSL")
  if (options[["lowerSpecificationLimit"]])
    table$addColumnInfo(name = "lsl", type = "number", title = lslTitle)
  if (options[["target"]])
    table$addColumnInfo(name = "target", type = "number", title = gettext("Target"))
  uslTitle <- if (options[["upperSpecificationLimitBoundary"]]) gettext("UB") else gettext("USL")
  if (options[["upperSpecificationLimit"]])
    table$addColumnInfo(name = "usl", type = "number", title = uslTitle)
  table$addColumnInfo(name = "n", type = "integer", title = gettext("Sample size"))
  table$addColumnInfo(name = "mean", type = "number", title = gettext("Mean"))
  table$addColumnInfo(name = "sd", type = "number", title = gettext("Std. dev."))
  if (options[["nonNormalDistribution"]] == "exponential") {
    table$addColumnInfo(name = "theta", type = "number", title = gettextf("Scale (%1$s)", "\u03B8"))
  } else if (options[["nonNormalDistribution"]] == "3ParameterLognormal" || options[["nonNormalDistribution"]] == "lognormal") {
    table$addColumnInfo(name = "beta", type = "number", title = gettextf("Log mean (%1$s)", "\u03BC"))
    table$addColumnInfo(name = "theta", type = "number", title = gettextf("Log std.dev (%1$s)", "\u03C3"))
  } else if (options[["nonNormalDistribution"]] == "logistic" || options[["nonNormalDistribution"]] == "loglogistic") {
    table$addColumnInfo(name = "beta", type = "number", title = gettext("Location"))
    table$addColumnInfo(name = "theta", type = "number", title = gettextf("Scale (%1$s)", "\u03B8"))
  } else {
    table$addColumnInfo(name = "beta", type = "number", title = gettextf("Shape (%1$s)", "\u03B2"))
    table$addColumnInfo(name = "theta", type = "number", title = gettextf("Scale (%1$s)", "\u03B8"))
  }
  sourceVector1 <- c(sourceVector1, lslTitle, "Target", uslTitle, "N", "Mean", "Std. dev.", "Beta", "Theta")

  if (options[["nonNormalDistribution"]] == "3ParameterLognormal" | options[["nonNormalDistribution"]] == "3ParameterWeibull") {
    table$addColumnInfo(name = "threshold", type = "number", title = gettext('Threshold'))
    sourceVector1 <- c(sourceVector1, 'Threshold')
  }
  table$showSpecifiedColumnsOnly <- TRUE

  if (!ready)
    return()

  tableColNames <- tolower(sourceVector1)
  if (nStages > 1)
    tableColNames <- c("stage", tableColNames)
  tableDf <- data.frame(matrix(ncol = length(tableColNames), nrow = 0))
  colnames(tableDf) <- tableColNames


  fix.arg <- .buildFixArg(options[["nonNormalDistribution"]], options)

  ## estimate parameters
  distParameters <- list()
  fitErrors <- character()
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    allData <- as.vector(na.omit(unlist(dataCurrentStage[, measurements])))



    # If not all are historical, first estimate all parameters, then potentially replace some with the historical estimates
    distParameters[[i]] <- try(.distributionParameters(data = allData,
                                                       distribution = options[["nonNormalDistribution"]],
                                                       fix.arg = fix.arg))
    if (jaspBase::isTryError(distParameters[[i]])) {
      if (nStages == 1) {
        table$setError(.extractErrorMessage(distParameters[[i]]))
        container[["summaryTableNonNormal"]] <- table
        return()
      }
      fitErrors <- c(fitErrors, gettextf("Distribution fit unavailable for stage %1$s: %2$s", stage,
                                        .extractErrorMessage(distParameters[[i]])))
      distParameters[[i]] <- list(beta = NA_real_, theta = NA_real_, threshold = NA_real_, failed = TRUE)
    }
  }

  # specification limits as entered: the capability indices and ppm below use these, the summary table shows them rounded
  lsl <- options[["lowerSpecificationLimitValue"]]
  usl <- options[["upperSpecificationLimitValue"]]
  target <- options[["targetValue"]]

  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    allData <- as.vector(na.omit(unlist(dataset[.qcStageRows(dataset[[stages]], i), measurements])))
    n <- length(allData)
    sd <- sd(allData)
    processMean <- mean(allData)
    beta <- distParameters[[i]]$beta
    theta <- distParameters[[i]]$theta

    tableDfCurrentStage <- data.frame("n" = n,
                                      "mean" = processMean,
                                      "sd" = sd,
                                      "lsl" = lsl,
                                      "usl" = usl,
                                      "target" = target,
                                      "beta" = beta,
                                      "theta" = theta)

    if (options[["nonNormalDistribution"]] == "3ParameterLognormal" | options[["nonNormalDistribution"]] == "3ParameterWeibull") {
      threshold <- distParameters[[i]]$threshold
      tableDfCurrentStage[['threshold']] <- threshold
    }
    if (i == 1 && nStages > 1)
      baseLineDf <- tableDfCurrentStage
    if (i > 1) {
      changeDf <- tableDfCurrentStage - baseLineDf
      changeDf$stage <- gettextf("Change (%s vs. BL)", stage)
      # Differences in specification limits are not relevant
      changeDf$lsl <- "-"
      changeDf$target <- "-"
      changeDf$usl <- "-"
    }
    if (nStages > 1)
      tableDfCurrentStage$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf <- rbind(tableDf, tableDfCurrentStage)
    if (i > 1)
      tableDf <- rbind(tableDf, changeDf)
  }
  tableList <- as.list(tableDf)
  table$setData(tableList)

  if (returnSummaryDF) {
    if (nStages > 1)
      sourceVector1 <- c("Stage", sourceVector1)
    tableNRows <- if (nStages > 1) nStages * 2 - 1 else 1
    formattedTableDf1 <- data.frame(matrix(nrow = tableNRows, ncol = 0))
    if (nStages > 1) {
      formattedStages <- tableList[["stage"]]
      changeNames <- formattedStages[grep("Change", formattedStages)]
      formattedChangeNames <- unlist(sapply(changeNames, function(x) strsplit(unlist(strsplit(x, "\\("))[2], "\\)"))) # removing the word "Change" and the brackets because it makes the table too big in the report
      formattedStages[grep("Change", formattedStages)] <- formattedChangeNames
      formattedTableDf1[["stage"]] <- formattedStages
    }
    formattedTableDf1[["lsl"]] <- if (options[["lowerSpecificationLimit"]]) tableList[["lsl"]] else rep("*", tableNRows)
    formattedTableDf1[["target"]] <- if (options[["target"]]) tableList[["target"]] else rep("*", tableNRows)
    formattedTableDf1[["usl"]] <- if (options[["upperSpecificationLimit"]]) tableList[["usl"]] else rep("*", tableNRows)
    formattedTableDf1[["n"]] <- tableList[["n"]]
    formattedTableDf1[["mean"]] <- round(tableList[["mean"]], nDecimals)
    formattedTableDf1[["sd"]] <- round(tableList[["sd"]], nDecimals)
    formattedTableDf1[["beta"]] <- round(tableList[["beta"]], nDecimals)
    formattedTableDf1[["theta"]] <- round(tableList[["theta"]], nDecimals)
    if(options[["nonNormalDistribution"]] == "3ParameterLognormal" | options[["nonNormalDistribution"]] == "3ParameterWeibull")
      formattedTableDf1[["threshold"]] <- round(tableList[["threshold"]], nDecimals)
    colnames(formattedTableDf1) <- sourceVector1
    return(formattedTableDf1)
  }

  table2 <- createJaspTable(title = gettextf("Process performance (total)"))
  table2$info <- .infoPerformanceTotal()
  if (length(fitErrors))
    table2$addFootnote(paste(fitErrors, collapse = " "))
  table2$showSpecifiedColumnsOnly <- TRUE
  sourceVector2 <- c()
  if (nStages > 1) {
    table2$addColumnInfo(name = "stage",      	title = gettext("Stage"),  		type = "string")
    table2$transpose <- TRUE
    table2$addFootnote(gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
    sourceVector2 <- c("Stage")
  }

  if (options[["upperSpecificationLimit"]] && options[["lowerSpecificationLimit"]]) {
    table2$addColumnInfo(name = "pp", type = "integer", title = gettext("Pp"))
    sourceVector2 <- c(sourceVector2, 'Pp')
  }
  if (options[["lowerSpecificationLimit"]]) {
    table2$addColumnInfo(name = "ppl", type = "integer", title = gettext("PpL"))
    sourceVector2 <- c(sourceVector2, 'PpL')
  }
  if (options[["upperSpecificationLimit"]]) {
    table2$addColumnInfo(name = "ppu", type = "integer", title = gettext("PpU"))
    sourceVector2 <- c(sourceVector2, 'PpU')
  }
  table2$addColumnInfo(name = "ppk", type = "integer", title = gettext("Ppk"))
  sourceVector2 <- c(sourceVector2, 'Ppk')
  tableColNames2 <- tolower(sourceVector2)

  if (nStages > 1)
    tableColNames2 <- c("stage", tableColNames2)
  tableDf2 <- data.frame(matrix(ncol = length(tableColNames2), nrow = 0))
  colnames(tableDf2) <- tableColNames2

  for (i in seq_len(nStages)) {
    # Kept unrounded until the change vs. baseline is computed, so that change is the rounded difference of the
    # exact values instead of the difference of rounded values (which can be off in the last decimal)
    tableDfCurrentStage2 <- data.frame(matrix(ncol = 0, nrow = 1))
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    allData <- as.vector(na.omit(unlist(dataCurrentStage[, measurements])))
    beta <- distParameters[[i]]$beta
    theta <- distParameters[[i]]$theta
    if (options[["nonNormalDistribution"]] == "3ParameterLognormal" | options[["nonNormalDistribution"]] == "3ParameterWeibull")
      threshold <- distParameters[[i]]$threshold

    if (isTRUE(distParameters[[i]]$failed)) {
      tableDfCurrentStage2 <- data.frame(ppl = NA_real_, ppu = NA_real_, pp = NA_real_, ppk = NA_real_)
    } else {
    if (options[['nonNormalMethod' ]] == "percentile") {
      lPercentile <- 0.00135 # lower percentile
      uPercentile <- 0.99865 # upper percentile
    }
    # calculation of capability indices

    #####################
    ####  lognormal #####
    #####################
    if (options[["nonNormalDistribution"]] == "lognormal") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- plnorm(q = lsl, meanlog = beta, sdlog = theta, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <- qlnorm(p = lPercentile, meanlog = beta, sdlog = theta)
          x05 <- qlnorm(p = 0.5, meanlog = beta, sdlog = theta)
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <- plnorm(q = usl,  meanlog = beta, sdlog = theta)
          zUSL <- .pcNormalQuantileFromTails(p2, plnorm(q = usl, meanlog = beta, sdlog = theta, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <- qlnorm(p = uPercentile, meanlog = beta, sdlog = theta)
          x05 <- qlnorm(p = 0.5, meanlog = beta, sdlog = theta)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      tableDfCurrentStage2[["ppu"]] <- ppu
      #####################
      ####  weibull  #####
      #####################
    } else if (options[["nonNormalDistribution"]] == "weibull") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- pweibull(q = lsl, shape = beta, scale = theta, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <- qweibull(p = lPercentile, shape = beta, scale = theta)
          x05 <- qweibull(p = 0.5, shape = beta, scale = theta)
          ppl <- (x05 - lsl) / (x05 - x135)
        }

      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <- pweibull(q = usl, shape = beta, scale = theta)
          zUSL <- .pcNormalQuantileFromTails(p2, pweibull(q = usl, shape = beta, scale = theta, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <- qweibull(p = uPercentile, shape = beta, scale = theta)
          x05 <- qweibull(p = 0.5, shape = beta, scale = theta)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      tableDfCurrentStage2[["ppu"]] <- ppu
      ##################################
      ####  3-parameter lognormal  #####
      ##################################
    } else if (options[["nonNormalDistribution"]] == "3ParameterLognormal") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]) {
        if(options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- FAdist::plnorm3(q = lsl, shape = theta, scale = beta, thres = threshold, lower.tail = TRUE) # in this function, shape is theta and scale is beta, which is reverse to convention
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <- FAdist::qlnorm3(p = lPercentile, shape = theta, scale = beta, thres = threshold) # in this function, shape is theta and scale is beta, which is reverse to convention
          x05 <- FAdist::qlnorm3(p = 0.5, shape = theta, scale = beta, thres = threshold) # in this function, shape is theta and scale is beta, which is reverse to convention
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        if(options[['nonNormalMethod' ]] == "nonConformance"){
          p2 <- FAdist::plnorm3(q = usl, shape = theta, scale = beta, thres = threshold) # in this function, shape is theta and scale is beta, which is reverse to convention
          zUSL <- .pcNormalQuantileFromTails(p2, plnorm(q = usl - threshold, meanlog = beta, sdlog = theta, lower.tail = FALSE)) # plnorm3() takes 1 - F for the upper tail, so use plnorm() on the shifted value
          ppu <- zUSL/3
        } else {
          x99 <- FAdist::qlnorm3(p = uPercentile, shape = theta, scale = beta, thres = threshold)
          x05 <- FAdist::qlnorm3(p = 0.5, shape = theta, scale = beta, thres = threshold)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      tableDfCurrentStage2[["ppu"]] <- ppu
      ##################################
      ####  3-parameter weibull    #####
      ##################################
    } else if (options[["nonNormalDistribution"]] == "3ParameterWeibull") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]){
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- FAdist::pweibull3(q = lsl, shape = beta, scale = theta, thres = threshold, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <- FAdist::qweibull3(p = lPercentile, shape = beta, scale = theta, thres = threshold)
          x05 <- FAdist::qweibull3(p = 0.5, shape = beta, scale = theta, thres = threshold)
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <- FAdist::pweibull3(q = usl, shape = beta, scale = theta, thres = threshold)
          zUSL <- .pcNormalQuantileFromTails(p2, FAdist::pweibull3(q = usl, shape = beta, scale = theta, thres = threshold, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <- FAdist::qweibull3(p = uPercentile, shape = beta, scale = theta, thres = threshold)
          x05 <- FAdist::qweibull3(p = 0.5, shape = beta, scale = theta, thres = threshold)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      ####################
      ####  Gamma    #####
      ####################
    }  else if (options[["nonNormalDistribution"]] == "gamma") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]){
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- pgamma(q = lsl, shape = beta, scale = theta, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <- qgamma(p = lPercentile, shape = beta, scale = theta)
          x05 <- qgamma(p = 0.5, shape = beta, scale = theta)
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <- pgamma(q = usl, shape = beta, scale = theta, lower.tail = TRUE)
          zUSL <- .pcNormalQuantileFromTails(p2, pgamma(q = usl, shape = beta, scale = theta, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <-   qgamma(p = uPercentile, shape = beta, scale = theta)
          x05 <-   qgamma(p = 0.5, shape = beta, scale = theta)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      ##########################
      ####  Exponential    #####
      ##########################
    } else if (options[["nonNormalDistribution"]] == "exponential") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]){
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <- pexp(q = lsl, rate = 1/theta, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {

          x135 <- qexp(p = lPercentile, rate = 1/theta)
          x05 <-  qexp(p = 0.5, rate = 1/theta)
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <-  pexp(q = usl, rate = 1/theta, lower.tail = TRUE)
          zUSL <- .pcNormalQuantileFromTails(p2, pexp(q = usl, rate = 1/theta, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <-  qexp(p = uPercentile, rate = 1/theta)
          x05 <- qexp(p = 0.5, rate = 1/theta)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      #######################
      ####  Logistic    #####
      #######################
    } else if (options[["nonNormalDistribution"]] == "logistic") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]){
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <-   plogis(q = lsl, location = beta, scale = theta, lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <-  qlogis(p = lPercentile, location = beta, scale = theta)
          x05 <-  qlogis(p = 0.5, location = beta, scale = theta)
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <-  plogis(q = usl, location = beta, scale = theta, lower.tail = TRUE)
          zUSL <- .pcNormalQuantileFromTails(p2, plogis(q = usl, location = beta, scale = theta, lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <- qlogis(p = uPercentile, location = beta, scale = theta)
          x05 <- qlogis(p = 0.5, location = beta, scale = theta)
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
      ###########################
      ####  Log-Logistic    #####
      ###########################
    } else if (options[["nonNormalDistribution"]] == "loglogistic") {
      if (options[["lowerSpecificationLimit"]]  && !options[["lowerSpecificationLimitBoundary"]]){
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p1 <-  flexsurv::pllogis(q = lsl, shape = 1/theta, scale = exp(beta), lower.tail = TRUE)
          zLSL <- qnorm(p1)
          ppl <- -zLSL/3
        } else {
          x135 <-  flexsurv::qllogis(p = lPercentile, shape = 1/theta, scale = exp(beta))
          x05 <-    flexsurv::qllogis(p = 0.5, shape = 1/theta, scale = exp(beta))
          ppl <- (x05 - lsl) / (x05 - x135)
        }
      } else {
        ppl <- NA
      }
      tableDfCurrentStage2[["ppl"]] <- ppl
      if (options[["upperSpecificationLimit"]]  && !options[["upperSpecificationLimitBoundary"]]) {
        if (options[['nonNormalMethod' ]] == "nonConformance") {
          p2 <- flexsurv::pllogis(q = usl, shape = 1/theta, scale = exp(beta), lower.tail = TRUE)
          zUSL <- .pcNormalQuantileFromTails(p2, flexsurv::pllogis(q = usl, shape = 1/theta, scale = exp(beta), lower.tail = FALSE))
          ppu <- zUSL/3
        } else {
          x99 <- flexsurv::qllogis(p = uPercentile, shape = 1/theta, scale = exp(beta))
          x05 <- flexsurv::qllogis(p = 0.5, shape = 1/theta, scale = exp(beta))
          ppu <- (usl - x05) / (x99 - x05)
        }
      } else {
        ppu <- NA
      }
    }
    tableDfCurrentStage2[["ppu"]] <- ppu
    if (options[["upperSpecificationLimit"]] && options[["lowerSpecificationLimit"]] &&
        !(options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])) {
      if (options[['nonNormalMethod' ]] == "nonConformance") {
        pp <- (zUSL - zLSL)/6
      } else {
        pp <- (usl - lsl) / (x99 - x135)
      }
    } else {
      pp <- NA
    }
    tableDfCurrentStage2[["pp"]] <- pp
    ppk <- if (all(is.na(c(ppl, ppu)))) NA else min(c(ppl, ppu), na.rm = T)
    tableDfCurrentStage2[["ppk"]] <- ppk
    }

    if (i == 1 && nStages > 1)
      baseLineDf2 <- tableDfCurrentStage2
    if (i > 1) {
      changeDf2 <- tableDfCurrentStage2 - baseLineDf2
      changeDf2 <- round(changeDf2, .numDecimals)
      changeDf2$stage <- gettextf("Change (%s vs. BL)", stage)
    }
    tableDfCurrentStage2 <- round(tableDfCurrentStage2, .numDecimals)
    if (nStages > 1)
      tableDfCurrentStage2$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf2 <- rbind(tableDf2, tableDfCurrentStage2)
    if (i > 1)
      tableDf2 <- rbind(tableDf2, changeDf2)
  }
  tableList2 <- as.list(tableDf2)
  tableListAllNAIndices <- sapply(tableList2, function(x)all(is.na(x)))
  tableListAllNANames <- names(tableListAllNAIndices)[tableListAllNAIndices]
  nStars <- if (nStages > 1) length(tableList2[["stage"]]) else 1
  for (name in tableListAllNANames)
    tableList2[[name]] <- rep("*", nStars) # This looks better in the table and makes clearer that there is not an error
  table2$setData(tableList2)

  if (returnCapabilityDF) {
    tableNRows <- if (nStages > 1) nStages * 2 - 1 else 1
    formattedTableDf2 <- data.frame(matrix(nrow = tableNRows, ncol = 0))
    if (nStages > 1) {
      formattedStages <- tableList2[["stage"]]
      changeNames <- formattedStages[grep("Change", formattedStages)]
      formattedChangeNames <- unlist(sapply(changeNames, function(x) strsplit(unlist(strsplit(x, "\\("))[2], "\\)"))) # removing the word "Change" and the brackets because it makes the table too big in the report
      formattedStages[grep("Change", formattedStages)] <- formattedChangeNames
      formattedTableDf2[["stage"]] <- formattedStages
    }
    if (options[["lowerSpecificationLimit"]] && options[["upperSpecificationLimit"]])
      formattedTableDf2[["pp"]] <- tableList2[["pp"]]
    if (options[["lowerSpecificationLimit"]])
      formattedTableDf2[["ppl"]] <- tableList2[["ppl"]]
    if (options[["upperSpecificationLimit"]])
      formattedTableDf2[["ppu"]] <- tableList2[["ppu"]]
    formattedTableDf2[["ppk"]] <- tableList2[["ppk"]]
    colnames(formattedTableDf2) <- sourceVector2
    return(formattedTableDf2)
  }

  table3 <- createJaspTable(title = gettextf("Non-conformance statistics"))
  table3$info <- .infoNonConformance()
  if (length(fitErrors))
    table3$addFootnote(paste(fitErrors, collapse = " "))
  table3$addColumnInfo(name = "rowNames", type = "string", title = "")
  if (nStages > 1) {
    table3$transpose <- TRUE
    table3$addFootnote(gettext("Rows titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
  }
  tableList3 <- list()
  rowNames <- c(paste0("ppm < ", lslTitle), paste0("ppm > ", uslTitle), "Total ppm")
  tableNCols <- if (nStages > 1) 4 else 3
  tableDf3 <- data.frame(matrix(nrow = 0, ncol = tableNCols))
  # set once, so a stage whose fit failed (also the last one) does not leave the footnote without a display name
  distname <- switch(options[["nonNormalDistribution"]],
                     "lognormal"           = "log-normal",
                     "weibull"             = "Weibull",
                     "3ParameterLognormal" = "3-parameter-lognormal",
                     "3ParameterWeibull"   = "3-parameter-Weibull",
                     "gamma"               = "gamma",
                     "exponential"         = "exponential",
                     "logistic"            = "logistic",
                     "loglogistic"         = "log-logistic")
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    stageTitle <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    colOvertitle <- if (nStages == 1) "" else stageTitle
    observedColName <- paste0("observed", i) # by stage number: stages can share a label
    expOverallColName <- paste0("expOverall", i)
    table3$addColumnInfo(name = observedColName, type = "integer", title = gettext("Observed"), overtitle = colOvertitle)
    table3$addColumnInfo(name = expOverallColName, type = "integer", title = gettext("Expected total"), overtitle = colOvertitle)

    # Table columns for comparison
    if (i > 1) {
      colOvertitle <- gettextf("Change (%s vs. BL)", stage)
      observedComparisonColName <- paste0("observedComparison", i)
      expOverallComparisonColName <- paste0("expOverallComparison", i)
      table3$addColumnInfo(name = observedComparisonColName, type = "integer", title = gettext("Observed"), overtitle = colOvertitle)
      table3$addColumnInfo(name = expOverallComparisonColName, type = "integer", title = gettext("Expected total"), overtitle = colOvertitle)
    }

    #Calculate performance
    stage <- .qcStageValue(dataset[[stages]], i)
    allData <- na.omit(unlist(dataset[.qcStageRows(dataset[[stages]], i), measurements]))
    n <- length(allData)
    allDataVector <- as.vector(allData)
    beta <- distParameters[[i]]$beta
    theta <- distParameters[[i]]$theta
    if (options[["nonNormalDistribution"]] == "3ParameterLognormal" | options[["nonNormalDistribution"]] == "3ParameterWeibull")
      threshold <- distParameters[[i]]$threshold

    #observed
    if (options[["lowerSpecificationLimit"]]){
      oLSL <- (1e6*length(allDataVector[allDataVector < lsl])) / n
    } else {
      oLSL <- NA
    }
    if (options[["upperSpecificationLimit"]]) {
      oUSL <- (1e6*length(allDataVector[allDataVector > usl])) / n
    } else {
      oUSL <- NA
    }
    oTOT <- sum(c(oLSL, oUSL), na.rm = TRUE)
    observed <- c(oLSL, oUSL, oTOT)

    # expected total
    if (isTRUE(distParameters[[i]]$failed)) {
      expOverall <- c(NA_real_, NA_real_, NA_real_)
    } else {

    #####################
    ####  lognormal #####
    #####################
    if (options[["nonNormalDistribution"]] == "lognormal") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * plnorm(q = lsl, meanlog = beta, sdlog = theta, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * plnorm(q = usl, meanlog = beta, sdlog = theta, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    #####################
    ####  weibull   #####
    #####################
    } else if (options[["nonNormalDistribution"]] == "weibull") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * pweibull(q = lsl, shape = beta, scale = theta, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * pweibull(q = usl, shape = beta, scale = theta, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    ###################################
    ####  3 parameter lognormal   #####
    ###################################
    } else if (options[["nonNormalDistribution"]] == "3ParameterLognormal") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * FAdist::plnorm3(q = lsl, shape = theta, scale = beta, thres = threshold, lower.tail = TRUE) # in this function, shape is theta and scale is beta, which is reverse to convention
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * plnorm(q = usl - threshold, meanlog = beta, sdlog = theta, lower.tail = FALSE) # plnorm3() takes 1 - F for the upper tail, so use plnorm() on the shifted value
      } else {
        eoUSL <- NA
      }
    ###################################
    ####  3 parameter weibull   #####
    ###################################
    } else if (options[["nonNormalDistribution"]] == "3ParameterWeibull") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * FAdist::pweibull3(q = lsl, shape = beta, scale = theta, thres = threshold, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * FAdist::pweibull3(q = usl, shape = beta, scale = theta, thres = threshold, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    #####################
    ####  gamma     #####
    #####################
    } else if (options[["nonNormalDistribution"]] == "gamma") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {

        eoLSL <- 1e6 * pgamma(q = lsl, shape = beta, scale = theta, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * pgamma(q = usl, shape = beta, scale = theta, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    ###########################
    ####  exponential     #####
    ###########################
    } else if (options[["nonNormalDistribution"]] == "exponential") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {

        eoLSL <- 1e6 * pexp(q = lsl, rate = 1/theta, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * pexp(q = usl, rate = 1/theta, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    ########################
    ####  logistic     #####
    ########################
    } else if (options[["nonNormalDistribution"]] == "logistic") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * plogis(q = lsl, location = beta, scale = theta, lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * plogis(q = usl, location = beta, scale = theta, lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    ############################
    ####  Log-logistic     #####
    #############################
    } else if (options[["nonNormalDistribution"]] == "loglogistic") {
      if (options[["lowerSpecificationLimit"]] && !options[["lowerSpecificationLimitBoundary"]]) {
        eoLSL <- 1e6 * flexsurv::pllogis(q = lsl, shape = 1/theta, scale = exp(beta), lower.tail = TRUE)
      } else {
        eoLSL <- NA
      }
      if (options[["upperSpecificationLimit"]] && !options[["upperSpecificationLimitBoundary"]]) {
        eoUSL <- 1e6 * flexsurv::pllogis(q = usl, shape = 1/theta, scale = exp(beta), lower.tail = FALSE)
      } else {
        eoUSL <- NA
      }
    }

    eoTOT <- if (!(options[["lowerSpecificationLimitBoundary"]] && options[["upperSpecificationLimitBoundary"]])) sum(c(eoLSL, eoUSL), na.rm = TRUE) else NA
    expOverall <- c(eoLSL, eoUSL, eoTOT)
    }

    if (i == 1 && nStages > 1) {
      observedBaseline <- observed
      expOverallBaseline <- expOverall
    }
    if (nStages > 1) {
      currentTableDf1 <- data.frame("Stage" = c(stageTitle, "", ""),
                                    "Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = .pcTableFormatNumbers(observed),
                                    "Expected Overall" = .pcTableFormatNumbers(expOverall))

    } else {
      currentTableDf1 <- data.frame("Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = .pcTableFormatNumbers(observed),
                                    "Expected Overall" = .pcTableFormatNumbers(expOverall))
    }

    tableDf3 <- rbind(tableDf3, currentTableDf1)


    if (i > 1) {
      observedComparison <- observed - observedBaseline
      expOverallComparison <- expOverall - expOverallBaseline
      tableList3[[observedComparisonColName]] <- round(observedComparison, nDecimals)
      tableList3[[expOverallComparisonColName]] <- round(expOverallComparison, nDecimals)
      tableList3[[expOverallComparisonColName]][is.na(tableList3[[expOverallComparisonColName]])] <- "*" # This looks better in the table and makes clearer that there is not an error
      tableList3[[observedComparisonColName]][is.na(tableList3[[observedComparisonColName]])] <- "*"

      currentTableDf2 <- data.frame("Stage" = c(gettextf("%s vs. BL", stage),"", "") ,
                                    "Source" = c("ppm < LSL", "ppm > USL", "ppm total"),
                                    "Observed" = round(observedComparison, nDecimals),
                                    "Expected Overall" = round(expOverallComparison, nDecimals))
      tableDf3 <- rbind(tableDf3, currentTableDf2)
    }
    tableList3[[observedColName]] <- round(observed, nDecimals)
    tableList3[[expOverallColName]] <- round(expOverall, nDecimals)
    tableList3[[expOverallColName]][is.na(tableList3[[expOverallColName]])] <- "*" # This looks better in the table and makes clearer that there is not an error
    tableList3[[observedColName]][is.na(tableList3[[observedColName]])] <- "*"
  }

  tableList3[["rowNames"]] <- rowNames

  if(returnPerformanceDF){
    tableDf3ColNames <- if (nStages > 1) c("Stage", "Source", "Observed", "Expected Overall") else c("Source", "Observed", "Expected Overall")
    colnames(tableDf3) <- tableDf3ColNames
    tableDf3$`Expected Overall`[is.na(tableDf3$`Expected Overall`)] <- "*" # This looks better in the table and makes clearer that there is not an error
    tableDf3$Observed[is.na(tableDf3$Observed)] <- "*"
    return(tableDf3)
  }

  # Add remaining footnotes
  if (length(fitErrors))
    footnotes <- paste0(footnotes, paste(fitErrors, collapse = " "), " ")
  footnotes <- paste0(footnotes, gettextf("Calculations based on %s distribution. ", distname))
  if (options[["nonNormalDistribution"]] == "loglogistic")
    footnotes <- paste0(footnotes, gettextf("Location parameter is log-transformed. "))

  # Shape
  if (options[["historicalShape"]] && (options[["nonNormalDistribution"]] == "weibull" || options[["nonNormalDistribution"]] == "3ParameterWeibull" || options[["nonNormalDistribution"]] == "gamma"))
    footnotes <- paste0(footnotes, gettextf("The shape (%1$s) is based on a historical value. ", "\u03B2"))
  # Scale
  if (options[["historicalScale"]] && (options[["nonNormalDistribution"]] == "weibull" || options[["nonNormalDistribution"]] == "3ParameterWeibull"|| options[["nonNormalDistribution"]] == "gamma" || options[["nonNormalDistribution"]] == "exponential" || options[["nonNormalDistribution"]] == "logistic" || options[["nonNormalDistribution"]] == "loglogistic"))
    footnotes <- paste0(footnotes, gettextf("The scale (%1$s) is based on a historical value. ", "\u03B8"))
  # Location
  if (options[["historicalLocation"]] && (options[["nonNormalDistribution"]] == "logistic" || options[["nonNormalDistribution"]] == "loglogistic" ))
    footnotes <- paste0(footnotes, gettext("The location parameter is based on a historical value. "))
  # Log Mean
  if (options[["historicalLogMean"]] && (options[["nonNormalDistribution"]] == "lognormal" || options[["nonNormalDistribution"]] == "3ParameterLognormal"))
    footnotes <- paste0(footnotes, gettextf("The log mean (%1$s) is based on a historical value. ", "\u03BC"))
  # Log Std. Dev.
  if (options[["historicalLogStdDev"]] && (options[["nonNormalDistribution"]] == "lognormal" || options[["nonNormalDistribution"]] == "3ParameterLognormal"))
    footnotes <- paste0(footnotes, gettextf("The log std. dev. (%1$s) is based on a historical value. ", "\u03C3"))
  # Threshold
  if (options[["historicalThreshold"]] && (options[["nonNormalDistribution"]] == "3ParameterWeibull" || options[["nonNormalDistribution"]] == "3ParameterLognormal"))
    footnotes <- paste0(footnotes, gettext("The threshold is based on a historical value. "))

  if (!is.null(footnotes))
    table$addFootnote(footnotes)




  container[["summaryTableNonNormal"]] <- table
  if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])
    table2$addFootnote(gettext("Statistics displayed as * were not calculated because the relevant specification limit is not set or set as boundary."))
  container[["overallCapabilityNonNormal"]] <- table2

  table3$setData(tableList3)
  if (options[["lowerSpecificationLimitBoundary"]] || options[["upperSpecificationLimitBoundary"]])
    table3$addFootnote(gettext("Statistics displayed as * were not calculated because the relevant specification limit is not set or set as boundary."))
  container[["PerformanceNonNormal"]] <- table3
}

# Functions for probability plot section ####

## Containers ####

.qcProbabilityPlotSupportError <- function(distribution) {
  if (distribution %in% c("gamma", "exponential", "logistic", "loglogistic", "3ParameterWeibull", "3ParameterLognormal"))
    return(gettextf("Probability plot and table for %s distribution are not implemented in Quality Control module. Please use the Distributions module.", distribution))
  return(NULL)
}

.qcProbabilityPlotContainer <- function(options, dataset, ready, jaspResults, measurements, stages) {
  if (!options[["probabilityPlot"]] || !is.null(jaspResults[["probabilityContainer"]]))
    return()
  container <- createJaspContainer(gettext("Probability table and plot"))
  container$dependOn(c(
    "probabilityPlot", "probabilityPlotRankMethod", "nullDistribution",
    "probabilityPlotGridLines", "report",
    .qcDataOptionNames()
  ))
  container$position <- 3
  jaspResults[["probabilityContainer"]] <- container

  if (!ready)
    return()
  if (identical(stages, "")) {
    nStages <- 1
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  supportError <- .qcProbabilityPlotSupportError(options[["nullDistribution"]])
  if (!is.null(supportError)) {
    plot <- createJaspPlot(width = 400, height = 400,
                           title = gettext("Probability plot"))
    container[["plot"]] <- plot
    plot$setError(supportError)
    return()
  }

  if (sum(!is.na(dataset[measurements])) < 2) {
    plot <- createJaspPlot(width = 400, height = 400,
                           title = gettext("Probability plot"))
    container[["plot"]] <- plot
    plot$setError(gettextf("Need at least 2 measurements to calculate probability table/plot. %1$i measurement(s) detected.",
                           sum(!is.na(dataset[measurements]))))
    return()
  }
  if (nStages > 1 && .qcAnyStageWithoutMeasurements(dataset, stages, measurements)) {
    plot <- createJaspPlot(width = 400, height = 400,
                           title = gettext("Probability plot"))
    container[["plot"]] <- plot
    plot$setError(gettext("At least one of the stages contains no valid measurements."))
    return()
  }
  .qcProbabilityTable(dataset, options, container, measurements, stages)

  if (is.null(container[["ProbabilityPlot"]]))
    container[["ProbabilityPlot"]]  <- .qcProbabilityPlot(dataset, options, measurements, stages)
}

## Output ####

.qcProbabilityTable <- function(dataset, options, container, measurements, stages) {
  distributionTitle <- switch (options[["nullDistribution"]],
                               "weibull" = "Weibull",
                               "lognormal" = "lognormal",
                               "normal" = "normal")
  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  table <- createJaspTable(title = gettextf("Summary of test against the %1$s distribution", distributionTitle))
  table$info <- gettext("The number of observations, the process's mean, the process's standard deviation, the Anderson-Darling statistic, and the p-value associated with the former.")
  table$position <- 1
  if (nStages > 1) {
    table$addColumnInfo(name = "stage",      	title = gettext("Stage"),  		type = "string")
    table$transpose <- TRUE
  }
  table$addColumnInfo(name = "n",      	title = gettext("N"),  		type = "integer")
  if (options[["nullDistribution"]] == "normal") {
    table$addColumnInfo(name = "mean",  title = gettextf("Mean (%1$s)", "\u03BC"), 				type = "number")
    table$addColumnInfo(name = "sd",    title = gettextf("Std. dev. (%1$s)", "\u03C3"), 	type = "number")
  } else if (options[["nullDistribution"]] == "lognormal") {
    table$addColumnInfo(name = "mean",  title = gettextf("Log mean (%1$s)", "\u03BC"),  		type = "number")
    table$addColumnInfo(name = "sd",    title = gettextf("Log std.dev (%1$s)", "\u03C3"), 	type = "number")
  } else if (options[["nullDistribution"]] == "weibull") {
    table$addColumnInfo(name = "mean",  title = gettextf("Shape (%1$s)", "\u03B2"), 			type = "number")
    table$addColumnInfo(name = "sd",    title = gettextf("Scale (%1$s)", "\u03B8"),        type = "number")
  }
  table$addColumnInfo(name = "ad",     	title = gettext("AD"), type = "integer")
  table$addColumnInfo(name = "p",		title = gettext("<i>p</i>-value"), type = "pvalue")
  table$addFootnote(gettextf("The Anderson-Darling statistic (AD) is calculated against the %1$s distribution.", distributionTitle))
  table$addFootnote(gettextf("Red dotted lines in the probability plot below represent a 95%% confidence interval."))
  if (nStages > 1)
    table$addFootnote(gettext("Columns titled 'Change' concern changes of the respective stage in comparison to baseline (BL)."))
  if (((options[["nullDistribution"]] == "lognormal") || options[["nullDistribution"]] == "weibull"
       || options[["nullDistribution"]] == "3ParameterLognormal"|| options[["nullDistribution"]] == "3ParameterWeibull") &&
      any(na.omit(unlist(dataset[measurements])) < 0)) {
    table$setError(gettext("Dataset contains negative numbers. Not compatible with the selected distribution."))
    container[["probabilityTable"]] <- table
    return()
  }
  domainError <- .qcFitDomainError(options[["nullDistribution"]], unlist(dataset[measurements]))
  if (!is.null(domainError)) {
    table$setError(domainError)
    container[["probabilityTable"]] <- table
    return()
  }
  tableColNames <- c("mean", "sd", "n", "ad", "p")
  if (nStages > 1)
    tableColNames <- c("stage", tableColNames)
  tableDf <- data.frame(matrix(ncol = length(tableColNames), nrow = 0))
  colnames(tableDf) <- tableColNames
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    values <- as.vector(na.omit(unlist(dataCurrentStage[measurements]))) # distribution fitting function complains if this is not explicitly a vector

    if (options[["nullDistribution"]] == "normal") {
      meanx   <- mean(values)
      sdx     <- sd(values)
      test    <- goftest::ad.test(x = values, "norm", mean = meanx, sd = sdx)
    } else if (options[["nullDistribution"]] == "lognormal") {
      fit    <- try(EnvStats::elnorm(values))
      if (jaspBase::isTryError(fit)) {
        table$setError(.extractErrorMessage(fit))
        container[["probabilityTable"]] <- table
        return()
      }
      meanx  <- fit$parameters[1]
      sdx    <- fit$parameters[2]
      test   <- goftest::ad.test(x = values, "plnorm", meanlog = meanx, sdlog = sdx)
    } else if (options[["nullDistribution"]] == "weibull") {
      fit    <- try(.distributionParameters(values, distribution = "weibull", fix.arg = NULL))
      if (jaspBase::isTryError(fit)) {
        table$setError(.extractErrorMessage(fit))
        container[["probabilityTable"]] <- table
        return()
      }
      meanx  <- fit[["beta"]]  # shape
      sdx    <- fit[["theta"]] # scale
      test   <- goftest::ad.test(x = values, "pweibull", shape = meanx, scale = sdx)
    }
    n      <- length(values)
    ad     <- test$statistic
    p      <- if (options[["nullDistribution"]] == "weibull") .qcAndersonDarlingPValueWeibull(ad, n) else .qcAndersonDarlingPValueNormal(ad, n)
    tableDfCurrentStage <- data.frame(mean = meanx, sd = sdx, n = n, ad = round(ad, .numDecimals), p = round(p, .numDecimals))
    if (i == 1 && nStages > 1)
      baseLineDf <- tableDfCurrentStage
    if (i > 1) {
      changeDf <- tableDfCurrentStage - baseLineDf
      changeDf$stage <- gettextf("Change (%s vs. BL)", stage)
      # Differences in p-value or AD are not interesting
      changeDf$p <- "-"
      changeDf$ad <- "-"
    }
    if(nStages > 1)
      tableDfCurrentStage$stage <- if (i == 1) gettextf("%s (BL)", stage) else as.character(stage)
    tableDf <- rbind(tableDf, tableDfCurrentStage)
    if (i > 1)
      tableDf <- rbind(tableDf, changeDf)
  }
  tableList <- as.list(tableDf)
  table$setData(tableList)
  container[["probabilityTable"]] <- table
}

# Anderson-Darling p-value for a normal fit with estimated mean and sd (D'Agostino & Stephens, 1986, Table 4.9),
# based on the modified statistic adStar; every branch tests adStar. As in nortest::ad.test, the p-value is capped at
# its value for adStar = 10, because the quadratic in the exponent rises again for very large adStar (p > 1 from ~300).
.qcAndersonDarlingPValueNormal <- function(ad, n) {
  adStar <- ad * (1 + (0.75/n) + (2.25/(n^2)))
  if (adStar >= 10) {
    3.7e-24
  } else if (adStar >= 0.6) {
    exp(1.2937 - (5.709 * adStar) + 0.0186 * (adStar^2))
  } else if (adStar > 0.34) {
    exp(0.9177 - (4.279 * adStar) - 1.38 * (adStar^2))
  } else if (adStar > 0.2) {
    1 - exp(-8.318 + (42.796 * adStar) - 59.938 * (adStar^2))
  } else {
    1 - exp(-13.436 + (101.14 * adStar) - 223.73 * (adStar^2))      #Jaentschi & Bolboaca (2018)
  }
}

# Anderson-Darling p-value for a Weibull fit with estimated shape and scale. The null distribution of the statistic
# does not depend on the true parameters; D'Agostino & Stephens (1986, Table 4.17) give the modified statistic
# A2 * (1 + 0.2 / sqrt(n)), whose distribution hardly depends on n. Its upper-tail points below are the pooled quantiles
# of a Monte Carlo study (500000 Weibull samples with maximum-likelihood fits for each of n = 10, 20, 40, 100); they agree
# with the published 0.25 to 0.01 points to within 0.02, but give p < .05 in 5.0 instead of 5.5% of samples.
# Recipe: x <- rweibull(n, 3, 2); fit shape and scale by maximum likelihood; A2 = -n - mean((2i - 1) * (log(u_i) + log(1 - u_(n+1-i))))
# with u the sorted pweibull(x, shape, scale); adStar = A2 * (1 + 0.2 / sqrt(n)); points = quantile(adStar, 1 - levels) over the
# 2e6 pooled values (the null distribution does not depend on the true shape and scale).
# The p-value is interpolated log-linearly between the points and extrapolated along the first and last segment
# (an exponential tail, as for the normal case), capped at 1.
.qcAndersonDarlingPValueWeibull <- function(ad, n) {
  levels <- c(0.9, 0.75, 0.5, 0.25, 0.10, 0.05, 0.025, 0.01, 0.005, 0.001)
  points <- c(0.206, 0.265, 0.356, 0.488, 0.651, 0.772, 0.893, 1.053, 1.174, 1.454)
  adStar <- ad * (1 + 0.2/sqrt(n))
  segment <- min(max(findInterval(adStar, points), 1), length(points) - 1)
  slope  <- diff(log(levels))[segment] / diff(points)[segment]
  min(1, exp(log(levels[segment]) + slope * (adStar - points[segment])))
}

.qcProbabilityPlot <- function(dataset, options, measurements = NULL, stages) {
  distributionTitle <- switch (options[["nullDistribution"]],
                               "weibull" = "Weibull",
                               "lognormal" = "lognormal",
                               "normal" = "normal")
  # calculating plot dimensions based on number of stages
  if (identical(stages, "")) {
    nStages <- 1
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  nCol <- if (nStages > 1) 2 else 1
  nRow <- ceiling(nStages/2)
  plotWidth <- nCol * 600
  plotHeight <- nRow * 600
  plot <- createJaspPlot(width = plotWidth, height = plotHeight,
                         title = gettextf("Probability plot against %1$s distribution", distributionTitle))
  plot$info <- gettext("Plots the data against a theoretical distribution in such a way that the plotted points should form approximately a straight line.")
  if (((options[["nullDistribution"]] == "lognormal") || options[["nullDistribution"]] == "weibull"
       || options[["nullDistribution"]] == "3ParameterLognormal"|| options[["nullDistribution"]] == "3ParameterWeibull") &&
      any(na.omit(unlist(dataset[measurements])) < 0)) {
    plot$setError(gettext("Dataset contains negative numbers. Not compatible with the selected distribution."))
    return(plot)
  }

  plotList <- try(.qcProbabilityPlotObject(options, dataset, measurements, stages))
  if (jaspBase::isTryError(plotList)) {
    plot$setError(plotList[1])
    return(plot)
  }
  # Preserve the empty grid cell for both static and interactive plots.
  if (nStages > 1 && nStages %% 2 != 0)
    plotList[nStages + 1] <- list(NULL)
  plotMat <- matrix(plotList, ncol = nCol, nrow = nRow, byrow = TRUE)
  plot$plotObject <- jaspGraphs::ggMatrixPlot(plotMat)
  return(plot)
}

# stepScale: typical size of each parameter. The finite-difference steps of the Hessian are 0.001, or 1% of stepScale
# for parameters of size 0.01 or less: a fixed step of 0.001 crosses sigma = 0 when the data vary on the order of 0.001
.qcObservedVarcov <- function(logdensity, X, parms, mle, stepScale) {
  mle <- unlist(mle)

  if (!all(parms %in% names(mle))) {
    if (length(mle) != length(parms))
      stop(gettext("Could not compute variance-covariance matrix: parameter vector has unexpected length."), call. = FALSE)

    names(mle) <- parms
  }

  mle <- as.numeric(mle[parms])
  names(mle) <- parms

  negLogLik <- function(theta) {
    names(theta) <- parms
    env <- list2env(c(as.list(theta), list(x = X)), parent = baseenv())
    ll <- eval(logdensity, envir = env)
    -sum(ll)
  }

  hessian <- stats::optimHess(par = mle, fn = negLogLik, control = list(ndeps = ifelse(stepScale > 0.01, 0.001, 0.01 * stepScale)))

  if (anyNA(hessian) || any(!is.finite(hessian)))
    stop(gettext("Could not compute variance-covariance matrix: Hessian contains invalid values."), call. = FALSE)

  varcov <- solve(hessian)
  dimnames(varcov) <- list(parms, parms)

  list(varcov = varcov)
}

# Inverse observed information of the Weibull log-likelihood at (shape, scale), in closed form. A finite-difference
# Hessian needs steps that are small relative to the width of the likelihood; in the scale that width is about
# scale / (shape * sqrt(n)), so data that vary little relative to their location (high shape) need steps no fixed
# size provides.
.qcWeibullObservedVarcov <- function(data, shape, scale) {
  n      <- length(data)
  z      <- data / scale
  zShape <- z^shape
  logZ   <- log(z)
  crossInformation <- (n - sum(zShape) - shape * sum(zShape * logZ)) / scale
  information <- matrix(c(n / shape^2 + sum(zShape * logZ^2), crossInformation,
                          crossInformation, shape * ((shape + 1) * sum(zShape) - n) / scale / scale), nrow = 2)

  invalidMessage <- gettext("Could not compute variance-covariance matrix: Hessian contains invalid values.")
  if (!all(is.finite(information)) || any(diag(information) <= 0))
    stop(invalidMessage, call. = FALSE)

  # The scale and shape entries differ by a factor of about shape^4 / scale^2, which makes solve() report a singular
  # matrix for small units or a high shape (from a shape of about 1e4 for a scale of 1); inverting the correlation
  # form depends only on the correlation of the estimates.
  inverseSd <- 1 / sqrt(diag(information))
  scaling <- outer(inverseSd, inverseSd)
  correlation <- information * scaling
  if (abs(correlation[1, 2]) >= 1) # not positive definite, so there are no valid variances
    stop(invalidMessage, call. = FALSE)

  varcov <- solve(correlation) * scaling
  dimnames(varcov) <- list(c("shape", "scale"), c("shape", "scale"))

  list(varcov = varcov)
}

.qcProbabilityPlotObject <- function(options, dataset, measurements, stages) {
  supportError <- .qcProbabilityPlotSupportError(options[["nullDistribution"]])
  if (!is.null(supportError))
    stop(supportError, call. = FALSE)

  domainError <- .qcFitDomainError(options[["nullDistribution"]], unlist(dataset[measurements]))
  if (!is.null(domainError))
    stop(domainError, call. = FALSE)

  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  plotList <- list()
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    dataCurrentStage <- as.vector(na.omit(unlist(dataCurrentStage[measurements])))
    dataCurrentStage <- dataCurrentStage[order(dataCurrentStage)]
    n <- length(dataCurrentStage)

    # Method for rank
    Rank_funs <- matrix(list(.qcPpMedian, .qcPpMean, .qcPpKmModif, .qcPpKm), ncol = 1,
                        dimnames = list(c("bernard", "herdJohnson", "hazen", "kaplanMeier"), c("p")), byrow = TRUE)

    rankByUser <- options[["probabilityPlotRankMethod"]]
    p <- Rank_funs[[rankByUser, 'p']](dataCurrentStage)

    # Functions for computing y
    y_funs <- matrix(list(qnorm,qnorm,.qcWeibull), ncol = 1,
                     dimnames = list(c("normal", "lognormal", "weibull"), c('y')), byrow = TRUE)

    DisByUser <- options[["nullDistribution"]]

    yTransform <- y_funs[[DisByUser, 'y']]
    y <- yTransform(p)

    # Quantities
    pSeq <- seq(0.001, 0.999, 0.001)

    # Initialize variance variables (used for confidence band computation)
    varMu <- varSigma <- covarMuSigma <- NA
    varmeanlog <- varsdlog <- covarSS <- NA
    varShape <- varScale <- NA
    percentileLower <- percentileUpper <- NA
    hasConfidenceBands <- TRUE

    # Computing according to the distribution
    if (options[["nullDistribution"]] == "normal") {
      lpdf <- quote(-log(sigma) - 0.5 / sigma ^ 2 * (x - mu) ^ 2)
      # finite-difference Hessian on standardized data, so that the steps fit any spread (small or large std. dev.);
      # the (co)variances of mu and sigma scale with spread^2
      center <- mean(dataCurrentStage)
      spread <- .qcSpread(dataCurrentStage)
      matrix <- try(.qcObservedVarcov(logdensity = lpdf, X = (dataCurrentStage - center) / spread, parms = c("mu", "sigma"),
                                     mle = c(0, sd(dataCurrentStage) / spread), stepScale = c(1, sd(dataCurrentStage) / spread)))
      # Gracefully handle confidence band computation failure
      if (jaspBase::isTryError(matrix)) {
        hasConfidenceBands <- FALSE
        varMu <- NA
        varSigma <- NA
        covarMuSigma <- NA
      } else {
        varMu <- matrix$varcov[1, 1] * spread^2
        varSigma <- matrix$varcov[2,2] * spread^2
        covarMuSigma <- matrix$varcov[1, 2] * spread^2
      }
      zp <- qnorm(p = pSeq)
      zalpha <- qnorm(0.975)
      percentileEstimate <- mean(dataCurrentStage) + zp * sd(dataCurrentStage)
      if (hasConfidenceBands) {
        varPercentile <- varMu + zp^2 * varSigma + 2*zp * covarMuSigma
        percentileLower <- percentileEstimate - zalpha * sqrt(varPercentile)
        percentileUpper <- percentileEstimate + zalpha * sqrt(varPercentile)
      }
    } else if (options[["nullDistribution"]] == "lognormal") {
      fit <- try(EnvStats::elnorm(dataCurrentStage))
      if (jaspBase::isTryError(fit)) {
        stop(gettext("Fitting lognormal distribution failed, most likely because the observed distribution of the data are very far away from the selected distribution, please try one that describes your data more closely."), call. = FALSE)
      }
      meanlog <- as.numeric(fit$parameters[1])
      sdlog <- as.numeric(fit$parameters[2])
      lpdf <- quote(log(1/(sqrt(2*pi)*x*sdlog) * exp(-(log(x)- meanlog)^2/(2*sdlog^2))))
      # finite-difference Hessian on exp(standardized log data), so that the steps fit any sdlog;
      # the (co)variances of meanlog and sdlog scale with spread^2
      center <- mean(log(dataCurrentStage))
      spread <- .qcSpread(log(dataCurrentStage))
      matrix <- try(.qcObservedVarcov(logdensity = lpdf, X = exp((log(dataCurrentStage) - center) / spread), parms = c("meanlog", "sdlog"),
                                     mle = c((meanlog - center) / spread, sdlog / spread), stepScale = c(1, sdlog / spread)))
      # Gracefully handle confidence band computation failure
      if (jaspBase::isTryError(matrix)) {
        hasConfidenceBands <- FALSE
        varmeanlog <- NA
        varsdlog <- NA
        covarSS <- NA
      } else {
        varmeanlog <- matrix$varcov[1, 1] * spread^2
        varsdlog <- matrix$varcov[2,2] * spread^2
        covarSS <- matrix$varcov[1, 2] * spread^2
      }
      zp <- qnorm(p = pSeq)
      zalpha <- qnorm(0.975)
      percentileEstimate <- exp(meanlog + zp*sdlog)
      if (hasConfidenceBands) {
        varPercentile <- percentileEstimate^2*( varmeanlog+zp^2*varsdlog + 2*zp * covarSS)
        percentileLower <- exp( log(percentileEstimate) - zalpha * (sqrt(varPercentile)/percentileEstimate))
        percentileUpper <- exp(log(percentileEstimate) + zalpha * (sqrt(varPercentile)/percentileEstimate))
      }
      dataCurrentStage <- log(dataCurrentStage)
      percentileEstimate <- log(percentileEstimate)
      percentileLower <- log(percentileLower)
      percentileUpper <- log(percentileUpper)
    } else if (options[["nullDistribution"]] == "weibull") {
      fit_Weibull <- try(.distributionParameters(dataCurrentStage, distribution = "weibull", fix.arg = NULL))
      if (jaspBase::isTryError(fit_Weibull)) {
        stop(gettext("Fitting Weibull distribution failed, most likely because the observed distribution of the data are very far away from the selected distribution, please try one that describes your data more closely."), call. = FALSE)
      }
      shape <- as.numeric(fit_Weibull[["beta"]])
      scale <- as.numeric(fit_Weibull[["theta"]])
      matrix <- try(.qcWeibullObservedVarcov(dataCurrentStage, shape, scale))
      # Gracefully handle confidence band computation failure
      if (jaspBase::isTryError(matrix)) {
        hasConfidenceBands <- FALSE
        varShape <- NA
        varScale <- NA
        covarSS <- NA
      } else {
        varShape <- matrix$varcov[1,1]
        varScale <- matrix$varcov[2,2]
        covarSS <- matrix$varcov[1,2]
      }
      zp <- log(-1*log(1-pSeq))
      zalpha <- qnorm(0.975) # normal critical value for log percentile (delta method), not the Weibull axis transform
      percentileEstimate <- scale * (- log(1 - pSeq))^(1/shape)
      if (hasConfidenceBands) {
        varPercentile <- (percentileEstimate^2 / scale^2) * varScale + (percentileEstimate^2/shape^4)*zp^2*varShape - 2*((zp*percentileEstimate^2) / (scale * shape^2))*covarSS
        percentileLower <- exp(log(percentileEstimate) - zalpha * (sqrt(varPercentile)/percentileEstimate))
        percentileUpper <- exp(log(percentileEstimate) + zalpha * (sqrt(varPercentile)/percentileEstimate))
      }
      dataCurrentStage <- log(dataCurrentStage)
      percentileEstimate <- log(percentileEstimate)
      percentileLower <- log(percentileLower)
      percentileUpper <- log(percentileUpper)
    }
    data1 <- data.frame(x = dataCurrentStage, y = y)
    lineData <- data.frame(zp = zp, percentileEstimate = percentileEstimate)
    if (hasConfidenceBands) {
      bandData <- data.frame(zp = zp, percentileLower = percentileLower, percentileUpper = percentileUpper)
    }
    xAxis <- .qcProbabilityPlotXAxis(dataCurrentStage, logarithmic = DisByUser != "normal", decimals = .numDecimals)
    yLabels <- c(0.1, 1, 5, seq(10, 90, 10), 95, 99, 99.9)
    yBreaks <- yTransform(yLabels / 100)
    # Keep extreme observations even when they fall outside the labelled percentages.
    yLimits <- range(yBreaks, y)
    p <- ggplot2::ggplot() +
      ggplot2::geom_line(data = lineData, ggplot2::aes(y = zp, x = percentileEstimate), na.rm = TRUE) +
      jaspGraphs::geom_point(data = data1, ggplot2::aes(x = x, y = y), na.rm = TRUE)

    if (options[["probabilityPlotGridLines"]])
      p <- p + ggplot2::theme(panel.grid.major = ggplot2::element_line(color = "lightgray"))
    if (nStages > 1)
      p <- p + ggplot2::ggtitle(stage) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
    # Add confidence bands only if variance-covariance computation succeeded
    if (hasConfidenceBands) {
      p <- p + ggplot2::geom_line(data = bandData, ggplot2::aes(y = zp, x = percentileLower), col = "darkred",
                                  linetype = "dashed", na.rm = TRUE) +
        ggplot2::geom_line(data = bandData, ggplot2::aes(y = zp, x = percentileUpper), col = "darkred",
                           linetype = "dashed", na.rm = TRUE)
    }
    p <- p +
      ggplot2::scale_x_continuous(gettext("Measurement"), breaks = xAxis$breaks, limits = xAxis$limits,
                                  labels = xAxis$labels) +
      ggplot2::scale_y_continuous(gettext("Percent"), breaks = yBreaks, limits = yLimits, labels = yLabels) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()
    # The rightmost label is centred at the end of the axis and can extend beyond the panel.
    lastLabelChars <- nchar(tail(xAxis$labels, 1L))
    if (lastLabelChars > 6L) {
      halfLabelWidth <- lastLabelChars * jaspGraphs::getGraphOption("fontsize") / 4
      p <- p + ggplot2::theme(plot.margin = ggplot2::margin(r = halfLabelWidth))
    }
    plotList[[i]] <- p
  }
  return(plotList)
}

.qcPpMedian <- function(x) {
  x <- x[order(x)]
  n <- length(x)
  i <- rank(x)
  p <- (i - 0.3) / (n + 0.4)
  return(p)
}

.qcPpMean <- function(x) {
  x <- x[order(x)]
  n <- length(x)
  i <- rank(x)
  p <- (i) / (n + 1)
  return(p)
}

.qcPpKmModif <- function(x,i,n) {
  x <- x[order(x)]
  n <- length(x)
  i <- rank(x)
  p <- (i - 0.5) / (n)
  return(p)
}

.qcPpKm <- function(x) {
  x <- x[order(x)]
  n <- length(x)
  i <- rank(x)
  p <- (i) / (n)
  # A unique largest observation gets p = 1, which has no finite plotting position. Place it at 90% of the distance
  # between the prior p (0 if n = 1) and 1, i.e. (n - 0.1) / n without ties. A tied maximum has an average rank below
  # n, so p < 1 and nothing changes.
  isLargest    <- p == 1
  pPrior       <- max(0, p[!isLargest])
  p[isLargest] <- pPrior + 0.9 * (1 - pPrior)
  return(p)
}

.qcWeibull <- function(p) {
  return(log(-log(1 - p)))
}

# Keep the usual precision unless distinct tick values would have the same label.
.qcProbabilityTickLabels <- function(values, decimals) {
  labels <- .controlChartLabelValue(values, decimals)
  distinct <- !duplicated(values)
  if (!anyDuplicated(labels[distinct]))
    return(labels)

  # Seventeen significant digits distinguish any two finite double-precision values.
  for (digits in 4:17) {
    labels <- sprintf("%.*g", digits, values)
    if (!anyDuplicated(labels[distinct]))
      break
  }
  return(labels)
}

.qcProbabilityPlotXAxis <- function(x, logarithmic, decimals) {
  if (logarithmic) {
    # x is on the log scale: choose round ticks on the measurement scale (pretty breaks of log(x) gave e.g. 2.718, 3.32)
    breaks <- .qcLogAxisBreaks(exp(x))
    # the ticks that bracket the data can lie far beyond it on the log scale, so keep the ticks within (or close to) the
    # data; the limits always include the data, so no value is dropped by a rounding error of exp/log
    dataRange <- range(x, na.rm = TRUE)
    margin <- 0.15 * diff(dataRange) + 1e-9 # a bracketing tick this close to the data is kept, so the axis line reaches it
    inside <- log(breaks) >= dataRange[1] - margin & log(breaks) <= dataRange[2] + margin
    if (sum(inside) >= 2L)
      breaks <- breaks[inside]
    labels <- .qcProbabilityTickLabels(breaks, decimals)
    limits <- range(log(breaks), dataRange)
    # equally spaced ticks bunch up at the top of a log axis: leave out a tick whose label would touch the previous one
    # (the axis is taken to hold about 40 characters, as in the smaller report panels)
    charWidth <- diff(limits) / 40
    keep <- 1L
    for (i in seq_along(breaks)[-1L]) {
      last <- keep[length(keep)]
      if (log(breaks[i]) - log(breaks[last]) >= charWidth * ((nchar(labels[i]) + nchar(labels[last])) / 2 + 1))
        keep <- c(keep, i)
    }
    return(list(breaks = log(breaks[keep]), labels = labels[keep], limits = limits))
  }
  breaks <- jaspGraphs::getPrettyAxisBreaks(x)
  labels <- .qcProbabilityTickLabels(breaks, decimals)
  if (length(labels) > 4L && any(nchar(labels) > 9L)) {
    breaks <- jaspGraphs::getPrettyAxisBreaks(x, n = 3)
    labels <- .qcProbabilityTickLabels(breaks, decimals)
  }
  return(list(breaks = breaks, labels = labels, limits = range(breaks)))
}

# Round positive ticks that cover the (positive) values, for an axis drawn on the log scale: pretty, equally spaced
# values when the data lie within a factor 10, otherwise 1, 2, 5 per decade (only the powers of 10 for many decades).
.qcLogAxisBreaks <- function(values) {
  # shrink the range by a rounding error, so that data on a round value (e.g. 10 after exp(log(10))) end on that tick
  dataRange <- range(values[is.finite(values) & values > 0]) * c(1 + 1e-9, 1 - 1e-9)
  oneTwoFive <- function(decades) sort(as.vector(outer(c(1, 2, 5), 10^decades)))
  candidates <- oneTwoFive(seq(floor(log10(dataRange[1])) - 1, ceiling(log10(dataRange[2]))))
  if (dataRange[2] / dataRange[1] <= 10) {
    breaks <- pretty(dataRange)
    breaks <- breaks[breaks > 0]
    if (min(breaks) > dataRange[1]) # pretty() started at 0: begin at the round value below the data instead
      breaks <- c(max(candidates[candidates <= dataRange[1]]), breaks)
    return(breaks)
  }
  breaks <- candidates[candidates >= max(candidates[candidates <= dataRange[1]]) &
                       candidates <= min(candidates[candidates >= dataRange[2]])]
  if (length(breaks) > 8L) {
    decades <- seq(floor(log10(dataRange[1])), ceiling(log10(dataRange[2])))
    breaks <- 10^decades
    if (length(breaks) > 8L)
      breaks <- 10^decades[seq(1, length(decades), by = 2)]
    if (max(breaks) < dataRange[2])
      breaks <- c(breaks, max(breaks) * 100)
  }
  return(breaks)
}

# Functions for distribution plot section ####

.qcDistributionPlot <- function(options, dataset, ready, jaspResults, measurements, stages) {

  if(!options[["histogram"]] || !is.null(jaspResults[["histogram"]]))
    return()

  if (!ready) {
    plot <- createJaspPlot(title = gettext("Histogram"), width = 600, height = 400)
    plot$dependOn(c(
      "histogram", "histogramDensityLine", "histogramBinNumber",
      "report", "nullDistribution", "histogramBinBoundaryDirection",
      .qcDataOptionNames()
    ))
    jaspResults[["histogram"]] <- plot
    return()
  }

  # calculating plot dimensions based on number of stages
  if (identical(stages, "")) {
    nStages <- 1
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  nCol <- if (nStages > 1) 2 else 1
  nRow <- ceiling(nStages/2)
  plotWidth <- nCol * 600
  plotHeight <- nRow * 400
  plot <- createJaspPlot(title = gettext("Histogram"), width = plotWidth, height = plotHeight)
  plot$info <- gettext("Plots the frequency of the values in classes. A histogram is a graphical representation of data points organized into user-specified ranges. Similar in appearance to a bar graph, the histogram condenses a data series into an easily interpreted visual by taking many data points and grouping them into logical classes or bins.")
  plot$dependOn(c(
    "histogram", "histogramDensityLine", "histogramBinNumber",
    "report", "nullDistribution", "histogramBinBoundaryDirection",
    .qcDataOptionNames()
  ))
  plot$position <- 2
  jaspResults[["histogram"]] <- plot

  if (sum(!is.na(dataset[measurements])) < 1) {
    plot$setError(gettext("No valid measurements detected."))
    return()
  }
  if (sum(!is.na(dataset[measurements])) < 2 && options[["histogramDensityLine"]]) {
    plot$setError(gettextf("Need at least 2 measurements to fit distribution. %1$i measurement(s) detected.",
                           sum(!is.na(dataset[measurements]))))
    return()
  }
  if (options[["histogramDensityLine"]] && (options[['nullDistribution']]  == "weibull" || options[['nullDistribution']]  == "lognormal"
                                            || options[["nullDistribution"]] == "3ParameterLognormal"|| options[["nullDistribution"]] == "3ParameterWeibull") &&
      (any(na.omit(unlist(dataset[measurements])) < 0))) {
    plot$setError(gettext("Dataset contains negative numbers. Could not overlay the selected distribution."))
    return()
  }
  if (nStages > 1 && .qcAnyStageWithoutMeasurements(dataset, stages, measurements)) {
    plot$setError(gettext("At least one of the stages contains no valid measurements."))
    return()
  }
  plotList <- try(.qcDistributionPlotObject(options, dataset, measurements, stages))
  if (jaspBase::isTryError(plotList)) {
    plot$setError(.extractErrorMessage(plotList))
    return()
  }
  # Preserve the empty grid cell for both static and interactive plots.
  if (nStages > 1 && nStages %% 2 != 0)
    plotList[nStages + 1] <- list(NULL)
  plotMat <- matrix(plotList, ncol = nCol, nrow = nRow, byrow = TRUE)
  plot$plotObject <- jaspGraphs::ggMatrixPlot(plotMat)
}

.qcDistributionPlotObject <- function(options, dataset, measurements, stages) {
  if (identical(stages, "")) {
    nStages <- 1
    dataset[["stage"]] <- 1
    stages <- "stage"
  } else if (!identical(stages, "")) {
    nStages <- .qcNumberOfStages(dataset[[stages]])
  }
  plotList <- list()
  for (i in seq_len(nStages)) {
    stage <- .qcStageValue(dataset[[stages]], i)
    dataCurrentStage <- dataset[.qcStageRows(dataset[[stages]], i), ][!names(dataset) %in% stages]
    dataCurrentStage <- as.vector(na.omit(unlist(dataCurrentStage[, measurements]))) # the distribution fitting functions complain if this is not explicitly a vector
    nBins <- options[["histogramBinNumber"]]
    n <- length(dataCurrentStage)
    df <- data.frame(measurements = dataCurrentStage)
    h <- hist(dataCurrentStage, plot = FALSE, breaks = nBins)
    binWidth <- (h$breaks[2] - h$breaks[1])
    freqs <- h$counts
    yLabels <- jaspGraphs::getPrettyAxisBreaks(c(0, freqs, max(freqs) + 5))
    yBreaks <- yLabels / (n * binWidth)
    yLimits <- range(yBreaks)
    xBreaks <- jaspGraphs::getPrettyAxisBreaks(c(h$breaks, dataCurrentStage), min.n = 4)
    xLimits <- range(xBreaks)

    p <- ggplot2::ggplot() +
      ggplot2::geom_histogram(data = df, mapping = ggplot2::aes(y =..density.., x = measurements), closed = options[["histogramBinBoundaryDirection"]],
                              fill = "grey", col = "black", linewidth = .7, binwidth = binWidth, center = binWidth/2, na.rm = TRUE) +
      ggplot2::scale_x_continuous(name = gettext("Measurement"), breaks = xBreaks, limits = xLimits) +
      ggplot2::scale_y_continuous(name =  gettext("Counts"), labels = yLabels, breaks = yBreaks, limits = yLimits) +
      jaspGraphs::themeJaspRaw() + jaspGraphs::geom_rangeframe()
    if (nStages > 1)
      p <- p + ggplot2::ggtitle(stage) + ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))

    if (options[["histogramDensityLine"]]) {
      # x-grid for the density curve drawn via geom_line (plotly-compatible, unlike stat_function)
      xGrid <- seq(xLimits[1], xLimits[2], length.out = 512)
      densDf <- NULL
      if (options[['nullDistribution']]  == "normal") {
        densDf <- .qcDensityCurveData(dnorm, list(mean = mean(dataCurrentStage), sd = sd(dataCurrentStage)), xGrid, "normalDist")
        legendLabel <- gettext("Normal dist.")
      } else if (options[['nullDistribution']]  == "weibull") {
        fit_Weibull <- .distributionParameters(dataCurrentStage, distribution = "weibull", fix.arg = NULL)
        shape <- fit_Weibull[["beta"]]
        scale <- fit_Weibull[["theta"]]
        densDf <- .qcDensityCurveData(dweibull, list(shape = shape, scale = scale), xGrid, "weibullDist")
        legendLabel <- gettext("Weibull dist.")
      } else if(options[['nullDistribution']]  == "lognormal") {
        fit_Lnorm    <- .distributionParameters(dataCurrentStage, distribution = "lognormal", fix.arg = NULL)
        meanlog  <- fit_Lnorm[["beta"]]
        sdlog    <- fit_Lnorm[["theta"]]
        densDf <- .qcDensityCurveData(dlnorm, list(meanlog = meanlog, sdlog = sdlog), xGrid, "lognormallDist")
        legendLabel <- gettext("Log-normal dist.")
      } else if(options[['nullDistribution']]  == "gamma") {
        fitGamma <- .distributionParameters(dataCurrentStage, distribution = "gamma", fix.arg = NULL)
        shape <- fitGamma[["beta"]]
        scale <- fitGamma[["theta"]]
        densDf <- .qcDensityCurveData(dgamma, list(shape = shape, scale = scale), xGrid, "gammaDist")
        legendLabel <- gettext("Gamma dist.")
      } else if(options[['nullDistribution']]  == "exponential") {
        fitExp <- .distributionParameters(dataCurrentStage, distribution = "exponential", fix.arg = NULL)
        rate <- 1/fitExp[["theta"]]
        densDf <- .qcDensityCurveData(dexp, list(rate = rate), xGrid, "exponentialDist")
        legendLabel <- gettext("Exponential dist.")
      } else if(options[['nullDistribution']]  == "logistic") {
        fitLogis <- .distributionParameters(dataCurrentStage, distribution = "logistic", fix.arg = NULL)
        location <- fitLogis[["beta"]]
        scale <- fitLogis[["theta"]]
        densDf <- .qcDensityCurveData(dlogis, list(location = location, scale = scale), xGrid, "logisticDist")
        legendLabel <- gettext("Logistic dist.")
      } else if(options[['nullDistribution']]  == "loglogistic") {
        fitLoglogis <- .distributionParameters(dataCurrentStage, distribution = "loglogistic", fix.arg = NULL)
        shape <- 1/fitLoglogis[["theta"]]
        scale <- exp(fitLoglogis[["beta"]])
        densDf <- .qcDensityCurveData(flexsurv::dllogis, list(shape = shape, scale = scale), xGrid, "loglogisticDist")
        legendLabel <- gettext("Log-logistic dist.")
      } else if (options[['nullDistribution']]  == "3ParameterWeibull") {
        fit3Weibull <- .distributionParameters(dataCurrentStage, distribution = "3ParameterWeibull", fix.arg = NULL)
        shape <- fit3Weibull[["beta"]]
        scale <- fit3Weibull[["theta"]]
        threshold <- fit3Weibull[["threshold"]]
        densDf <- .qcDensityCurveData(FAdist::dweibull3, list(shape = shape, scale = scale, thres = threshold), xGrid, "3ParamweibullDist")
        legendLabel <- gettext("3-parameter Weibull dist.")
      } else if (options[['nullDistribution']]  == "3ParameterLognormal") {
        fit3lnorm <- .distributionParameters(dataCurrentStage, distribution = "3ParameterLognormal", fix.arg = NULL)
        meanlog <- fit3lnorm[["beta"]]
        sdlog <- fit3lnorm[["theta"]]
        threshold <- fit3lnorm[["threshold"]]
        densDf <- .qcDensityCurveData(EnvStats::dlnorm3, list(meanlog = meanlog, sdlog = sdlog, threshold = threshold), xGrid, "3ParamLogNormalDist")
        legendLabel <- gettext("3-parameter\nlog-normal dist.")
      }

      if (!is.null(densDf))
        p <- p + ggplot2::geom_line(data = densDf, mapping = ggplot2::aes(x = x, y = y, color = curve),
                                    linewidth = 1, na.rm = TRUE)
      p <- p + ggplot2::scale_color_manual("", values = "dodgerblue", labels = legendLabel) +
        ggplot2::theme(legend.position = "right")
    }
    plotList[[i]] <- p
  }
  return(plotList)
}

# Standard normal quantile z with pnorm(z) = pBelow = 1 - pAbove, taken from the smaller tail: the other tail
# probability can round to 1 (e.g. P(X <= USL) of a highly capable process), which would give an infinite z
.pcNormalQuantileFromTails <- function(pBelow, pAbove) {
  if (isTRUE(pAbove < pBelow)) qnorm(pAbove, lower.tail = FALSE) else qnorm(pBelow)
}

.pcTableFormatNumbers <- function(number) {

  if (is.null(number))
    return(number)

  if (all(is.na(number)))
    return(rep(NA, length(number)))

  output <- formatC(number, format = "f", digits = .numDecimals)
  output <- sub("\\.?0+$", "", output)
  if (anyNA(number))
    output[is.na(number)] <- NA

  return(output)
}


# helper functions for transforms ----

.qcTransformData <- function(dataset, measurements, options) {
  # we need to append a unique id for each row in a wide format
  # so that we can do pivot_longer -> pivot_wider

  # save any possible columns that might be next to grouping and measurements
  extra <- dplyr::select(dataset, -tidyr::all_of(measurements))

  # then add a column which IDs the measurements
  dataset[["id"]] <- seq_len(nrow(dataset))

  # and finally convert to long
  dataset <- tidyr::pivot_longer(dataset, tidyr::all_of(measurements))

  x <- dataset[["value"]]
  # each row is one subgroup: Box-Cox (auto) pools the variation within subgroups;
  # with subgroup size 1 (individuals) there is no grouping, so the overall variation is used
  group <- if (length(measurements) > 1) as.factor(dataset[["id"]]) else NULL
  lambda <- options[["dataTransformationLambda"]]
  shift <- options[["dataTransformationShift"]]
  method <- options[["dataTransformationMethod"]]
  ca <- options[["dataTransformationContinuityAdjustment"]]

  dataset[["value"]] <- switch(
    options[["dataTransformation"]],
    boxCox = .qcBoxCoxKeepOrder(jaspBase::BoxCox(x, lambda=lambda, shift=shift, continuityAdjustment=ca), lambda=lambda, continuityAdjustment=ca),
    boxCoxAuto = {
      y <- jaspBase::BoxCoxAuto(x, predictor=group, shift=shift, method=method, continuityAdjustment=ca)
      .qcBoxCoxKeepOrder(y, lambda=attr(y, "lambda"), continuityAdjustment=ca)
    },
    yeoJohnson = jaspBase::YeoJohnson(x, lambda=lambda),
    yeoJohnsonAuto = jaspBase::YeoJohnsonAuto(x),
    johnson = jaspBase::Johnson(x)
  )

  # some auto-transformations return meta-info about the applied transform
  attr <- attributes(dataset[["value"]])
  attributes(dataset[["value"]]) <- NULL

  # reshape back to wider format and remove the id col
  dataset <- tidyr::pivot_wider(dataset, values_from="value", names_from="name", id_cols="id")
  dataset[["id"]] <- NULL
  dataset <- as.data.frame(dataset)
  # return extra columns
  dataset <- cbind(dataset, extra)

  return(list(dataset=dataset, parameters=attr))
}


.qcTransformSpecs <- function(options, parameters) {
  # lower and upper specification specs + target value transformed
  specs <- list()

  if(options[["lowerSpecificationLimit"]]) specs <- c(specs, options["lowerSpecificationLimitValue"])
  if(options[["upperSpecificationLimit"]]) specs <- c(specs, options["upperSpecificationLimitValue"])
  if(options[["target"]]) specs <- c(specs, options["targetValue"])

  specs <- unlist(specs)

  if (length(specs) == 0L) return(list())

  specNames <- names(specs)

  if (options[["dataTransformation"]] %in% c("boxCox", "boxCoxAuto")) {
    shift <- options[["dataTransformationShift"]]
    lambda <- if(options[["dataTransformation"]] == "boxCox") options[["dataTransformationLambda"]] else parameters[["lambda"]]
    if (any(specs + shift <= 0))
      stop(gettextf("Some specification limits or target value are outside of the support of the Box-Cox transform. The lower bound of the Box-Cox transform is -shift (%1$f).", -shift))

    ca <- options[["dataTransformationContinuityAdjustment"]]
    specs <- .qcBoxCoxKeepOrder(jaspBase::BoxCox(specs, lambda=lambda, shift=shift, continuityAdjustment=ca), lambda=lambda, continuityAdjustment=ca)
  } else if(options[["dataTransformation"]] %in% c("yeoJohnson", "yeoJohnsonAuto")) {
    lambda <- if(options[["dataTransformation"]] == "yeoJohnson") options[["dataTransformationLambda"]] else parameters[["lambda"]]
    specs <- jaspBase::YeoJohnson(specs, lambda=lambda)
  } else if (options[["dataTransformation"]] == "johnson") {
    args <- parameters[["params"]]
    args[["x"]] <- specs

    # check for errors (invalid bounds)
    # there might be some corrections for these cases but I could not find proper references except for documentation of other software.
    # so for now we will just throw an error...
    if (parameters[["type"]] == "sb") { # bounded between epsilon and epsilon+lambda
      min <- args[["epsilon"]]
      max <- args[["epsilon"]] + args[["lambda"]]

      if (any(specs <= min) || any(specs >= max))
        stop(gettextf("Some specification limits or target value are outside of the support of the Johnson (SB) transform. The bounds of the transform were identified to between %1$f and %2$f.", min, max))
    } else if(parameters[["type"]] == "sl") { # bounded from below by epsilon
      min <- args[["epsilon"]]

      if (any(specs <= min))
        stop(gettextf("Some specification limits or target value are outside of the support of the Johnson (SL) transform. The lower bound of the transform was identified as %1$f.", min))
    }

    #TODO: export these functions from jaspBase
    specs <- switch(
      parameters[["type"]],
      sb = with(data=args, gamma + eta * log((x - epsilon) / (lambda + epsilon - x))),
      sl = with(data=args, gamma + eta * log(x - epsilon)),
      su = with(data=args, gamma + eta * asinh((x - epsilon) / lambda))
    )
  }

  names(specs) <- specNames

  return(as.list(specs))
}

.qcBoxCoxKeepOrder <- function(y, lambda, continuityAdjustment) {
  # without the continuity adjustment, y = x^lambda is decreasing for lambda < 0, which would swap the roles of
  # the lower and upper specification limits; negating keeps the order (as (x^lambda - 1) / lambda does)
  if (lambda < 0 && !continuityAdjustment)
    y <- -y
  return(y)
}

.qcFillTransformOutput <- function(container, options, parameters) {
  container[["formula"]] <- .qcTransformFormula(options, parameters)
  container[["table"]] <- .qcTransformTable(options, parameters)
}

.qcTransformFormula <- function(options, parameters) {
  if (options[["dataTransformation"]] %in% c("boxCox", "boxCoxAuto")) {
    name <- "Box-Cox"
    shift <- options[["dataTransformationShift"]]
    lambda <- if(options[["dataTransformation"]] == "boxCox") options[["dataTransformationLambda"]] else parameters[["lambda"]]

    if (shift == 0) {
      if (lambda == 0) {
        formula <- r"(y = \ln(x))"
      } else if (!options[["dataTransformationContinuityAdjustment"]] && lambda < 0) {
        formula <- r"(y = -x^\lambda)"
      } else if (!options[["dataTransformationContinuityAdjustment"]]) {
        formula <- r"(y = x^\lambda)"
      } else {
        formula <- r"(y = \frac{x^\lambda - 1}{\lambda})"
      }
    } else {
      if (lambda == 0) {
        formula <- r"(y = \ln(x + \text{shift}))"
      } else if (!options[["dataTransformationContinuityAdjustment"]] && lambda < 0) {
        formula <- r"(y = -(x+\text{shift})^\lambda)"
      } else if (!options[["dataTransformationContinuityAdjustment"]]) {
        formula <- r"(y = (x+\text{shift})^\lambda)"
      } else {
        formula <- r"(y = \frac{(x+\text{shift})^\lambda - 1}{\lambda})"
      }
    }

  } else if (options[["dataTransformation"]] %in% c("yeoJohnson", "yeoJohnsonAuto")) {
    name <- "Yeo-Johnson"

    formula <-
      r"(
      y =
      \begin{cases}
        ((x+1)^\lambda-1)/\lambda                      &  \text{if }\lambda \neq 0, x \geq 0 \\
        \ln(x + 1)                                     &  \text{if }\lambda =    0, x \geq 0 \\
        -((-x + 1)^{(2-\lambda)} - 1) / (2 - \lambda)  &  \text{if }\lambda \neq 2, x <    0 \\
        -\ln(-x + 1)                                   &  \text{if }\lambda =    2, x <    0
      \end{cases}
      )"

  } else if (options[["dataTransformation"]] == "johnson") {
    formula <- switch(
      parameters[["type"]],
      "sb" = r"(y = \gamma + \eta \ln \frac{x-\epsilon}{\lambda + \epsilon - x})",
      "sl" = r"(y = \gamma + \eta \ln (x-\epsilon))",
      "su" = r"(y = \gamma + \eta \sinh^{-1} \frac{x-\epsilon}{\lambda})"
    )
    name <- switch(
      parameters[["type"]],
      "sb" = "Johnson (SB)",
      "sl" = "Johnson (SL)",
      "su" = "Johnson (SU)"
    )
  }

  formula <- mathExpression(formula, inline=FALSE)

  intro <- gettextf("The measurements, specification limits and target value were transformed using the %s transformation, with the following formula,", name)

  html <- createJaspHtml(title="", text = paste(intro, formula, sep="</br>"))

  return(html)
}


.qcTransformTable <- function(options, parameters) {
  table <- createJaspTable(title = gettext("Parameters of the transform"))
  table$addColumnInfo(name = "par",   title = gettext("Parameter"), type = "string")
  table$addColumnInfo(name = "value", title = gettext("Value"),     type = "number"  )

  if (options[["dataTransformation"]] %in% c("boxCox", "boxCoxAuto") && options[["dataTransformationShift"]]!=0)
    table$addRows(list(par="shift", value=options[["dataTransformationShift"]]))


  if (options[["dataTransformation"]] %in% c("boxCox", "yeoJohnson")) {
    table$addRows(list(par=mathExpression("\\lambda"), value=options[["dataTransformationLambda"]]))

  } else if (options[["dataTransformation"]] %in% c("boxCoxAuto", "yeoJohnsonAuto")) {
    table$addRows(list(par=mathExpression("\\lambda"), value=parameters[["lambda"]]), rowNames = "lambda")
    table$addFootnote(gettext("Estimated from data"), rowNames = "lambda", colNames = "value")

  } else if (options[["dataTransformation"]] == "johnson") {
    if (parameters[["type"]] %in% c("sb", "su")) {
      pars <- mathExpression(c("\\eta", "\\gamma", "\\lambda", "\\epsilon"))
      vals <- c(parameters[["params"]][c("eta", "gamma", "lambda", "epsilon")])
    } else if (parameters[["type"]] == "sl") {
      pars <- mathExpression(c("\\eta", "\\gamma", "\\epsilon"))
      vals <- c(parameters[["params"]][c("eta", "gamma", "epsilon")])
    }

    table$setData(list(par=pars, value=vals))

    table$addFootnote(gettext("All values estimated from data"), colNames = "value")
  }
  return(table)
}

.qcDataOptionNames <- function() {
  dependencies <- c("dataFormat",
                    "measurementLongFormat", "subgroup","stagesLongFormat",
                    "measurementsWideFormat", "stagesWideFormat",
                    "subgroupSizeType", "groupingVariable", "groupingVariableMethod",
                    "subgroupSizeUnequal", "fixedSubgroupSizeValue", "manualSubgroupSizeValue",
                    "dataTransformation", "dataTransformationShift", "dataTransformationLambda",
                    "dataTransformationMethod",
                    "dataTransformationLambdaLower", "dataTransformationLambdaUpper",
                    "dataTransformationContinuityAdjustment",
                    "lowerSpecificationLimit", "lowerSpecificationLimitValue",
                    "target", "targetValue",
                    "upperSpecificationLimit", "upperSpecificationLimitValue")
  return(dependencies)
}

.qcReportOptionNames <- function() {
  dependencies <- c("report", "reportMetaData", "reportTitle", "reportTitleText",
                    "reportLocation", "reportLocationText", "reportLine", "reportLineText",
                    "reportMachine", "reportMachineText", "reportVariable", "reportVariableText",
                    "reportProcess", "reportProcessText", "reportDate", "reportDateText",
                    "reportReportedBy", "reportReportedByText", "reportConclusion",
                    "reportConclusionText", "reportProcessStability", "reportProcessCapabilityPlot",
                    "reportProbabilityPlot", "reportProcessCapabilityTables")

  return(dependencies)
}

.qcWithinProcessValid <- function(options) {
  # within process results make sense only for selected transforms:
  # - none,
  # - those that have only fixed parameters (Box-Cox and Yeo-Johnson with manually fixed params)
  # - Box-Cox auto (normalizes within groups, not across groups)
  return(options[["dataTransformation"]] %in% c("none", "boxCox", "boxCoxAuto", "yeoJohnson"))
}


# Help texts (shown in the help of the analysis through the `info` of the output elements)
.infoProcessSummary <- function() {
  gettext("Only displayed if one or both specification limits are filled in. Produces a table of statistics consisting of the lower specification limit, target, upper specification limit, sample size, overall average, overall (total) standard deviation, and the within (subgroup) standard deviation. The within standard deviation is estimated according to the selected method (R-bar, S-bar, or Pooled). The pooled standard deviation is a common default for capability analysis and is the most efficient estimate of the within-subgroup variation, especially for larger or unequal subgroups.")
}

.infoCapabilityWithin <- function() {
  paste(
    gettext("The Cp and its confidence interval, CpL, CpU, and Cpk and its confidence interval."),
    gettext("Process capability is determined by the variation that comes from common causes. It generally represents the best (potential) performance of the process. This is demonstrated when the process is being operated in a state of statistical control regardless of the specifications [1]."),
    gettext("The capability index Cp compares the process capability to the maximum allowable variation as indicated by the tolerance. Cp is not impacted by the process location. This index can be calculated only for bilateral (two-sided) tolerances; it has no meaning for the one-sided situation (unilateral tolerance, with only one specification limit)."),
    gettext("The capability index Cpk takes the process location as well as the capability into account. Cpk will always be less than or equal to Cp. Z (ST) is equal to 3 * Cpk and corresponds to the distance of the process mean to the nearest bound in standard deviation units. Z.bench (ST) is the short-term sigma level computed from the total expected defect probability across both specification limits (based on the within standard deviation), i.e., the standard normal quantile of one minus that probability. It equals Z (ST) only for one-sided tolerances; for two-sided tolerances it is smaller because both tails contribute."),
    gettext("Note: capability study reports contain meaningless numbers if processes are not in a state of statistical control."),
    sep = "\n\n"
  )
}

.infoPerformanceTotal <- function() {
  paste(
    gettext("The Pp and its confidence interval, PpL, PpU, Ppk and its confidence interval, and Cpm and its confidence interval."),
    gettext("Process performance is the overall output of the process and how it relates to the requirements (defined by specifications)."),
    gettext("The performance index Pp compares the process performance to the maximum allowable variation as indicated by the tolerance [1]. Pp is not impacted by the process location. This index can be calculated only for bilateral (two-sided) tolerances; it has no meaning for the one-sided situation (unilateral tolerance, with only one specification limit)."),
    gettext("The performance index Ppk takes the process location as well as the performance into account. Ppk will always be less than or equal to Pp. Z (LT) is equal to 3 * Ppk and corresponds to the distance of the process mean to the nearest bound in standard deviation units. Z.bench (LT) is the long-term sigma level computed from the total expected defect probability across both specification limits (based on the overall standard deviation), i.e., the standard normal quantile of one minus that probability. It equals Z (LT) only for one-sided tolerances; for two-sided tolerances it is smaller because both tails contribute."),
    gettext("The Cpm index indicates how well the process can produce within specifications. Its calculation is similar to Cp, except that the standard deviation is calculated using the target value instead of the mean. The larger the Cpm, the more likely the process will produce output that meets specifications and is close to the target value."),
    sep = "\n\n"
  )
}

.infoNonConformance <- function() {
  paste(
    gettext("The observed ppm outside the specification limits, and the expected ppm outside the specification limits based on the overall standard deviation and on the within standard deviation."),
    paste0("- ", c(
      gettext("ppm < LSL for observed performance is the actual number of parts per million (ppm) that have measurements that are less than the lower specification limit (LSL)."),
      gettext("ppm > USL for observed performance is the actual number of parts per million (ppm) that have measurements that are greater than the upper specification limit (USL)."),
      gettext("ppm total for observed performance is the actual number of parts per million (ppm) that have measurements that are outside the specification limits. ppm total equals the sum of ppm < LSL and ppm > USL."),
      gettext("ppm < LSL for expected overall performance is the expected number of parts per million (ppm) that have measurements that are less than the lower specification limit (LSL). Expected overall performance values are calculated using the overall standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the overall process distribution is less than LSL."),
      gettext("ppm > USL for expected overall performance is the expected number of parts per million (ppm) that have measurements that are greater than the upper specification limit (USL). Expected overall performance values are calculated using the overall standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the overall process distribution is greater than USL."),
      gettext("ppm total for expected overall performance is the expected number of parts per million (ppm) that are outside the specification limits. Expected overall performance values are calculated using the overall standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the overall process distribution is outside the specification limits."),
      gettext("ppm < LSL for expected within performance is the expected number of parts per million (ppm) that have measurements that are less than the lower specification limit (LSL). Expected within performance values are calculated using the within-subgroup standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the within-subgroup process distribution is less than LSL."),
      gettext("ppm > USL for expected within performance is the expected number of parts per million (ppm) that have measurements that are greater than the upper specification limit (USL). Expected within performance values are calculated using the within-subgroup standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the within-subgroup process distribution is greater than USL."),
      gettext("ppm total for expected within performance is the expected number of parts per million (ppm) that are outside the specification limits. Expected within performance values are calculated using the within-subgroup standard deviation. It is 1,000,000 times the probability that the measurement of a randomly selected part from the within-subgroup process distribution is outside the specification limits.")
    ), collapse = "\n"),
    sep = "\n"
  )
}
