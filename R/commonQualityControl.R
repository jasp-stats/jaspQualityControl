
# imports from packages
#' @importFrom jaspBase createJaspContainer createJaspPlot createJaspState createJaspTable createJaspHtml
#' createJaspColumn .extractErrorMessage .hasErrors isTryError .readDataSetToEnd .quitAnalysis gsubInteractionSymbol mathExpression
#' %setOrRetrieve%


#############################################################
## Common functions for plots ###############################
#############################################################
# Long format with manual subgroup size: drop measurements without a stage while keeping the row positions that define the
# subgroups. Each subgroup gets its first non-missing stage; subgroups without any stage are removed as a whole.
.removeObservationsWithoutStageManualSubgroups <- function(dataset, measurements, stages, subgroupSize) {
  subgroupId        <- ceiling(seq_len(nrow(dataset)) / subgroupSize)
  stageMissing      <- is.na(dataset[[stages]])
  rowsWithStage     <- which(!stageMissing)
  firstRowWithStage <- rowsWithStage[!duplicated(subgroupId[rowsWithStage])]
  dataset[[measurements]][stageMissing] <- NA
  dataset[[stages]] <- dataset[[stages]][firstRowWithStage[match(subgroupId, subgroupId[firstRowWithStage])]]
  return(dataset[!is.na(dataset[[stages]]), , drop = FALSE])
}

# Empty rows after the last measurement (e.g. below a measurement column that is shorter than the other columns)
# are not data: with a manual subgroup size or in wide format they would become empty subgroups at the end of the chart.
# Rows that still name a stage or an axis label are kept (an empty stage or a labelled empty subgroup is shown), and
# missing values inside the data are kept, so the subgroups formed by row position do not shift.
.qcRemoveTrailingEmptyRows <- function(dataset, measurements, labelColumns = character()) {
  labelColumns <- labelColumns[labelColumns != "" & labelColumns %in% names(dataset)]
  hasContent   <- rowSums(!is.na(dataset[, measurements, drop = FALSE])) > 0
  for (column in labelColumns)
    hasContent <- hasContent | (!is.na(dataset[[column]]) & as.character(dataset[[column]]) != "")
  if (!any(hasContent)) # nothing to keep: leave the data to the existing checks
    return(dataset)
  return(dataset[seq_len(max(which(hasContent))), , drop = FALSE])
}

.reshapeSubgroupDataLongToWide <- function(dataset,
                                           measurements,
                                           stages = "",
                                           subgroupVariable = "",
                                           subgroupSizeType = c("manual", "groupingVariable"),
                                           manualSubgroupSizeValue = 5,
                                           subgroupVariableMethod = c("sameLabel", "newLabel")) {
  subgroupSizeType <- match.arg(subgroupSizeType)
  # Rearrange data if not already wide format (one group per row)
  # if subgroup size is set manual, use that. Else determine subgroup size from largest level in subgroups variable
  if (subgroupSizeType == "manual") {
    k <- manualSubgroupSizeValue
    if (stages != "") {
      # Only take the first stage of each subgroup, to avoid multiple stages being defined
      stagesPerSubgroup <- dataset[[stages]][seq(1, length(dataset[[stages]]), k)]
    }
    # fill up with NA to allow all subgroup sizes
    if(length(dataset[[measurements]]) %% k != 0) {
      rest <- length(dataset[[measurements]]) %% k
      dataset_expanded <- c(dataset[[measurements]], rep(NA, k - rest))
      dataset <- as.data.frame(matrix(dataset_expanded, ncol = k, byrow = TRUE))
    } else {
      dataset <- as.data.frame(matrix(dataset[[measurements]], ncol = k, byrow = TRUE))
    }
    measurements <- colnames(dataset)
    axisLabels <- ""
    xAxisTitle <- gettext("Sample")
    if (stages != "") {
      dataset[[stages]] <- stagesPerSubgroup
    }
  } else if (subgroupSizeType == "groupingVariable") {
    subgroupVariableMethod <- match.arg(subgroupVariableMethod)
    subgroups <- dataset[[subgroupVariable]]
    subgroups <- na.omit(subgroups)
    if (subgroupVariableMethod == "sameLabel") {
      if (stages != "") {
        # Only take the first defined stage of each subgroup, to avoid multiple stages being defined
        stagesPerSubgroup <- dataset[[stages]][match(unique(subgroups), subgroups)]
      }
      # add sequence of occurence to allow pivot_wider
      occurenceVector <- with(dataset, ave(seq_along(subgroups), subgroups, FUN = seq_along))
      dataset$occurence <- occurenceVector
      # transform into one group per row
      dataset <- tidyr::pivot_wider(data = dataset[c(measurements, subgroupVariable, "occurence")],
                                    values_from = tidyr::all_of(measurements), names_from = occurence)
    } else if (subgroupVariableMethod == "newLabel") {
      runLengthVector <- rle(as.character(subgroups))
      occurenceVector <- c(unlist(sapply(runLengthVector$lengths, seq_len)))
      idVector <- seq_len(length(runLengthVector$lengths))
      newSubgroupsPosition <- cumsum(runLengthVector$lengths) - (runLengthVector$lengths - 1)
      subgroupVector <- subgroups[newSubgroupsPosition]
      if (stages != "") {
        # Only take the first defined stage of each subgroup, to avoid multiple stages being defined
        stagesPerSubgroup <- dataset[[stages]][newSubgroupsPosition]
      }

      dataset$occurence <- occurenceVector
      dataset$identifier <- c(unlist(sapply(idVector, function(x) rep(idVector[x], runLengthVector$lengths[x]))))
      dataset <- tidyr::pivot_wider(data = dataset[c(measurements, "identifier", "occurence")],
                                    values_from = tidyr::all_of(measurements), names_from = occurence)
      dataset <- dataset[ ,colnames(dataset) != "identifier"]
      dataset[[subgroupVariable]] <- subgroupVector
    }
    # arrange into dataframe
    dataset <- as.data.frame(dataset)
    measurements <- as.character(unique(occurenceVector))
    axisLabels <- dataset[[subgroupVariable]]
    xAxisTitle <- subgroupVariable
    if (stages != ""){
      dataset[[stages]] <- stagesPerSubgroup
    }
  }
  return(list(dataset = dataset,
              measurements = measurements,
              axisLabels = axisLabels,
              xAxisTitle = xAxisTitle))
}

# Stages are periods: a new stage starts at each change of the stage value (as Minitab's "with each new value"),
# so a recurring value (A, B, A) gives three stages in row order, two of them labelled A.
# Returns the stage number of each row (subgroup). runs = FALSE pools all rows with the same value into one stage,
# numbered in order of first appearance (used for the operators in Gauge R&R).
.qcStageIndex <- function(stageValues, runs = TRUE) {
  stageValues <- as.character(stageValues)
  if (!runs)
    return(match(stageValues, unique(stageValues)))
  n <- length(stageValues)
  if (n < 2)
    return(rep(1L, n))
  changed  <- stageValues[-1] != stageValues[-n]
  naChange <- is.na(changed) # a missing stage value is a stage of its own
  changed[naChange] <- xor(is.na(stageValues[-1]), is.na(stageValues[-n]))[naChange]
  cumsum(c(TRUE, changed))
}

.qcNumberOfStages <- function(stageValues) {
  length(unique(.qcStageIndex(stageValues)))
}

.qcStageRows <- function(stageValues, i) {
  which(.qcStageIndex(stageValues) == i)
}

# the stage value (label) of stage i
.qcStageValue <- function(stageValues, i) {
  stageValues[.qcStageRows(stageValues, i)[1]]
}

.qcAnyStageWithoutMeasurements <- function(dataset, stages, measurements) {
  hasMeasurements <- rowSums(!is.na(dataset[measurements])) > 0
  !all(seq_len(.qcNumberOfStages(dataset[[stages]])) %in% .qcStageIndex(dataset[[stages]])[hasMeasurements])
}

# With stages pooled by value (stagesAsRuns = FALSE), .controlChart() plots the stages one after another, in order
# of first appearance, so the axis and table labels (one per subgroup, in data order) must follow that order as well.
.qcLabelsInStageOrder <- function(labels, stageValues) {
  if (identical(labels, "")) # no labels
    return(labels)
  stopifnot(length(labels) == length(stageValues)) # one label per subgroup (row)
  labels[order(factor(stageValues, levels = unique(stageValues)))]
}

.qcReport <- function(text = NULL, # a string or vector of strings,
                      plots, # a list of ggplots. If the plots should stay on top of each other, use a nested list.
                      tables = NULL, # a list of dataframes. If tables should be in the same plot, use a nested list.
                      textMaxRows = 5,
                      tableTitles = "", # a list with the same layout as the tables list
                      reportTitle = "",
                      tableSize = 6) {
  lengthAllElements <- length(plots) + length(tables) + (!is.null(text)) + sum(!sapply(plots, ggplot2::is.ggplot)) # length of plots, tables, one for the text and addition tables of nested plots
  lengthAllElements <- if (lengthAllElements %% 2 != 0) lengthAllElements + 1 else lengthAllElements # always need even number
  lengthAllElements <- if (any(!sapply(plots, ggplot2::is.ggplot)) && lengthAllElements < 3) 4 else lengthAllElements # edge case if only a nested plot is given
  plotList <- list()
  plotList[1:lengthAllElements] <- NA
  if (!is.null(text))
    plotList[[2]] <- .ggplotWithText(text = text, maxRows = textMaxRows)
  for (i in seq_along(plots)) {
    currentPlot <- plots[[i]]
    if (ggplot2::is.ggplot(currentPlot)) {
      plotPos <- min(.indicesOfNAinList(plotList)) # smallest empty index
      plotList[[plotPos]] <- currentPlot
    } else { # it should be a list of ggplots
      plot1pos <- min(.indicesOfNAinList(plotList)) # smallest empty index
      plotList[[plot1pos]] <- currentPlot[[1]]
      plotList[[plot1pos + 2]] <- currentPlot[[2]] # plus two, so it's always below plot 1
    }
  }
  for (j in seq_along(tables)) {
    currentTable <- tables[[j]]
    currentTitle <- if (!identical(tableTitles, "")) tableTitles[[j]] else ""
    tablePlot <- .ggplotTable(currentTable, currentTitle, tableSize)
    tablePos <- min(.indicesOfNAinList(plotList)) # smallest empty index
    plotList[[tablePos]] <- tablePlot
  }

  plotList <- matrix(plotList, ncol = 2, byrow = TRUE)
  topLabel <- if (!identical(reportTitle, "")) c("", reportTitle) else NULL
  if (!identical(reportTitle, "") && all(is.na(plotList[,2])))
    topLabel <- c(reportTitle, "")

  # If there are still NA in the list, fill them with empty plots
  indicesRemainingNA <- .indicesOfNAinList(plotList)
  if (!is.null(indicesRemainingNA)) {
    for (k in indicesRemainingNA)
      plotList[[k]] <- .qcEmptyPanel()
  }

  plot <- jaspGraphs::ggMatrixPlot(plotList = plotList, topLabels = topLabel)
  return(plot)
}

# An empty panel for matrix plots. It needs a (blank) layer: a ggplot without layers gives an empty plotly
# subplot that plotly::subplot() drops, so the interactive version of the whole matrix plot fails.
.qcEmptyPanel <- function() {
  ggplot2::ggplot(data.frame(x = 0, y = 0), ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_blank() +
    ggplot2::theme_void()
}

.indicesOfNAinList <- function(list) {
  nElements <- length(list)
  indices <- c()
  for (i in seq_len(nElements)) {
    currentElement <- list[i]
    if (is.na(currentElement))
      indices <- c(indices, i)
  }
  return(indices)
}

# a chart that failed with a data error is shown on a report as its title and error message, so the other report elements remain
.qcReportErrorPanel <- function(chartTitle, errorMessage) {
  text <- c(chartTitle, strwrap(errorMessage, width = 60))
  return(.ggplotWithText(text = text, maxRows = max(8, length(text))))
}

.ggplotWithText <- function(text, maxRows = 5) {
  nText <- length(text)
  annotation <- data.frame(x = rep(0, nText), y = (maxRows:1)[1:nText], label = text)
  p <- ggplot2::ggplot() + ggplot2::theme_void() +
    ggplot2::annotate("rect", xmin = -.05, xmax = 1.05, ymin = 1 - .5, ymax = maxRows + .5, fill = 'lightgray', col = "black", linewidth = .7) +
    ggplot2::geom_text(data=annotation, ggplot2::aes(x = x, y = y, label = label), size = 6, hjust = 0) +
    ggplot2::scale_x_continuous(limits = c(-.05, 1.05)) +
    ggplot2::scale_y_continuous(limits = c(1 - .5,  maxRows + .5))
  return(p)
}

.ggplotTable <- function(tableObject, titles = "", tableSize = 6) {
  if (!is.data.frame(tableObject)) { # then it should be a list
    nTables <- length(tableObject)
    df <- data.frame(matrix(ncol = 3, nrow = 0))
    colnames(df) <- c("x", "y", "tb")
    tibble <- tibble::as_tibble(df)
    titleDf <- data.frame(matrix(ncol = 3, nrow = 0))
    colnames(titleDf) <- c("x", "y", "label")
    for (i in seq_along(tableObject)) {
      yPosTable <- if (i == 1) 1 else as.numeric(tibble[i-1,2]) - .08 - nrow(tableObject[[i - 1]]) * .08
      if (!identical(titles, "")) {
        yPosTitle <- yPosTable
        yPosTable <- yPosTable - .08 # distance between table and title
        titleDf <- rbind(titleDf, data.frame(x = 0, y = yPosTitle, label = titles[[i]]))
      }
      tibble <- rbind(tibble, tibble::tibble("x" = 0, "y" = yPosTable, tb = tableObject[i]))
    }
  } else {
    yPosTitle <- 1
    if (!identical(titles, "")) {
      titleDf <- data.frame(x = 0, y = 1 , label = titles)
      yPosTitle <- yPosTitle - .08
    }
    tibble <- tibble::tibble(x = 0, y = yPosTitle, tb = list(tableObject))

  }
  p <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggpp::geom_table(data = tibble, ggplot2::aes(x = x, y = y, label = tb),
                     table.colnames = TRUE, size = tableSize, hjust = 0, vjust = 1) +
    ggplot2::scale_x_continuous(limits = c(0, 1)) +
    ggplot2::scale_y_continuous(limits = c(0, 1))
  if (!identical(titles, ""))
    p <- p + ggplot2::geom_text(titleDf, mapping = ggplot2::aes(x = x, y = y, label = label), hjust = 0, size = 7, vjust = 1)
  return(p)
}


ggplotTable <- function(dataframe, displayColNames = FALSE){
  df <- tibble::tibble(dataframe)
  p <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggpp::geom_table(data = data.frame(x = 1, y = 1), ggplot2::aes(x = x, y = y), label = list(df),
                     table.colnames = displayColNames, size = 7)

  return(p)
}

# deprecated function for calculating out-of-control rules
# TODO: Can be deleted once it is removed in the attributes charts, the final place where it is used.
NelsonLaws <- function(data, allsix = FALSE, chart = "i", xLabels = NULL) {

  # Adjust Rules to SKF
  pars <- Rspc::SetParameters()
  pars$Rule2$nPoints = 7
  pars$Rule3$nPoints = 7
  pars$Rule3$convention = "minitab"
  pars$Rule4$convention = "minitab"

  #Evaluate all rules
  if (allsix) {
    # the zone tests need the (constant) limits
    lcl <- ifelse(is.nan(data$limits[1,1]) || is.na(data$limits[1,1]), NA, data$limits[1,1])
    ucl <- ifelse(is.nan(data$limits[1,2])  || is.na(data$limits[1,2]), NA, data$limits[1,2])
    warnings <- Rspc::EvaluateRules(x = data$statistics, type = chart, lcl = lcl, ucl = ucl, cl = data$center[1], parRules = pars,
                                    whichRules = c(1:3,5,7:8))
  } else {
    # Tests 2 and 3 need only the centre line. Test 1 uses each subgroup's own limits, which vary with unequal
    # subgroup sizes.
    warnings <- Rspc::EvaluateRules(x = data$statistics, type = chart, cl = data$center[1], parRules = pars, whichRules = 1:3)
    warnings[["Rule1"]] <- as.numeric((data$statistics > data$limits[, 2] | data$statistics < data$limits[, 1]) %in% TRUE)
  }

  # the names R1-R8 follow the test numbers (Nelson's numbering, as in Rspc): only tests 1, 2, 3, 5, 7 and 8 are evaluated
  if (allsix) {
    if (length(xLabels) == 0) {
      Rules <- list(R1 = which(warnings[,2] == 1),
                    R2 = which(warnings[,3] == 1),
                    R3 = which(warnings[,4] == 1),
                    R5 = which(warnings[,5] == 1),
                    R7 = which(warnings[,6] == 1),
                    R8 = which(warnings[,7] == 1))
    }
    else {
      Rules <- list(R1 = xLabels[which(warnings[,2] == 1)],
                    R2 = xLabels[which(warnings[,3] == 1)],
                    R3 = xLabels[which(warnings[,4] == 1)],
                    R5 = xLabels[which(warnings[,5] == 1)],
                    R7 = xLabels[which(warnings[,6] == 1)],
                    R8 = xLabels[which(warnings[,7] == 1)])
    }
    red_points = apply(warnings[,-1], 1, sum) > 0
  }
  else {
    if (length(xLabels) == 0) {
      Rules <- list(R1 = which(warnings[,2] == 1),
                    R2 = which(warnings[,3] == 1),
                    R3 = which(warnings[,4] == 1))
    }
    else {
      Rules <- list(R1 = xLabels[which(warnings[,2] == 1)],
                    R2 = xLabels[which(warnings[,3] == 1)],
                    R3 = xLabels[which(warnings[,4] == 1)])
    }
    red_points = apply(warnings[,c(2,3,4)], 1, sum) > 0
  }

  return(list(red_points = red_points, Rules = Rules))
}



# Generalized function to check if there are at least k TRUE values within k + 1 elements
.checkPreviousK <- function(i, vec, k) {
  # Define the range: from max(1, i - k) to i
  range <- vec[max(1, i - k):i]
  # Check if at least k out of k + 1 (or fewer if near the start) are TRUE
  return(vec[i] == TRUE && sum(range) >= k)
}

.countConsecutiveTrues <- function(boolVec) {
  count <- 0
  result <- numeric(length(boolVec))

  for (i in seq_along(boolVec)) {
    if (!is.na(boolVec[i]) && boolVec[i]) {
      count <- count + 1
      result[i] <- count
    } else {
      count <- 0
      result[i] <- count
    }
  }

  return(result)
}

.nelsonLaws <- function(plotStatistics,
                        center = NULL,
                        UCL = NULL,
                        LCL = NULL,
                        nSigmasControlLimits = 3,
                        ruleList) {
  if (length(LCL) == 1) {
    LCL <- rep(LCL, length(plotStatistics))
  }
  if (length(UCL) == 1) {
    UCL <- rep(UCL, length(plotStatistics))
  }
  if (length(center) == 1) {
    center <- rep(center, length(plotStatistics))
  }

  # Derive 1-sigma and 2-sigma zone limits from control limits.
  # The UCL/LCL are at nSigmasControlLimits standard errors from center,
  # so each zone width is (UCL - center) / nSigmasControlLimits.
  # This correctly handles all chart types (xbar, R, S, I, etc.).
  upperZoneWidth <- (UCL - center) / nSigmasControlLimits
  lowerZoneWidth <- (center - LCL) / nSigmasControlLimits
  oneSigmaUpper  <- center + upperZoneWidth
  oneSigmaLower  <- center - lowerZoneWidth
  twoSigmaUpper  <- center + 2 * upperZoneWidth
  twoSigmaLower  <- center - 2 * lowerZoneWidth

  redPoints <- c()
  violationList <- list()

  # Rule 1: Outside of control limits
  if (!is.null(ruleList[["rule1"]]) && ruleList[["rule1"]][["enabled"]] == TRUE) {
    r1 <- which(plotStatistics < LCL | plotStatistics > UCL)
    redPoints <- c(redPoints, r1)
    violationList[["test1"]] <- if (length(r1) > 0) r1 else numeric()
  }

  # Rule 2: k points in a row, on the same side of center line
  if (!is.null(ruleList[["rule2"]]) && ruleList[["rule2"]][["enabled"]] == TRUE) {
    k2 <- ruleList[["rule2"]][["k"]]
    sideVector <- ifelse(plotStatistics > center, 1, ifelse(plotStatistics < center, -1, 0))
    rleSides <- rle(sideVector)
    r2 <- c()
    # Track the current start index for runs
    currentIndex <- 1
    # Iterate over the lengths and values of rle
    for (i in seq_along(rleSides$lengths)) {
      runLength <- rleSides$lengths[i]
      runValue <- rleSides$values[i]
      # Check if the run is on the same side and the length is >= k
      if (runLength >= k2 && runValue != 0) {
        # Add indices of this run to the offending indices vector
        r2 <- c(r2, ((currentIndex + runLength - 1)-(runLength-k2)):(currentIndex + runLength - 1))
      }
      # Update the current index
      currentIndex <- currentIndex + runLength
    }
    redPoints <- c(redPoints, r2)
    violationList[["test2"]] <- if (length(r2) > 0) r2 else numeric()
  }

  # Rule 3: k points in a row, all increasing or decreasing
  if (!is.null(ruleList[["rule3"]]) && ruleList[["rule3"]][["enabled"]] == TRUE) {
    k3 <- ruleList[["rule3"]][["k"]]
    r3 <- c()

    if (length(plotStatistics) > 1) {
      # Loop through the points to find consecutive increases or decreases
      consecutiveIncreaseCount <- 0
      consecutiveDecreaseCount <- 0

      # Iterate over the points, considering each point and the next for comparison
      for (i in 1:(length(plotStatistics) - 1)) {
        if (!is.na(plotStatistics[i]) && !is.na(plotStatistics[i + 1]) && plotStatistics[i + 1] > plotStatistics[i]) {
          # Increment the consecutive increase count and reset decrease count
          consecutiveIncreaseCount <- consecutiveIncreaseCount + 1
          consecutiveDecreaseCount <- 0
        } else if (!is.na(plotStatistics[i]) && !is.na(plotStatistics[i + 1]) && plotStatistics[i + 1] < plotStatistics[i]) {
          # Increment the consecutive decrease count and reset increase count
          consecutiveDecreaseCount <- consecutiveDecreaseCount + 1
          consecutiveIncreaseCount <- 0
        } else {
          # Reset counts if neither increasing nor decreasing
          consecutiveIncreaseCount <- 0
          consecutiveDecreaseCount <- 0
        }

        # k points have k - 1 consecutive differences.
        if (consecutiveIncreaseCount >= k3 - 1 | consecutiveDecreaseCount >= k3 - 1) {
          r3 <- c(r3, i + 1)
        }
      }
    }
    redPoints <- c(redPoints, r3)
    violationList[["test3"]] <- if (length(r3) > 0) r3 else numeric()
  }



  # Rule 4: k points in a row, alternating increase and decrease
  if (!is.null(ruleList[["rule4"]]) && ruleList[["rule4"]][["enabled"]] == TRUE) {
    k4 <- ruleList[["rule4"]][["k"]]
    r4 <- c()

    differences <- diff(plotStatistics)
    alternatingDifferences <- 0
    previousSign <- 0
    for (i in seq_along(differences)) {
      currentSign <- sign(differences[i])
      if (is.na(currentSign) || currentSign == 0) {
        alternatingDifferences <- 0
        previousSign <- 0
      } else {
        alternatingDifferences <- if (currentSign == -previousSign) alternatingDifferences + 1 else 1
        previousSign <- currentSign
        if (alternatingDifferences >= k4 - 1)
          r4 <- c(r4, i + 1)
      }
    }
    redPoints <- c(redPoints, r4)
    violationList[["test4"]] <- if (length(r4) > 0) r4 else numeric()
  }

  # Rule 5: k out of k+1 points > 2 std. dev. from center line (same side)
  if (!is.null(ruleList[["rule5"]]) && ruleList[["rule5"]][["enabled"]] == TRUE) {
    k5 <- ruleList[["rule5"]][["k"]]
    r5 <- c()

    aboveBolVector <- plotStatistics > twoSigmaUpper
    belowBolVector <- plotStatistics < twoSigmaLower
    r5above <- which(sapply(seq_along(aboveBolVector), .checkPreviousK, vec = aboveBolVector, k = k5))
    r5below <- which(sapply(seq_along(belowBolVector), .checkPreviousK, vec = belowBolVector, k = k5))
    r5 <- sort(c(r5, r5above, r5below))
    redPoints <- c(redPoints, r5)
    violationList[["test5"]] <- if (length(r5) > 0) r5 else numeric()
  }

  # Rule 6: k out of k+1 points > 1 std. dev. from center line (same side)
  if (!is.null(ruleList[["rule6"]]) && ruleList[["rule6"]][["enabled"]] == TRUE) {
    k6 <- ruleList[["rule6"]][["k"]]
    r6 <- c()

    aboveBolVector <-  plotStatistics > oneSigmaUpper
    belowBolVector <- plotStatistics < oneSigmaLower
    r6above <- which(sapply(seq_along(aboveBolVector), .checkPreviousK, vec = aboveBolVector, k = k6))
    r6below <- which(sapply(seq_along(belowBolVector), .checkPreviousK, vec = belowBolVector, k = k6))
    r6 <- sort(c(r6, r6above, r6below))

    redPoints <- c(redPoints, r6)
    violationList[["test6"]] <- if (length(r6) > 0) r6 else numeric()
  }

  # Rule 7: k points in a row within 1 std. dev from center line (either side)
  if (!is.null(ruleList[["rule7"]]) && ruleList[["rule7"]][["enabled"]] == TRUE) {
    k7 <- ruleList[["rule7"]][["k"]]
    r7 <- c()

    withinBolVector <- plotStatistics < oneSigmaUpper & plotStatistics > oneSigmaLower

    withinSeqVector <- .countConsecutiveTrues(withinBolVector)
    r7 <- c(r7, which(withinSeqVector >= k7))
    redPoints <- c(redPoints, r7)
    violationList[["test7"]] <- if (length(r7) > 0) r7 else numeric()
  }

  # Rule 8: k points in a row > 1 std. dev. from center line (either side)
  if (!is.null(ruleList[["rule8"]]) && ruleList[["rule8"]][["enabled"]] == TRUE) {
    k8 <- ruleList[["rule8"]][["k"]]
    r8 <- c()

    outsideBolVector <- plotStatistics > oneSigmaUpper | plotStatistics < oneSigmaLower
    outsideSeqVector <- .countConsecutiveTrues(outsideBolVector)

    r8 <- c(r8, which(outsideSeqVector >= k8))
    redPoints <- c(redPoints, r8)
    violationList[["test8"]] <- if (length(r8) > 0) r8 else numeric()
  }

  # Rule 9: Benneyan test, k successive points equal to 0
  if (!is.null(ruleList[["rule9"]]) && ruleList[["rule9"]][["enabled"]] == TRUE) {
    k9 <- ruleList[["rule9"]][["k"]]
    r9 <- c()

    zeroBolVector <- plotStatistics == 0

    zeroSeqVector <- .countConsecutiveTrues(zeroBolVector)
    r9 <- c(r9, which(zeroSeqVector >= k9))
    redPoints <- c(redPoints, r9)
    violationList[["test9"]] <- if (length(r9) > 0) r9 else numeric()
  }

  if (length(violationList) == 0)
    violationList[["test1"]] <- list()

  return(list(redPoints = redPoints, violationList = violationList))
}

.sdXbar <- function(df, type = c("s", "r", "pooled"), unbiasingConstantUsed = TRUE) {
  type <- match.arg(type)

  # exclude groups with single observation from calculation
  rowRemovalIndex <- which(apply(df, 1, function(x) sum(!is.na(x)) < 2)) # get index of rows with less than 2 obs.
  if (length(rowRemovalIndex) > 0)
    df <- df[-rowRemovalIndex, ]

  # return sdWithin = 0 if no groups have more than 1 obs
  if (length(df) == 0)
    return(0)

  if (type == "r") {
    rowRanges <- .rowRanges(df, na.rm = TRUE)$ranges
    n <- .rowRanges(df)$n
    if (sum(n) < 2) {
      sdWithin <- 0
    } else {
      d2s <- sapply(n, function(x) return(KnownControlStats.RS(x, 0)$constants[1]))
      sdWithin <- sum((n - 1) * rowRanges / d2s) / sum(n - 1) # Burr (1969), equation 11
    }
  } else if (type == "s") {
    rowSd <- apply(df, 1, sd, na.rm = TRUE)
    if (sum(!is.na(rowSd)) == 0) {
      sdWithin <- NaN
    } else if (!unbiasingConstantUsed) {
      sdWithin <- mean(rowSd, na.rm = TRUE)
    } else if (unbiasingConstantUsed) {
      n <- apply(df, 1, function(x) return(sum(!is.na(x))))
      c4s <- sapply(n, function(x) return(.c4Constants(x)[["c4"]]))
      hs <- c4s^2/(1-c4s^2)
      sdWithin <- sum((hs*rowSd)/c4s)/sum(hs)
    }
  } else if (type == "pooled") {
    # Pooled standard deviation (common default for capability analysis, AIAG SPC manual)
    rowSd <- apply(df, 1, sd, na.rm = TRUE)
    n     <- apply(df, 1, function(x) sum(!is.na(x)))
    nu    <- sum(n - 1)
    if (nu < 1) {
      sdWithin <- 0
    } else {
      Sp <- sqrt(sum((n - 1) * rowSd^2) / nu)
      sdWithin <- if (unbiasingConstantUsed) Sp / .c4Constants(nu + 1)[["c4"]] else Sp
    }
  }
  return(sdWithin)
}

.rowRanges <- function(df, na.rm = FALSE) {
  nrow <- nrow(df)
  ranges <- c()
  n <- c()
  for (i in seq_len(nrow)) {
    rowVector <- df[i,]
    ranges <- c(ranges, max(rowVector, na.rm = na.rm) - min(rowVector, na.rm = na.rm))
    n <- c(n, sum(!is.na(rowVector)))
  }
  return(list(ranges = ranges, n = n))
}

# Sigma from the average moving range of length k. The observations keep their order and missing values, so a moving
# range that contains a missing value is skipped (not bridged). Stops with a "qcDataError" if no moving range is complete
# (fewer than k observations, or every window of k consecutive observations has a missing value).
.movingRangeSigma <- function(x, k, stage = NULL) {
  x <- unlist(x, use.names = FALSE)
  windowEnds <- if (length(x) >= k) seq.int(k, length(x)) else integer(0)
  mrMatrix   <- matrix(x[outer(windowEnds, seq_len(k) - 1L, "-")], ncol = k) # row i: x[end_i], x[end_i - 1], ...

  if (!any(stats::complete.cases(mrMatrix)))
    .qcDataError(.movingRangeErrorMessage(k = k, stage = stage))

  meanMovingRange <- mean(.rowRanges(mrMatrix)$ranges, na.rm = TRUE)
  d2              <- KnownControlStats.RS(k)$constants[1]
  return(list(matrix = mrMatrix, meanMovingRange = meanMovingRange, sigma = meanMovingRange / d2))
}

.movingRangeErrorMessage <- function(k, stage = NULL) {
  if (is.null(stage))
    gettextf("Cannot estimate the standard deviation from moving ranges of length %1$s: the data have fewer than %1$s consecutive non-missing observations.", k)
  else
    gettextf("Cannot estimate the standard deviation from moving ranges of length %1$s: stage '%2$s' has fewer than %1$s consecutive non-missing observations.", k, stage)
}

# Error caused by the data (not by the code), for callers that show it on a plot and continue: tryCatch(..., qcDataError = )
.qcDataError <- function(message) {
  stop(errorCondition(message, class = "qcDataError", call = NULL))
}

.normalRangeConstantsCache <- new.env(parent = emptyenv())

# Mean (d2) and standard deviation (d3) of the range W of N standard normal observations (Tippett, 1925):
# E[W]   = 2 E[max] = 2 int_0^Inf P(max > y) - P(max < -y) dy
# E[W^2] = 2 int int_{x < y} P(min <= x, max > y) dx dy
# Probabilities are evaluated on the log scale without cancellation, so tails stay accurate for large N
# (checked for N = 51 to 1e9). Results are memoised per N.
.normalRangeConstants <- function(N) {
  key <- as.character(N)
  if (!is.null(.normalRangeConstantsCache[[key]]))
    return(.normalRangeConstantsCache[[key]])

  pMaxAbove <- function(y) -expm1(N * stats::pnorm(y, log.p = TRUE))  # 1 - Phi(y)^N
  # P(min <= x, max > y) = P(max > y) - P(min > x, max > y), with P(min > x, max > y) = Q(x)^N (1 - (1 - Q(y) / Q(x))^N)
  pMinBelowMaxAbove <- function(x, y) {
    logQx <- stats::pnorm(x, lower.tail = FALSE, log.p = TRUE)
    ratio <- exp(stats::pnorm(y, lower.tail = FALSE, log.p = TRUE) - logQx)
    pmax(pMaxAbove(y) - exp(N * logQx) * -expm1(N * log1p(-ratio)), 0)
  }
  d2       <- 2 * stats::integrate(function(y) pMaxAbove(y) - exp(N * stats::pnorm(-y, log.p = TRUE)), 0, Inf, rel.tol = 1e-10)$value
  innerEW2 <- function(y) vapply(y, function(yi) {
    stats::integrate(function(x) pMinBelowMaxAbove(x, yi), -Inf, yi, rel.tol = 1e-10)$value
  }, numeric(1))
  ew2       <- 2 * stats::integrate(innerEW2, -Inf, Inf, rel.tol = 1e-10)$value
  constants <- c(d2 = d2, d3 = sqrt(ew2 - d2^2))

  .normalRangeConstantsCache[[key]] <- constants
  return(constants)
}

# c4 (mean of the sample std. dev. of N standard normal observations) and c5 = sqrt(1 - c4^2); separate from the range
# constants so that S-bar, pooled and S chart calculations do not depend on them
.c4Constants <- function(N) {
  if (N > 1) {
    c4 <- sqrt(2/(N-1)) * exp(lgamma(N/2) - lgamma((N-1)/2))
    c5 <- sqrt(1 - c4^2)
  } else {
    c4 <- 0
    c5 <- 0
  }
  return(list(c4 = c4, c5 = c5)) # list, as c() would mangle the names when N is named (e.g. from rowSums)
}

KnownControlStats.RS <- function(N, sigma = 3) {

  # d2 and d3 are unbiasing constants as reported in D. J. Wheeler and D. S. Chambers. (1992). Understanding Statistical Process Control, Second Edition, SPC Press, Inc.

  Data.d3 <- data.frame(
    n = 0:25,
    d3 = c(NA, NA, 0.8525 ,0.8884, 0.8798, 0.8641, 0.8480, 0.8332, 0.8198, 0.8078, 0.7971, 0.7873, 0.7785, 0.7704, 0.7630,
           0.7562, 0.7499, 0.7441, 0.7386, 0.7335, 0.7287, 0.7242, 0.7199, 0.7159, 0.7121, 0.7084))

  Data.d2 <- data.frame(
    n = 0:50,
    d2 = c(NA, NA, 1.128, 1.693 ,2.059, 2.326, 2.534, 2.704, 2.847, 2.970, 3.078, 3.173, 3.258, 3.336, 3.407, 3.472, 3.532,
           3.588 ,3.640 ,3.689, 3.735, 3.778, 3.819, 3.858, 3.895, 3.931, 3.964, 3.997, 4.027, 4.057, 4.086, 4.113,
           4.139 ,4.165 ,4.189, 4.213, 4.236, 4.259, 4.280, 4.301, 4.322, 4.341, 4.361, 4.379, 4.398, 4.415, 4.433,
           4.450 ,4.466, 4.482, 4.498))

  if (N > 25 && N <= 50){
    d3 <- 0.80818 - 0.0051871 * N + 0.00005098 * N^2 - 0.00000019 * N^3
    d2 <- Data.d2[N == Data.d2$n,2]
  } else if (N > 50) {
    # beyond the tables, exact values by numerical integration (polynomial approximations fail for large N)
    exact <- .normalRangeConstants(N)
    d2 <- stats::setNames(exact[["d2"]], names(N)) # keep names of N, as the previous polynomials did
    d3 <- stats::setNames(exact[["d3"]], names(N))
  } else {
    d2 <- Data.d2[N == Data.d2$n,2]
    d3 <- Data.d3[N == Data.d3$n,2]
  }

  c4c5 <- .c4Constants(N)
  c4   <- c4c5[["c4"]]
  c5   <- c4c5[["c5"]]

  UCL <- d2 * sigma + 3 * d3 * sigma
  CL <- d2 * sigma
  LCL <- max(0, d2 * sigma - 3 * d3 * sigma)

  return(list(constants = c(d2, d3, c4, c5), limits = data.frame(LCL,UCL), center = CL))
}

.controlLimits <- function(mu = NA, sigma, n, k = 3, type = c("xbar", "r", "s"), unbiasingConstantUsed = TRUE) {
  type = match.arg(type)
  UCLvector <- c()
  LCLvector <- c()
  for (i in seq_along(n)) {
    if (type == "xbar") {
      UCL <- mu + (k * sigma) / sqrt(n[i])
      LCL <- mu - (k * sigma) / sqrt(n[i])
    } else  if (type == "r") {
      d2 <- KnownControlStats.RS(n[i], 0)$constants[1]
      d3 <- KnownControlStats.RS(n[i], 0)$constants[2]
      UCL <- d2 * sigma + k * d3 * sigma
      LCL <- d2 * sigma - k * d3 * sigma
      LCL <- max(0, LCL) # LCL in R-chart must be >= 0
    } else  if (type == "s") {
      if (n[i] > 1) {
        c4 <- .c4Constants(n[i])[["c4"]]
        c5 <- .c4Constants(n[i])[["c5"]]
        if (unbiasingConstantUsed) {
          UCL <- c4 * sigma + k * sigma * c5
          LCL <- c4 * sigma - k * sigma * c5
        } else {
          UCL <- sigma + k * (c5 / c4) * sigma
          LCL <- sigma - k * (c5 / c4) * sigma
        }
        LCL <- max(0, LCL) # LCL in S-chart must be >= 0
      } else {
        LCL <- NaN
        UCL <- NaN
      }
    }
    UCLvector <- c(UCLvector, UCL)
    LCLvector <- c(LCLvector, LCL)
  }
  return(list(LCL = LCLvector, UCL = UCLvector))
}

.controlChart <- function(dataset,  plotType        = c("xBar", "R", "I", "MR", "MMR", "s", "cusum", "ewma", "g", "t"),
                          ruleList                  = list(),
                          stages                    = "",
                          xBarSdType                = c("r", "s", "pooled"),
                          nSigmasControlLimits      = 3,
                          phase2                    = FALSE,
                          phase2Mu                  = "",
                          phase2Sd                  = "",
                          fixedSubgroupSize         = "",
                          warningLimits             = FALSE,
                          specificationLimits       = NA,
                          xAxisLabels               = "",
                          tableLabels               = "",
                          labelsInDataOrder         = TRUE, # FALSE: the labels already follow the chart positions
                          xAxisTitle                = gettext("Sample"),
                          movingRangeLength         = 2,
                          clLabelSize               = 4.5,
                          stagesSeparateCalculation = TRUE,
                          stagesAsRuns              = TRUE, # FALSE: pool all subgroups with the same stage value (Gauge R&R operators)
                          unbiasingConstantUsed     = TRUE,
                          cusumShiftSize            = 0.5,
                          cusumTarget               = 0,
                          ewmaLambda                = 0.3,
                          gAndtUnit                 = c("days", "hours", "minutes", "opportunities"),
                          phase2gChartProportion    = 0.5,
                          tChartDistribution        = c("weibull", "exponential"),
                          phase2tChartDistributionShape   = 1,
                          phase2tChartDistributionScale   = 3
) {
  plotType <- match.arg(plotType)

  # xAxisLabels and tableLabels come in data order (one per subgroup); with stages pooled by value, the plot and table show the subgroups in stage order
  if (!identical(stages, "") && labelsInDataOrder && !stagesAsRuns) {
    xAxisLabels <- .qcLabelsInStageOrder(xAxisLabels, dataset[[stages]])
    tableLabels <- .qcLabelsInStageOrder(tableLabels, dataset[[stages]])
  }

  # This function returns all the needed data for the plot and table: data for the points, the limits, the labels and a list of point violations for the table
  controlChartData <- .controlChart_calculations(dataset, ruleList = ruleList, plotType = plotType, stages = stages, xBarSdType = xBarSdType,
                                                 nSigmasControlLimits = nSigmasControlLimits, phase2 = phase2,
                                                 phase2Mu = phase2Mu, phase2Sd = phase2Sd, fixedSubgroupSize = fixedSubgroupSize,
                                                 warningLimits = warningLimits, movingRangeLength = movingRangeLength,
                                                 stagesSeparateCalculation = stagesSeparateCalculation, stagesAsRuns = stagesAsRuns,
                                                 unbiasingConstantUsed = unbiasingConstantUsed,
                                                 cusumShiftSize = cusumShiftSize, cusumTarget = cusumTarget, ewmaLambda = ewmaLambda,
                                                 tChartDistribution = tChartDistribution, phase2tChartDistributionShape = phase2tChartDistributionShape,
                                                 phase2tChartDistributionScale = phase2tChartDistributionScale,
                                                 phase2gChartProportion = phase2gChartProportion)


  # This function turns the point violation list into a JASP table
  table <- .controlChart_table(controlChartData$violationTable, plotType = plotType, stages = stages, tableLabels = tableLabels,
                               nPoints = length(controlChartData$pointData[["plotStatistic"]]))


  # This function turns the raw plot data into a ggPlot
  plotObject <- .controlChart_plotting(pointData = controlChartData$pointData, clData = controlChartData$clData,
                                       stageLabels = controlChartData$stageLabels, clLabels = controlChartData$clLabels,
                                       plotType = plotType, stages = stages, phase2 = phase2, warningLimits = warningLimits,
                                       xAxisLabels = xAxisLabels, xAxisTitle = xAxisTitle, clLabelSize = clLabelSize,
                                       specificationLimits = specificationLimits, gAndtUnit = gAndtUnit)


  return(list(plotObject = plotObject, table = table, controlChartData = controlChartData))
}

.controlChart_calculations <- function(dataset, plotType               = c("xBar", "R", "I", "MR", "MMR", "s", "cusum", "ewma", "g", "t"),
                                       ruleList                        = list(),
                                       stages                          = "",
                                       xBarSdType                      = c("r", "s", "pooled"),
                                       nSigmasControlLimits            = 3,
                                       phase2                          = FALSE,
                                       phase2Mu                        = "",
                                       phase2Sd                        = "",
                                       fixedSubgroupSize               = "",
                                       warningLimits                   = FALSE,
                                       movingRangeLength               = 2,
                                       stagesSeparateCalculation       = TRUE,
                                       stagesAsRuns                    = TRUE,
                                       unbiasingConstantUsed           = TRUE,
                                       cusumShiftSize                  = 0.5,
                                       cusumTarget                     = 0,
                                       ewmaLambda                      = 0.3,
                                       phase2gChartProportion          = 0.5,
                                       tChartDistribution              = c("weibull", "exponential"),
                                       phase2tChartDistributionShape   = 1,
                                       phase2tChartDistributionScale   = 3
) {
  plotType <- match.arg(plotType)
  hasStages <- !identical(stages, "")
  if (identical(stages, "")) {
    dataset[["stage"]] <- 1
    stages <- "stage"
  }
  stageIndex <- .qcStageIndex(dataset[[stages]], runs = stagesAsRuns)
  nStages <- max(stageIndex)

  ### Calculate plot values per stage and combine into single dataframe ###
  plotData <- data.frame(matrix(ncol = 4, nrow = 0))
  clData <- data.frame(matrix(ncol = 5, nrow = 0))
  stageViolations <- list()
  colnames(plotData) <- c("plotStatistic", "subgroup", "stage", "dotColor")
  colnames(clData) <- c("subgroup", "stage", "LCL", "UCL", "center")
  if (warningLimits) {
    warningLimitsDf <- data.frame(matrix(ncol = 4, nrow = 0))
    colnames(warningLimitsDf) <- c("UWL1", "LWL1", "UWL2", "LWL2")
    clData <- cbind(clData, warningLimitsDf)
  }
  dfLimitLabel <- data.frame(matrix(ncol = 3, nrow = 0))
  colnames(dfLimitLabel) <- c("x", "y", "label")
  dfStageLabels <- data.frame(matrix(ncol = 4, nrow = 0))
  colnames(dfStageLabels) <- c("x", "y", "label", "separationLine")
  # a stage whose rows are all missing has no limits: it gets no limit lines or labels and is listed in emptyStages
  stageHasObservations <- vapply(seq_len(nStages), function(i) any(!is.na(dataset[stageIndex == i, names(dataset) != stages])), logical(1))
  lastObservedStage <- if (any(stageHasObservations)) max(which(stageHasObservations)) else 0
  stageNames <- as.character(dataset[[stages]][match(seq_len(nStages), stageIndex)])
  emptyStages <- character(0)
  ###
  ### Beginning of loop over all stages to calculate all values
  ###
  for (i in seq_len(nStages)) {
    stageRows <- which(stageIndex == i)
    stage <- dataset[[stages]][stageRows[1]]
    dataCurrentStage <- dataset[stageRows, ][!names(dataset) %in% stages]
    stageLabel <- if (hasStages) as.character(stage) else NULL # names the stage in data errors
    ###
    ### Calculations for I, MR and MMR chart
    ###
    if (plotType == "I" || plotType == "MR" || plotType == "MMR") {
      if (plotType == "MMR") {
        subgroupMeans <- apply(dataCurrentStage, 1, mean, na.rm = TRUE)
        dataCurrentStage <- data.frame("subgroupMeans" = subgroupMeans)
      }
      k <- movingRangeLength
      # qcc has no moving range plot, so we need to arrange data in a matrix with the observation + k future observation per row and calculate the range chart
      dataCurrentStageVector <- unlist(dataCurrentStage)
      movingRanges    <- .movingRangeSigma(dataCurrentStageVector, k, stageLabel)
      mrMatrix        <- movingRanges[["matrix"]]
      meanMovingRange <- movingRanges[["meanMovingRange"]]
      sigma           <- movingRanges[["sigma"]]
      if (plotType == "I") {
        processMean <- mean(dataCurrentStageVector, na.rm = TRUE) # manually calculate mean as package does not remove NAs
        qccObject <- qcc::qcc(dataCurrentStage, type ='xbar.one', plot = FALSE, std.dev = sigma, center = processMean, nsigmas = nSigmasControlLimits)
        plotStatistic <- qccObject$statistics
        limits <- qccObject$limits
      } else if (plotType == "MR" || plotType == "MMR" ) {
        qccObject <- qcc::qcc(mrMatrix, type = "R", plot = FALSE, std.dev = sigma, center = meanMovingRange, nsigmas = nSigmasControlLimits)
        limits <- unlist(.controlLimits(meanMovingRange, sigma, n = k, k = nSigmasControlLimits, type = "r"))
        # the qcc package calculates the ranges ignoring the NAs, but for the MR chart we want the range to be NA if there are any NAs in the moving range
        qccObject$statistics[which(!complete.cases(mrMatrix))] <- NA
        plotStatistic <- c(rep(NA, k-1), qccObject$statistics)
      }
      LCL <- limits[1]
      UCL <- limits[2]
      center <- qccObject$center
      ###
      ### Calculations for R chart
      ###
    } else if (plotType == "R") {
      n <- if (!identical(fixedSubgroupSize, "")) fixedSubgroupSize else rowSums(!is.na(dataCurrentStage)) # returns the number of non NA values per row
      # manually calculate mean and sd as the package gives wrong results with NAs
      if(phase2) {
        sigma <- phase2Sd
      } else if (stagesSeparateCalculation) {
        sigma <- .sdXbar(df = dataCurrentStage, type = "r")
      } else if (!stagesSeparateCalculation) {
        # use the whole dataset for calculation
        sigma <- .sdXbar(df = dataset[!names(dataset) %in% stages], type = "r")
      }
      d2 <- sapply(n, function(x) KnownControlStats.RS(x, 0)$constants[1])
      mu <- sigma * d2
      qccObject <- qcc::qcc(dataCurrentStage, type ='R', plot = FALSE, center = mu, std.dev = sigma, sizes = ncol(dataCurrentStage), nsigmas = nSigmasControlLimits)
      # the qcc package returns -Inf when all values are NA, which does not look good in ggplot. So we replace it with NA.
      qccObject$statistics[is.infinite(qccObject$statistics)] <- NA
      # the qcc package just returns the values instead of the ranges when there is only one column
      plotStatistic <- if (ncol(dataCurrentStage) == 1) rep(0, nrow(dataCurrentStage)) else qccObject$statistics
      limits <- .controlLimits(mu, sigma, n = n, type = "r", k = nSigmasControlLimits)
      # a subgroup with one observation has no range: like an empty subgroup, no point and the limits of the previous subgroup
      plotStatistic[rowSums(!is.na(dataCurrentStage)) == 1] <- NA
      nWithSpread <- replace(n, n == 1, 0)
      center <- .carryLimitsOverMissingSubgroups(mu, nWithSpread)
      UCL <- .carryLimitsOverMissingSubgroups(limits$UCL, nWithSpread)
      LCL <- .carryLimitsOverMissingSubgroups(limits$LCL, nWithSpread)
      ###
      ### Calculations for X-bar chart
      ###
    } else if (plotType == "xBar") {
      xBarSdType <- match.arg(xBarSdType)
      if (phase2) {
        mu <- as.numeric(phase2Mu)
        sigma <- as.numeric(phase2Sd)
      } else if (stagesSeparateCalculation) {
        # manually calculate mean and sd as the package gives wrong results with NAs
        mu <- mean(unlist(dataCurrentStage), na.rm = TRUE)
        sigma <- .sdXbar(df = dataCurrentStage, type = xBarSdType, unbiasingConstantUsed = unbiasingConstantUsed)
      } else if (!stagesSeparateCalculation) {
        # use the whole dataset for calculation
        mu <- mean(unlist(dataset[!names(dataset) %in% stages]), na.rm = TRUE)
        sigma <- .sdXbar(df = dataset[!names(dataset) %in% stages], type = xBarSdType, unbiasingConstantUsed = unbiasingConstantUsed)
      }
      qccObject <- qcc::qcc(dataCurrentStage, type ='xbar', plot = FALSE, center = mu, sizes = ncol(dataCurrentStage), std.dev = sigma, nsigmas = nSigmasControlLimits)
      plotStatistic <- qccObject$statistics
      n <- if (!identical(fixedSubgroupSize, "")) fixedSubgroupSize else rowSums(!is.na(dataCurrentStage)) # returns the number of non NA values per row
      limits <- .controlLimits(mu, sigma, n = n, type = "xbar", k = nSigmasControlLimits)
      center <- mu
      UCL <- .carryLimitsOverMissingSubgroups(limits$UCL, n)
      LCL <- .carryLimitsOverMissingSubgroups(limits$LCL, n)

      # upper and lower warning limits at 1 sd and 2 sd
      WL1 <- .controlLimits(mu, sigma, n = n, type = "xbar", k = 1)
      WL2 <- .controlLimits(mu, sigma, n = n, type = "xbar", k = 2)
      UWL1 <- .carryLimitsOverMissingSubgroups(WL1$UCL, n)
      LWL1 <- .carryLimitsOverMissingSubgroups(WL1$LCL, n)
      UWL2 <- .carryLimitsOverMissingSubgroups(WL2$UCL, n)
      LWL2 <- .carryLimitsOverMissingSubgroups(WL2$LCL, n)
      ###
      ### Calculations for S chart
      ###
    } else if (plotType == "s") {
      if (phase2) {
        sigma <- phase2Sd
      } else if (stagesSeparateCalculation) {
        sigma <- .sdXbar(df = dataCurrentStage, type = "s", unbiasingConstantUsed = unbiasingConstantUsed)
      } else if (!stagesSeparateCalculation) {
        # use the whole dataset for calculation
        sigma <- .sdXbar(df = dataset[!names(dataset) %in% stages], type = "s", unbiasingConstantUsed = unbiasingConstantUsed)
      }
      qccObject <- qcc::qcc(dataCurrentStage, type ='S', plot = FALSE, center = sigma, sizes = ncol(dataCurrentStage), nsigmas = nSigmasControlLimits)
      plotStatistic <- qccObject$statistics
      n <- if (!identical(fixedSubgroupSize, "")) fixedSubgroupSize else rowSums(!is.na(dataCurrentStage)) # returns the number of non NA values per row
      limits <- .controlLimits(sigma = sigma, n = n, type = "s", unbiasingConstantUsed = unbiasingConstantUsed, k = nSigmasControlLimits)
      if (unbiasingConstantUsed) {
        c4s <- sapply(n, function(x) return(.c4Constants(x)[["c4"]]))
        center <- sigma * c4s
      } else {
        center <- sigma
      }
      # a subgroup with one observation has no standard deviation: like an empty subgroup, no point and the limits of the previous subgroup
      plotStatistic[rowSums(!is.na(dataCurrentStage)) == 1] <- NA
      nWithSpread <- replace(n, n == 1, 0)
      center <- .carryLimitsOverMissingSubgroups(center, nWithSpread)
      UCL <- .carryLimitsOverMissingSubgroups(limits$UCL, nWithSpread)
      LCL <- .carryLimitsOverMissingSubgroups(limits$LCL, nWithSpread)
      ###
      ### Calculations for cusum chart
      ###
    } else if (plotType == "cusum") {
      n <- if (!identical(fixedSubgroupSize, "")) fixedSubgroupSize else rowSums(!is.na(dataCurrentStage)) # returns the number of non NA values per row
      # sigma for subgroup size = 1 is calculated as the average moving range sd
      if (phase2) {
        sigma <- as.numeric(phase2Sd)
      } else if (all(n <= 1)) { # n = 0 is a missing observation
        # Keep one value per subgroup row, even when the observed column varies between rows.
        sigma <- .movingRangeSigma(rowMeans(dataCurrentStage, na.rm = TRUE), movingRangeLength, stageLabel)[["sigma"]]
        # sigma for subgroup size > 1
      } else {
        sigma <- .sdXbar(dataCurrentStage, type = xBarSdType, unbiasingConstantUsed = unbiasingConstantUsed)
      }
      plotStatisticUpper <- .cusumPoints(dataCurrentStage, sigma, n, cusumTarget, cusumShiftSize, cuType = "upper")
      plotStatisticLower <- .cusumPoints(dataCurrentStage, sigma, n, cusumTarget, cusumShiftSize, cuType = "lower")
      plotStatistic <- c(plotStatisticUpper, plotStatisticLower)
      UCL <- .carryLimitsOverMissingSubgroups(nSigmasControlLimits*sigma/sqrt(n), n)
      LCL <- -UCL
      center <- 0 # not to be confused with the target, even if target != 0, the center line of the plot should be at 0
      ###
      ### Calculations for ewma chart
      ###
    } else if (plotType == "ewma") {
      n <- if (!identical(fixedSubgroupSize, "")) fixedSubgroupSize else rowSums(!is.na(dataCurrentStage)) # returns the number of non NA values per row
      if (phase2) {
        sigma <- as.numeric(phase2Sd)
      } else if (all(n <= 1)) { # n = 0 is a missing observation, as for the cusum chart
        sigma <- .movingRangeSigma(rowMeans(dataCurrentStage, na.rm = TRUE), movingRangeLength, stageLabel)[["sigma"]]
        # sigma for subgroup size > 1
      } else {
        sigma <- .sdXbar(dataCurrentStage, type = xBarSdType, unbiasingConstantUsed = unbiasingConstantUsed)
      }
      plotStatistic <- .ewmaPlotStatistic(data = dataCurrentStage, lambda = ewmaLambda)
      center <- mean(unlist(dataCurrentStage), na.rm = TRUE)
      individualPointSigmas <- .ewmaPointSigmas(n = n, sigma = sigma, lambda = ewmaLambda)
      UCL <- center + individualPointSigmas * nSigmasControlLimits
      LCL <- center - individualPointSigmas * nSigmasControlLimits
      ###
      ### Calculations for g chart
      ###
    } else if (plotType == "g") {
      plotStatistic <- unname(unlist(dataCurrentStage))
      gChartStatistics <- .gChartStatistics(intervals = plotStatistic, phase2Proportion = if(phase2) phase2gChartProportion else "")
      center <- gChartStatistics$CL
      UCL <- gChartStatistics$UCL
      LCL <- gChartStatistics$LCL
      p <- gChartStatistics$p
      ###
      ### Calculations for t chart
      ###
    } else if (plotType == "t") {
      plotStatistic <- unname(unlist(dataCurrentStage))
      if (any(plotStatistic[!is.na(plotStatistic)] == 0)) {
        zeroCorrectionIndices <- which(plotStatistic == 0, arr.ind = TRUE)
        plotStatistic[zeroCorrectionIndices] <- min(plotStatistic[plotStatistic > 0], na.rm = TRUE)/2
      }

      if (!phase2) {
        distributionPars <- .distributionParameters(plotStatistic[!is.na(plotStatistic)], distribution = tChartDistribution)
        shape <- if (tChartDistribution == "exponential") 1 else distributionPars$beta # weibull with shape 1 is exponential
        scale <- distributionPars$theta
      } else {
        shape <- if (tChartDistribution == "exponential") 1 else phase2tChartDistributionShape # weibull with shape 1 is exponential
        scale <- phase2tChartDistributionScale
      }
      center <- qweibull(p = .5, shape = shape, scale = scale)
      UCL <- qweibull(p = pnorm(3), shape = shape, scale = scale)
      LCL <- qweibull(p = pnorm(-3), shape = shape, scale = scale)
    }
    if (i != 1) {
      if (plotType == "cusum") {
        subgroups <- rep(seq_along(plotStatisticUpper), 2) + max(plotData$subgroup)
      } else {
        subgroups <- seq(max(plotData$subgroup) + 1, max(plotData$subgroup) + length(plotStatistic))
      }

      # max(subgroups), not length(subgroups): the upper and lower cusum points share their x positions
      dfStageLabels <- rbind(dfStageLabels, data.frame(x = (max(plotData$subgroup) + max(subgroups)) / 2,
                                                       y = NA,  # the y value will be filled in later
                                                       label = stage,
                                                       separationLine = max(plotData$subgroup) + .5))
    } else {
      if (plotType == "cusum") {
        subgroups <- rep(seq_along(plotStatisticUpper), 2)
      } else {
        subgroups <- seq_along(plotStatistic)
      }
      dfStageLabels <- rbind(dfStageLabels, data.frame(x = max(subgroups)/2 + 0.5,
                                                       y = NA, # the y value will be filled in later
                                                       label = stage,
                                                       separationLine = NA))
    }

    nelsonLawsResults <- .nelsonLaws(plotStatistic, center, UCL, LCL, nSigmasControlLimits, ruleList)
    if (length(na.omit(plotStatistic)) > 1) {
      if (plotType == "MR" || plotType == "MMR") {
        dotColor <- c(rep("blue", length(plotStatistic)))
        dotColor[seq(1, k-1)] <- NA
        dotColor[nelsonLawsResults$redPoints] <- "red"
      } else {
        dotColor <- rep("blue", length(plotStatistic))
        dotColor[nelsonLawsResults$redPoints] <- "red"
      }
    } else {
      dotColor <- ifelse(plotStatistic > UCL | plotStatistic < LCL, "red", "blue") # TODO: try out if the new function can handle single value, if yes remove this whole logic
      dotColor[is.na(dotColor)] <- "blue"
    }
    # if more than half of the dots are violations, do not show red dots.
    nOutOfLimits <- sum(dotColor[!is.na(dotColor)] == "red")
    if (nOutOfLimits > length(plotStatistic)/2)
      dotColor <- "blue"

    # "stage" is the stage number: it groups the lines, and stages can share a label
    stagePlotData <- data.frame("plotStatistic" = plotStatistic,
                                "subgroup" = subgroups,
                                "stage" = i,
                                "dotColor" = dotColor)
    stageClData <- data.frame("subgroup" = subgroups,
                              "stage" = i,
                              "LCL" = LCL,
                              "UCL" = UCL,
                              "center" = center)

    if (warningLimits) {
      stageClData <- cbind(stageClData,
                           data.frame("UWL1" = UWL1,
                                      "LWL1" = LWL1,
                                      "UWL2" = UWL2,
                                      "LWL2" = LWL2))
    }

    if (!stageHasObservations[i]) {
      stageClData[!names(stageClData) %in% c("subgroup", "stage")] <- NA_real_
      if (hasStages) {
        stageName <- stageNames[i]
        sameName <- which(stageNames %in% stageName)
        if (length(sameName) > 1)
          stageName <- gettextf("%1$s (occurrence %2$d)", stageName, match(i, sameName))
        emptyStages <- union(emptyStages, stageName)
      }
    }

    # offset to align geom_step lines with observations
    stageClData <- rbind(stageClData, stageClData[nrow(stageClData),])
    stageClData[["subgroup"]][nrow(stageClData)] <- stageClData[["subgroup"]][nrow(stageClData)] + 1
    stageClData[["subgroup"]] <- stageClData[["subgroup"]] - 0.5


    plotData <- rbind(plotData, stagePlotData)
    clData <- rbind(clData, stageClData)
    # even if there are multiple different centers, LCL and UCL within a stage, only the last one is shown on the label
    lastCenter <- center[length(center)]
    lastLCL <- LCL[length(LCL)]
    lastUCL <- UCL[length(UCL)]
    if (i == nStages) { # the last label has more space available and hence can be longer
      labelXPos <- max(subgroups) * 1.06
      labelText <- c(
        gettextf("CL = %s",  .controlChartLabelValue(lastCenter)),
        gettextf("LCL = %s", .controlChartLabelValue(lastLCL)),
        gettextf("UCL = %s", .controlChartLabelValue(lastUCL)))
    } else {
      labelXPos <- max(subgroups) + .5
      labelText <- c(
        .controlChartLabelValue(lastCenter),
        .controlChartLabelValue(lastLCL),
        .controlChartLabelValue(lastUCL))
    }
    # with limits calculated from all stages, only the last stage with observations is labelled
    if (stageHasObservations[i] && (stagesSeparateCalculation || i == lastObservedStage))
      dfLimitLabel <- rbind(dfLimitLabel, data.frame(x = labelXPos,
                                                     y = c(lastCenter, lastLCL, lastUCL),
                                                     label = labelText))
    # .nelsonLaws() counts points within the current stage; they are mapped to positions on the whole chart below
    lowerCusum <- rep(FALSE, length(plotStatistic))
    if (plotType == "cusum")
      lowerCusum <- seq_along(plotStatistic) > length(plotStatisticUpper)
    stageViolations[[i]] <- list(points     = nelsonLawsResults$violationList,
                                 subgroups  = subgroups,
                                 lowerCusum = lowerCusum,
                                 stage      = stage)
  }

  # .controlChart_table() labels the points above half the plotted points as lower cusum points, so a lower point is
  # its x position plus the number of upper points of all stages
  nUpperCusumPoints <- nrow(plotData) / 2
  tableList <- lapply(stageViolations, function(stageResult) {
    # Without enabled rules, .nelsonLaws() returns test1 = list(); empty results stay as they are.
    stageTable <- lapply(stageResult$points, function(points) {
      if (length(points) == 0)
        return(points)
      stageResult$subgroups[points] + stageResult$lowerCusum[points] * nUpperCusumPoints
    })
    if (any(lengths(stageTable) > 0)) {
      stageTable[["stage"]] <- as.character(stageResult$stage)
      stageTable <- lapply(stageTable, "length<-", max(lengths(stageTable))) # this fills up all elements of the list with NAs so all elements are the same size
    }
    stageTable
  })

  return(list("pointData"      = plotData,
              "clData"         = clData,
              "clLabels"       = dfLimitLabel,
              "stageLabels"    = dfStageLabels,
              "violationTable" = tableList,
              "sd"             = sigma,
              "emptyStages"    = emptyStages
  ))
}

# Plot note naming the stages without observations, which have no control limits; character(0) if there are none
.controlChartEmptyStagesNote <- function(emptyStages) {
  if (length(emptyStages) == 0)
    return(character(0))
  sprintf(ngettext(length(emptyStages),
                   "Stage %s has no observations, so no control limits are shown for it.",
                   "Stages %s have no observations, so no control limits are shown for them."),
          paste(emptyStages, collapse = ", "))
}

# Text of a limit label value: rounded to the set number of decimals, but with 3 significant digits for small values that
# the decimals alone would show with fewer than 2 significant digits (0 or e.g. 0.002 instead of 0.000198).
# Small values are written as %g does (6.18e-05, 0.0005), the others in fixed notation: %g keeps only 6 significant
# digits (1234.57 for 1234.568) and as.character() writes 1e+05 and 5e-04. "+ 0" writes -0 as 0.
.controlChartLabelValue <- function(x, decimals = .numDecimals) {
  small <- !is.na(x) & x != 0 & abs(x) < 10^(1 - decimals)
  label <- formatC(round(x, decimals) + 0, format = "f", digits = decimals, drop0trailing = TRUE)
  label[small] <- sprintf("%g", signif(x[small], 3))
  trimws(label)
}

.controlChart_table <- function(tableList,
                                plotType = c("xBar", "R", "I", "MR", "MMR", "s", "cusum", "ewma", "g", "t"),
                                stages   = "",
                                tableLabels = "",
                                nPoints = NA) {
  plotType <- match.arg(plotType)
  tableTitle <- switch (plotType,
                        "xBar" = "x-bar",
                        "R" = "range",
                        "I" = "individuals",
                        "MR" = "moving range",
                        "MMR" = "moving range",
                        "s" = "s",
                        "cusum" = "cumulative sum",
                        "ewma"  = "exponentially weighted moving average",
                        "g"     = "g",
                        "t"     = "t"
  )
  table <- createJaspTable(title = gettextf("Test results for %1$s chart", tableTitle))
  table$showSpecifiedColumnsOnly <- TRUE
  tableListVectorized <- unlist(tableList, recursive = FALSE)
  tableVectorLength <- if (is.null(tableListVectorized)) 0 else sapply(tableListVectorized, length)
  tableLongestVector <- max(tableVectorLength)
  if (tableLongestVector > 0) {
    # combine the tests for different stages in same column
    if (identical(stages, "") && all(tableVectorLength < 2)) {
      tableListCombined <- tableListVectorized
    } else {
      tableListCombined <- as.list(tapply(tableListVectorized, names(tableListVectorized), function(x) unlist(x, FALSE, FALSE)))
    }
    # format
    for (test in names(tableListCombined)[names(tableListCombined) != "stage"]) {
      points <- as.numeric(tableListCombined[[test]])
      if (all(is.na(points)))
        next()
      formattedPoints <- c()
      for (point in points) {
        currentPoint <- point
        pointLabel <- point
        if (plotType == "cusum") {
          splitPoint <- nPoints/2
          pointLabel <- if (currentPoint <= splitPoint) currentPoint else currentPoint - splitPoint
        }
        formattedPoint <- if (is.na(currentPoint)) NA else paste(gettext("Point"), pointLabel)
        if (plotType == "cusum" && !is.na(formattedPoint)) {
          formattedPoint <- if (currentPoint <= splitPoint) paste0(formattedPoint, gettext(" - upper")) else paste0(formattedPoint, gettext(" - lower"))
        }
        if (!identical(tableLabels, "")) {
          label <- tableLabels[pointLabel]
          if (is.na(label)) # a missing axis label shows as an empty one, not as "NA"
            label <- ""
          formattedPoint <- if (is.na(currentPoint)) NA else paste0(formattedPoint, " (", label, ")")
        }
        formattedPoints <- c(formattedPoints, formattedPoint)
      }
      tableListCombined[[test]] <- formattedPoints
    }
    tableData <- list("stage" = tableListCombined[["stage"]])
    if (!identical(stages, ""))
      table$addColumnInfo(name = "stage",              title = stages,                                     type = "string")
    if (!is.null(tableListCombined[["test1"]]) && length(tableListCombined[["test1"]][!is.na(tableListCombined[["test1"]])]) > 0) {
      table$addColumnInfo(name = "test1",              title = gettextf("Test 1: Beyond limit"),           type = "string")
      tableData[["test1"]] <- tableListCombined[["test1"]]
      }
    if (!is.null(tableListCombined[["test2"]]) && length(tableListCombined[["test2"]][!is.na(tableListCombined[["test2"]])]) > 0) {
      table$addColumnInfo(name = "test2",              title = gettextf("Test 2: Shift"),                  type = "string")
      tableData[["test2"]] <- tableListCombined[["test2"]]
    }
    if (!is.null(tableListCombined[["test3"]]) && length(tableListCombined[["test3"]][!is.na(tableListCombined[["test3"]])]) > 0) {
      table$addColumnInfo(name = "test3",              title = gettextf("Test 3: Trend"),                  type = "string")
      tableData[["test3"]] <- tableListCombined[["test3"]]
    }
    if (!is.null(tableListCombined[["test4"]]) && length(tableListCombined[["test4"]][!is.na(tableListCombined[["test4"]])]) > 0) {
      table$addColumnInfo(name = "test4",              title = gettextf("Test 4: Oscillation"),            type = "string")
      tableData[["test4"]] <- tableListCombined[["test4"]]
    }
    if (!is.null(tableListCombined[["test5"]]) && length(tableListCombined[["test5"]][!is.na(tableListCombined[["test5"]])]) > 0) {
      table$addColumnInfo(name = "test5",              title = gettextf("Test 5: Beyond 2 sigma, same side"), type = "string")
      tableData[["test5"]] <- tableListCombined[["test5"]]
    }
    if (!is.null(tableListCombined[["test6"]]) && length(tableListCombined[["test6"]][!is.na(tableListCombined[["test6"]])]) > 0) {
      table$addColumnInfo(name = "test6",              title = gettextf("Test 6: Beyond 1 sigma, same side"), type = "string")
      tableData[["test6"]] <- tableListCombined[["test6"]]
    }
    if (!is.null(tableListCombined[["test7"]]) && length(tableListCombined[["test7"]][!is.na(tableListCombined[["test7"]])]) > 0) {
      table$addColumnInfo(name = "test7",              title = gettextf("Test 7: Reducing variation"),     type = "string")
      tableData[["test7"]] <- tableListCombined[["test7"]]
    }
    if (!is.null(tableListCombined[["test8"]]) && length(tableListCombined[["test8"]][!is.na(tableListCombined[["test8"]])]) > 0) {
      table$addColumnInfo(name = "test8",              title = gettextf("Test 8: Bimodal distribution"),   type = "string")
      tableData[["test8"]] <- tableListCombined[["test8"]]
    }
    if (!is.null(tableListCombined[["test9"]]) && length(tableListCombined[["test9"]][!is.na(tableListCombined[["test9"]])]) > 0) {
      table$addColumnInfo(name = "test9",              title = gettextf("Test 9: Benneyan test"),   type = "string")
      tableData[["test9"]] <- tableListCombined[["test9"]]
    }
    table$addFootnote(message = gettext("Points where a test failed."))
  } else {
    table$addColumnInfo(name = "noViolations", title = gettext("Tests"), type = "string")
    tableData <- list("noViolations" = gettext("No test violations occurred."))
  }
  table$setData(tableData)
  return(table)
}

.controlChart_plotting <- function(pointData, clData, stageLabels, clLabels,
                                   plotType            = c("xBar", "R", "I", "MR", "MMR", "s", "cusum", "ewma", "g", "t"),
                                   stages              = "",
                                   phase2              = FALSE,
                                   warningLimits       = FALSE,
                                   specificationLimits = NA,
                                   xAxisLabels         = "",
                                   xAxisTitle          = "",
                                   clLabelSize         = 4.5,
                                   gAndtUnit           = c("days", "hours", "minutes", "opportunities")) {
  plotType <- match.arg(plotType)
  yBreakDeterminants <- c(pointData$plotStatistic, clData$LCL, clData$UCL, clData$center)
  # if all statistics are 0, pretty will select c(-1, 0). But c(0, 1) is better, also when there are none (e.g. R chart without a subgroup of 2+ observations)
  yBreakValues <- unique(na.omit(yBreakDeterminants))
  yBreaks <- if (length(yBreakValues) == 0 || identical(yBreakValues, 0)) c(0, 1) else jaspGraphs::getPrettyAxisBreaks(yBreakDeterminants)
  yLimits <- range(yBreaks)
  xBreaks <- unique(as.integer(jaspGraphs::getPrettyAxisBreaks(pointData$subgroup))) # we only want integers on the x-axis
  if (xBreaks[1] == 0)  # never start counting at 0 on x axis
    xBreaks[1] <- 1
  xLimits <- c(0.5, max(xBreaks) * 1.2 + 0.5) # add some buffer, but at least .5

  if (!identical(xAxisLabels, "")) {
    if (max(xBreaks) > length(xAxisLabels)) # sometimes pretty creates breaks that go beyond the labels that are given, this must be avoided else it will display an NA on this tick
      xBreaks[length(xBreaks)] <- length(xAxisLabels)
    xLabels <- xAxisLabels[xBreaks]
  } else {
    xLabels <- xBreaks
  }

  if (plotType == "g" || plotType == "t") {
    yTitle <- switch(gAndtUnit,
                     days          = gettext("Days between events"),
                     hours         = gettext("Hours between events"),
                     minutes       = gettext("Minutes between events"),
                     opportunities = gettext("Opportunities between events"))
  } else {
    yTitle <- switch (plotType,
                      "xBar"  = gettext("Sample average"),
                      "R"     = gettext("Sample range"),
                      "I"     = gettext("Individual value"),
                      "MR"    = gettext("Moving range"),
                      "MMR"   = gettext("Moving range of subgroup mean"),
                      "s"     = gettext("Sample std. dev."),
                      "cusum" = gettext("Cumulative sum"),
                      "ewma"  = gettext("Exponentially weighted moving average"))
  }
  lineType <- if (phase2) "solid" else "dashed"
  # Create plot
  plotObject <- ggplot2::ggplot(clData, ggplot2::aes(x = subgroup, group = stage)) +
    ggplot2::geom_step(mapping = ggplot2::aes(x = subgroup, y = center) , col = "green", linewidth = 1, na.rm = TRUE) +
    ggplot2::geom_step(mapping = ggplot2::aes(x = subgroup, y = UCL) , col = "red", linewidth = 1.5, linetype = lineType, na.rm = TRUE) +
    ggplot2::geom_step(mapping = ggplot2::aes(x = subgroup, y = LCL) , col = "red", linewidth = 1.5, linetype = lineType, na.rm = TRUE)
  if (!all(is.na(specificationLimits))) {
    length(specificationLimits) <- 3
    xPosLabel <- 1 - max(xLimits) * 0.06
    xLimits[1] <- xPosLabel
    xRange <- range(clData$subgroup)
    lslYPos <- specificationLimits[1]
    targetYPos <- specificationLimits[2]
    uslYPos <- specificationLimits[3]
    yLimits <- range(c(yLimits, lslYPos, targetYPos, uslYPos), na.rm = TRUE)
    if (!is.na(lslYPos)) {
      lslLineDf <- data.frame(xPos = xRange, yPos = rep(lslYPos, each = 2))
      lslLabelDf <- data.frame(xPos = xPosLabel, yPos = lslYPos, label = gettextf("LSL = %s", .controlChartLabelValue(lslYPos)))
      plotObject <- plotObject + ggplot2::geom_line(data = lslLineDf, mapping = ggplot2::aes(x = xPos, y = yPos),
                                                    inherit.aes = FALSE, linewidth = 1.5, col = "darkred", na.rm = TRUE) +
        ggplot2::geom_label(data = lslLabelDf, mapping = ggplot2::aes(x = xPos, y = yPos, label = label),
                            inherit.aes = FALSE, size = clLabelSize, hjust = "inward", na.rm = TRUE)
    }
    if (!is.na(targetYPos)) {
      targetLineDf <- data.frame(xPos = xRange, yPos = rep(targetYPos, each = 2))
      targetLabelDf <- data.frame(xPos = xPosLabel, yPos = targetYPos, label = gettextf("Tar. = %s", .controlChartLabelValue(targetYPos)))
      plotObject <- plotObject + ggplot2::geom_line(data = targetLineDf, mapping = ggplot2::aes(x = xPos, y = yPos),
                                                    inherit.aes = FALSE, linewidth = 1.5, col = "darkgreen", na.rm = TRUE) +
        ggplot2::geom_label(data = targetLabelDf, mapping = ggplot2::aes(x = xPos, y = yPos, label = label),
                            inherit.aes = FALSE, size = clLabelSize, hjust = "inward", na.rm = TRUE)
    }
    if (!is.na(uslYPos)) {
      uslLineDf <- data.frame(xPos = xRange, yPos = rep(uslYPos, each = 2))
      uslLabelDf <- data.frame(xPos = xPosLabel, yPos = uslYPos, label = gettextf("USL = %s", .controlChartLabelValue(uslYPos)))
      plotObject <- plotObject + ggplot2::geom_line(data = uslLineDf, mapping = ggplot2::aes(x = xPos, y = yPos),
                                                    inherit.aes = FALSE, linewidth = 1.5, col = "darkred", na.rm = TRUE) +
        ggplot2::geom_label(data = uslLabelDf, mapping = ggplot2::aes(x = xPos, y = yPos, label = label),
                            inherit.aes = FALSE, size = clLabelSize, hjust = "inward", na.rm = TRUE)
    }
  }
  if (warningLimits) {
    plotObject <- plotObject + ggplot2::geom_step(data = clData, mapping = ggplot2::aes(x = subgroup, y = UWL1), col = "orange",
                                                  linewidth = 1, linetype = "dashed", na.rm = TRUE) +
      ggplot2::geom_step(data = clData, mapping = ggplot2::aes(x = subgroup, y = LWL1), col = "orange",
                         linewidth = 1, linetype = "dashed", na.rm = TRUE) +
      ggplot2::geom_step(data = clData, mapping = ggplot2::aes(x = subgroup, y = UWL2), col = "orange",
                         linewidth = 1, linetype = "dashed", na.rm = TRUE) +
      ggplot2::geom_step(data = clData, mapping = ggplot2::aes(x = subgroup, y = LWL2), col = "orange",
                         linewidth = 1, linetype = "dashed", na.rm = TRUE)
  }
  if (!identical(stages, "")) {
    stageLabels$y <- max(yLimits)
    plotObject <- plotObject + ggplot2::geom_vline(xintercept = na.omit(stageLabels[["separationLine"]])) +
      ggplot2::geom_text(data = stageLabels, mapping = ggplot2::aes(x = x, y = y, label = label),
                         size = 6, fontface = "bold", inherit.aes = FALSE)
  }
  plotObject <- plotObject + ggplot2::geom_label(data = clLabels, mapping = ggplot2::aes(x = x, y = y, label = label),
                                                 inherit.aes = FALSE, size = clLabelSize, na.rm = TRUE) +
    ggplot2::scale_y_continuous(name = yTitle, breaks = yBreaks, limits = yLimits) +
    ggplot2::scale_x_continuous(name = xAxisTitle, breaks = xBreaks, limits = xLimits, labels = xLabels)
  if (plotType != "cusum") {
    plotObject <- plotObject +
      jaspGraphs::geom_line(pointData, mapping = ggplot2::aes(x = subgroup, y = plotStatistic, group = stage), col = "blue",
                            na.rm = TRUE)
  } else {
    # since the upper and lower part of the cusum chart are in the same df, we split the first and second half; if there are stages, do this for each stage
    # loop over stages
    for (stage_i in unique(pointData[["stage"]])) {
      pointDataSubset <- subset.data.frame(pointData, pointData$stage == stage_i)
      if (length(pointDataSubset$subgroup) %% 2 != 0)
        stop("Data provided to cusum plot function is not symmetric, i.e., unequal amount of points above and below 0.")
      nSubgroupsStage <- length(pointDataSubset$subgroup)/2 # the data should always be symmetrical, hence we can divide by two
      firstHalf <- seq(1, nSubgroupsStage)
      secondHalf <- firstHalf + nSubgroupsStage
      pointDataFirstHalf <- pointDataSubset[firstHalf,]
      pointDataSecondHalf <- pointDataSubset[secondHalf,]
      plotObject <- plotObject +
        jaspGraphs::geom_line(pointDataFirstHalf, mapping = ggplot2::aes(x = subgroup, y = plotStatistic, group = stage), col = "blue",
                              na.rm = TRUE) +
        jaspGraphs::geom_line(pointDataSecondHalf, mapping = ggplot2::aes(x = subgroup, y = plotStatistic, group = stage), col = "blue",
                              na.rm = TRUE)
    }

  }
  plotObject <- plotObject  +
    jaspGraphs::geom_point(pointData, mapping = ggplot2::aes(x = subgroup, y = plotStatistic, group = stage),
                           size = 4, fill = pointData$dotColor, inherit.aes = TRUE, na.rm = TRUE) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  return(plotObject)
}

# Missing subgroups (rows without observations) in the cusum and ewma recursions: the statistic is carried over the
# gap (no point is drawn there) and the recursion continues with the next observed subgroup.
.cusumPoints <- function(data, sigma, n, target, shiftSize, cuType = c("lower", "upper")) {
  cuType <- match.arg(cuType)
  shift  <- if (cuType == "lower") -shiftSize else shiftSize

  rowMeanVector <- rowMeans(data, na.rm = TRUE) # NaN for a missing subgroup
  cuSumPoints   <- rep(NA_real_, length(rowMeanVector))
  previousPoint <- 0
  for (i in seq_along(rowMeanVector)) {
    if (is.na(rowMeanVector[i]))
      next
    cuSumPoint     <- previousPoint + rowMeanVector[i] - (target + shift * sigma / sqrt(n[i]))
    cuSumPoints[i] <- if (cuType == "lower") min(0, cuSumPoint) else max(0, cuSumPoint)
    previousPoint  <- cuSumPoints[i]
  }
  return(cuSumPoints)
}

.ewmaPlotStatistic <- function(data, lambda) {
  rowMeanVector <- rowMeans(data, na.rm = TRUE) # NaN for a missing subgroup
  ewmaPoints    <- rep(NA_real_, length(rowMeanVector))
  previousPoint <- mean(unlist(data), na.rm = TRUE)
  for (i in seq_along(rowMeanVector)) {
    if (is.na(rowMeanVector[i]))
      next
    ewmaPoints[i] <- lambda * rowMeanVector[i] + (1 - lambda) * previousPoint
    previousPoint <- ewmaPoints[i]
  }
  return(ewmaPoints)
}

# sd of the ewma statistic: sigma * lambda * sqrt(sum_k (1 - lambda)^(2k) / n of the k-th previous observed subgroup);
# a missing subgroup (n = 0) leaves the statistic, and so its sd, unchanged
.ewmaPointSigmas <- function(n, sigma, lambda) {
  ewmaPointSigmas  <- rep(NA_real_, length(n))
  weightedInverseN <- 0
  for (i in seq_along(n)) {
    if (n[i] > 0)
      weightedInverseN <- (1 - lambda)^2 * weightedInverseN + 1 / n[i]
    if (weightedInverseN > 0)
      ewmaPointSigmas[i] <- sigma * lambda * sqrt(weightedInverseN)
  }
  return(ewmaPointSigmas)
}

# a missing subgroup (n = 0) keeps the control limit of the previous subgroup, or has none when it comes first
.carryLimitsOverMissingSubgroups <- function(limits, n) {
  if (length(limits) != length(n)) # one limit for all subgroups
    return(limits)
  limits[n == 0] <- NA_real_
  for (i in seq_along(limits)[-1])
    if (n[i] == 0)
      limits[i] <- limits[i - 1]
  return(limits)
}

.gChartStatistics <- function(intervals, phase2Proportion = "") {
  intervalsMean <- mean(intervals, na.rm = TRUE)
  n <- sum(!is.na(intervals))
  p <- if (identical(phase2Proportion, "")) ((n - 1) / n) / (intervalsMean + 1) else phase2Proportion

  CL  <- .gChartProbabilityLimit(0.5,     p)
  LCL <- .gChartProbabilityLimit(0.00135, p)
  UCL <- .gChartProbabilityLimit(0.99865, p)

  return(list(p = p, CL = CL, UCL = UCL, LCL = LCL))
}

# Interpolated quantile of the number of trials until an event, G ~ geometric with CDF F(g) = 1 - (1 - p)^g:
# Ga, Gb = Ga + 1 with F(Ga) < alpha <= F(Gb), G = Ga + (alpha - F(Ga)) / (F(Gb) - F(Ga)).
# The chart plots the number between events, so the limit is G - 1 (floored at 0, the smallest possible gap).
# With the survival function S(g) = 1 - F(g), F(Gb) - F(Ga) = p * S(Ga), so G = Ga + (1 - (1 - alpha) / S(Ga)) / p,
# evaluated on the log scale to stay accurate for very small p.
.gChartProbabilityLimit <- function(alpha, p) {
  Ga    <- qgeom(alpha, prob = p)  # F(g) = pgeom(g - 1), so qgeom() returns Ga directly
  logSa <- pgeom(Ga - 1, prob = p, lower.tail = FALSE, log.p = TRUE)
  G     <- Ga - expm1(log1p(-alpha) - logSa) / p
  return(max(0, G - 1))
}

.allParametersFixed <- function(distribution, fix.arg) {
  if (is.null(fix.arg))
    return(FALSE)

  distPars <- list(
    "lognormal" = c("meanlog", "sdlog"),
    "weibull" = c("shape", "scale"),
    "3ParameterLognormal" = c("meanlog", "sdlog", "threshold"),
    "3ParameterWeibull" = c("shape", "scale", "thres"),
    "gamma" = c("shape", "rate"),
    "exponential" = c("rate"),
    "logistic" = c("location", "scale"),
    "loglogistic" = c("shape", "scale")
  )

  pars <- distPars[[distribution]]

  if (is.null(pars))
    stop("Unknown distribution.", call. = FALSE)

  returnBol <- all(pars %in% names(fix.arg))
  return(returnBol)
}

# Standard deviation used to standardize data before finite-difference optimization (fallback 1 for constant data).
.qcSpread <- function(data) {
  spread <- stats::sd(data)
  if (is.finite(spread) && spread > 0) spread else 1
}

# The Weibull, gamma, log-logistic and 3-parameter Weibull MLEs are scale-equivariant, but optim works on the raw
# scale, so fits failed or drifted for data in very small or large units. Fit on data / unitScale and scale back.
.qcUnitScale <- function(data) {
  for (unitScale in c(stats::median(abs(data)), max(abs(data))))
    if (is.finite(unitScale) && unitScale > 0)
      return(unitScale)
  return(1)
}

# optim as fitdistrplus calls it by default, but without the Hessian: only the estimates are used, and its fixed
# finite-difference step (1e-3) makes the whole fit fail ("non-finite finite-difference value") when it crosses a
# parameter bound, e.g. a 3-parameter Weibull scale or threshold gap of ~1e-3 for data with a large offset (100 +- 0.1).
.qcOptimWithoutHessian <- function(fn, par, ...) {
  return(stats::optim(par = par, fn = fn, method = if (length(par) > 1) "Nelder-Mead" else "BFGS", ...))
}

# start must be on the rescaled data (data / unitScale); fix.arg and the returned estimates are on the data scale.
.qcFitdistUnitFree <- function(data, distr, fix.arg = NULL, start = NULL, unitScale = .qcUnitScale(data), ...) {
  unitPower <- c(scale = 1, thres = 1, rate = -1) # how each parameter changes with the unit of the data
  for (par in intersect(names(fix.arg), names(unitPower)))
    fix.arg[[par]] <- fix.arg[[par]] / unitScale^unitPower[[par]]

  fit <- fitdistrplus::fitdist(data / unitScale, distr, method = "mle", start = start, fix.arg = fix.arg,
                               custom.optim = .qcOptimWithoutHessian, ...)

  estimate <- fit$estimate
  for (par in intersect(names(estimate), names(unitPower)))
    estimate[[par]] <- estimate[[par]] * unitScale^unitPower[[par]]
  return(estimate)
}

# Gamma maximum likelihood estimates (shape, rate) from the likelihood equations, which reduce to one equation in the
# shape. A general optimiser stops early for data with little variation (e.g. 10 +- 0.02): the shape is then large
# (~1 / CV^2) and the likelihood is a long narrow ridge along shape / rate = mean, so the shape came out far too small
# and the tails far too wide. fix.arg can hold a known shape or rate, as for fitdistrplus::fitdist.
.qcGammaMle <- function(data, fix.arg = NULL) {
  if (length(data) == 0 || !all(is.finite(data)) || any(data <= 0))
    stop("The gamma distribution needs positive, finite data.", call. = FALSE)

  dataMean <- mean(data)
  if (!is.null(fix.arg[["shape"]]))         # rate given the shape
    return(c(shape = fix.arg[["shape"]], rate = fix.arg[["shape"]] / dataMean))

  if (!is.null(fix.arg[["rate"]])) {        # shape given the rate: digamma(shape) = mean(log(rate * data))
    target <- mean(log(fix.arg[["rate"]] * data))
    logShape <- stats::uniroot(function(t) digamma(exp(t)) - target, interval = c(-1, 1), extendInt = "upX",
                               tol = 1e-12, maxiter = 1000)$root
    return(c(shape = exp(logShape), rate = fix.arg[["rate"]]))
  }

  # log(shape) - digamma(shape) = log(mean(data)) - mean(log(data)), computed from the relative deviations so that
  # it keeps its precision when the data vary little (it is about CV^2 / 2).
  deviation <- (data - dataMean) / dataMean
  if (max(abs(deviation)) < 0.001) {
    # The floating-point mean need not equal the exact sample mean. The Jensen gap is
    # mean(h(u)) - h(mean(u)), where u is the relative deviation and h(u) = u - log1p(u).
    # Removing the linear term analytically keeps even a sub-epsilon gap measurable.
    h <- function(u) u^2 * (1/2 + u * (-1/3 + u * (1/4 - u/5)))
    logRatio <- mean(h(deviation)) - h(mean(deviation))
  } else {
    # A very small positive measurement can round to a relative deviation of exactly -1.
    logRelative <- numeric(length(data))
    nearZero <- deviation <= -0.5
    logRelative[nearZero] <- log(data[nearZero]) - log(dataMean)
    logRelative[!nearZero] <- log1p(deviation[!nearZero])
    logRatio <- log1p(mean(deviation)) - mean(logRelative)
  }
  if (!(logRatio > 0))
    stop("The data do not vary, so the gamma shape cannot be estimated.", call. = FALSE)

  # log(shape) - digamma(shape) decreases from Inf to 0; for a large shape its asymptotic series avoids the
  # cancellation of two nearly equal numbers.
  logMinusDigamma <- function(shape) {
    if (shape < 1e3)
      return(log(shape) - digamma(shape))
    return(1 / (2 * shape) + 1 / (12 * shape^2) - 1 / (120 * shape^4) + 1 / (252 * shape^6))
  }
  # start near Minka's (2002) approximation of the solution
  start    <- (3 - logRatio + sqrt((logRatio - 3)^2 + 24 * logRatio)) / (12 * logRatio)
  logShape <- stats::uniroot(function(t) logMinusDigamma(exp(t)) - logRatio, interval = log(start) + c(-1, 1),
                             extendInt = "downX", tol = 1e-12, maxiter = 1000)$root
  shape    <- exp(logShape)
  return(c(shape = shape, rate = shape / dataMean))
}

.qcFitDomainError <- function(distribution, data) {
  if (distribution %in% c("weibull", "lognormal", "gamma", "loglogistic") && any(data <= 0, na.rm = TRUE))
    return(gettextf("The parameters could not be estimated. The %s distribution requires all measurements to be greater than zero. Consider a transformation that yields positive measurements.", distribution))
  NULL
}

.distributionParameters <- function(data,
                                    distribution = c("lognormal",
                                                     "weibull",
                                                     "3ParameterLognormal",
                                                     "3ParameterWeibull",
                                                     "gamma",
                                                     "exponential",
                                                     "logistic",
                                                     "loglogistic"),
                                    fix.arg = NULL) {
  domainError <- .qcFitDomainError(distribution, data)
  if (!is.null(domainError))
    stop(paste(domainError, gettext("For capability estimates, consider the 3-parameter Weibull if a lower threshold is appropriate for the process.")), call. = FALSE)
  estimationErrorMessage <- gettext("The parameters could not be estimated for the selected distribution, most likely because the observed distribution of the data are very far away from the selected distribution, please try one that describes your data more closely.")
  # A fixed (historical) threshold at or above the smallest observation gives a likelihood of zero
  thresholdErrorMessage <- function(threshold)
    gettextf("The parameters could not be estimated: the historical threshold (%1$s) must be smaller than the smallest observation (%2$s).",
             format(threshold), format(min(data)))
  allParametersFixed <- .allParametersFixed(distribution, fix.arg)
    ####################
    #### Lognormal #####
    #####################
  if (distribution == "lognormal") {
    if (allParametersFixed) {
      beta <- fix.arg[["meanlog"]] # shape / logmean
      theta <- fix.arg[["sdlog"]] # scale / log std. dev.
    } else if (is.null(fix.arg)) {
      # If no arguments are fixed, the "mvue" estimation method that is only implemented in EnvStats matches other software more closely
      fitLnorm <- try(EnvStats::elnorm(data))
      if (jaspBase::isTryError(fitLnorm))
        stop(estimationErrorMessage, call. = FALSE)
      beta <- fitLnorm$parameters[[1]] # shape / logmean
      theta <- fitLnorm$parameters[[2]] # scale / log std. dev.
    } else {
    # If arguments are fixed, we have to use fitdistrplus
      # Fit exp(standardized log data), so that the finite-difference Hessian (step 1e-3) also works for a small sdlog;
      # meanlog = center + spread * meanlog', sdlog = spread * sdlog'
      center <- mean(log(data))
      spread <- .qcSpread(log(data))
      fixArgStandardized <- fix.arg
      if (!is.null(fix.arg[["meanlog"]]))
        fixArgStandardized[["meanlog"]] <- (fix.arg[["meanlog"]] - center) / spread
      if (!is.null(fix.arg[["sdlog"]]))
        fixArgStandardized[["sdlog"]] <- fix.arg[["sdlog"]] / spread

      fitLnorm <- try(fitdistrplus::fitdist(exp((log(data) - center) / spread), "lnorm", method = "mle", fix.arg = fixArgStandardized))

      if (jaspBase::isTryError(fitLnorm))
        stop(estimationErrorMessage, call. = FALSE)

      lnormPars <- fitLnorm$estimate
      if ("meanlog" %in% names(lnormPars))
        lnormPars[["meanlog"]] <- center + spread * lnormPars[["meanlog"]]
      if ("sdlog" %in% names(lnormPars))
        lnormPars[["sdlog"]] <- spread * lnormPars[["sdlog"]]
      if (!is.null(fix.arg)) { # we already know that, but to keep it consistent with the other chunks
        lnormPars[names(fix.arg)] <- fix.arg
      }
      beta  <- lnormPars[["meanlog"]] # shape / logmean
      theta <- lnormPars[["sdlog"]] # scale / log std. dev.
    }
    ####################
    #### Weibull #####
    #####################
  } else if (distribution == "weibull") {
    if (allParametersFixed) {
      beta <- fix.arg[["shape"]] # shape
      theta <- fix.arg[["scale"]] # scale
    } else {
      weibullPars <- try(.qcFitdistUnitFree(data, "weibull", control = list(maxit = 10000), fix.arg = fix.arg))
      if (jaspBase::isTryError(weibullPars))
        stop(estimationErrorMessage, call. = FALSE)

      if (!is.null(fix.arg)) {
        weibullPars[names(fix.arg)] <- fix.arg
      }
      beta  <- weibullPars[["shape"]] # shape / logmean
      theta <- weibullPars[["scale"]] # scale / log std. dev.
    }

    ################################
    #### 3-parameter lognormal #####
    ################################
  } else if(distribution == "3ParameterLognormal") {
    if (allParametersFixed) {
      beta <- fix.arg[["meanlog"]] # shape
      theta <- fix.arg[["sdlog"]] # scale
      threshold <- fix.arg[["threshold"]] # threshold
    } else {
      if (!is.null(fix.arg[["threshold"]]) && fix.arg[["threshold"]] >= min(data))
        stop(thresholdErrorMessage(fix.arg[["threshold"]]), call. = FALSE)
      # Set starting values that match other software packages more closely
      lnorm3start <- try(EnvStats::elnorm3(data))
      if (jaspBase::isTryError(lnorm3start))
        stop(estimationErrorMessage, call. = FALSE)
      lnorm3start <- lnorm3start$parameters
      lnorm3startMeanLog <- lnorm3start[[1]]
      lnorm3startSdLog <- lnorm3start[[2]]
      lnorm3startThreshold <- lnorm3start[[3]]
      lnorm3startList <- list(meanlog = lnorm3startMeanLog,
                              sdlog = lnorm3startSdLog,
                              threshold = lnorm3startThreshold)

      dlnorm3Temp <- function(x, meanlog, sdlog, threshold) {
        EnvStats::dlnorm3(x, meanlog = meanlog, sdlog = sdlog, threshold = threshold)
      }
      .GlobalEnv[["dlnorm3Temp"]] <- dlnorm3Temp
      plnorm3Temp <- function(q, meanlog, sdlog, threshold) {
        EnvStats::plnorm3(q, meanlog = meanlog, sdlog = sdlog, threshold = threshold)
      }
      .GlobalEnv[["plnorm3Temp"]] <- plnorm3Temp

      # remove any parameters that are fixed
      if (!is.null(fix.arg)) {
        lnorm3startList <- lnorm3startList[!names(lnorm3startList) %in% names(fix.arg)]
      }

      # Estimate parameters using fitdistrplus, because it can keep values fixed
      lnorm3Fit <- try(fitdistrplus::fitdist(data, "lnorm3Temp", method = "mle",
                                             control = list(maxit = 10000),
                                             start = lnorm3startList,
                                             fix.arg = fix.arg))
      if (jaspBase::isTryError(lnorm3Fit))
        stop(estimationErrorMessage, call. = FALSE)


      lnorm3Pars <- lnorm3Fit$estimate
      if (!is.null(fix.arg)) {
        lnorm3Pars[names(fix.arg)] <- fix.arg
      }
      # A threshold (also a fixed one) at or above the smallest observation gives a likelihood of zero.
      if (lnorm3Pars[["threshold"]] >= min(data))
        stop(estimationErrorMessage, call. = FALSE)
      beta  <- lnorm3Pars[["meanlog"]] # shape / logmean
      theta <- lnorm3Pars[["sdlog"]] # scale / log std. dev.
      threshold <- lnorm3Pars[["threshold"]] # threshold
    }
    ################################
    #### 3-parameter weibull   #####
    ################################
  } else if (distribution == "3ParameterWeibull") {
    if (allParametersFixed) {
      beta <- fix.arg[["shape"]] # shape
      theta <- fix.arg[["scale"]] # scale
      threshold <- fix.arg[["thres"]] # threshold
    } else {
      # At a historical threshold equal to the smallest observation, only a historical shape of one (shifted exponential) is valid
      if (!is.null(fix.arg[["thres"]]) && (fix.arg[["thres"]] > min(data) || (fix.arg[["thres"]] == min(data) && !isTRUE(fix.arg[["shape"]] == 1)))) {
        errorMessage <- thresholdErrorMessage(fix.arg[["thres"]])
        if (fix.arg[["thres"]] == min(data))
          errorMessage <- paste(errorMessage, gettext("It can only equal the smallest observation with a historical shape of 1 (shifted exponential distribution)."))
        stop(errorMessage, call. = FALSE)
      }
      # Set starting values that match other software packages more closely (on the rescaled data, see .qcFitdistUnitFree)
      unitScale <- .qcUnitScale(data)
      # The starting threshold has to lie below all observations: 0 does for positive data, but not when the data contain a zero
      dataScaled <- data / unitScale
      weibull3startThresInitial <- if (min(dataScaled) > 0) 0 else min(dataScaled) - 0.1 * diff(range(dataScaled))
      weibull3start <- try(MASS::fitdistr(dataScaled, function(x, shape, scale, thres)
        dweibull(x-thres, shape, scale), list(shape = 0.1, scale = 1, thres = weibull3startThresInitial)))

      # If estimation of starting values fails, try with fixed starting values
      if (jaspBase::isTryError(weibull3start)) {
        weibull3startShape <- 0.1
        weibull3startScale <- 1
        weibull3startThres <- weibull3startThresInitial
      } else {
      weibull3start <- weibull3start$estimate
      weibull3startShape <- weibull3start[[1]]
      weibull3startScale <- weibull3start[[2]]
      weibull3startThres <- weibull3start[[3]]
      }
      weibull3startList <- list(shape = weibull3startShape,
                                scale = weibull3startScale,
                                thres = weibull3startThres)

      # Wrap distribution functions and make available in environment
      dweibull3Temp <- function(x, shape, scale, thres) {
        FAdist::dweibull3(x, shape = shape, scale = scale, thres = thres)
      }
      .GlobalEnv[["dweibull3Temp"]] <- dweibull3Temp

      pweibull3Temp <- function(q, shape, scale, thres) {
        FAdist::pweibull3(q, shape = shape, scale = scale, thres = thres)
      }
      .GlobalEnv[["pweibull3Temp"]] <- pweibull3Temp

      # remove any parameters that are fixed
      if (!is.null(fix.arg)) {
        weibull3startList <- weibull3startList[!names(weibull3startList) %in% names(fix.arg)]
      }

      # Estimate parameters using fitdistrplus, because it can keep values fixed
      weibull3Pars <- try(.qcFitdistUnitFree(data, "weibull3Temp", control = list(maxit = 10000), start = weibull3startList,
                                             fix.arg = fix.arg, unitScale = unitScale))
      if (jaspBase::isTryError(weibull3Pars))
        stop(estimationErrorMessage, call. = FALSE)

      if (!is.null(fix.arg)) {
        weibull3Pars[names(fix.arg)] <- fix.arg
      }
      # With a free threshold and shape <= 1 the likelihood increases (for shape < 1 without bound) as the threshold
      # approaches the smallest observation, so there is no MLE and the estimate is wherever the optimizer stopped.
      # At a fixed threshold equal to the smallest observation, a fixed shape of one gives a valid shifted exponential fit.
      if ((!"thres" %in% names(fix.arg) && weibull3Pars[["shape"]] <= 1) ||
          weibull3Pars[["thres"]] > min(data) ||
          (weibull3Pars[["thres"]] == min(data) && !isTRUE(fix.arg[["shape"]] == 1)))
        stop(estimationErrorMessage, call. = FALSE)

      beta  <- weibull3Pars[["shape"]] # shape
      theta <- weibull3Pars[["scale"]] # scale
      threshold <- weibull3Pars[["thres"]] # threshold
    }
    #################
    #### Gamma  #####
    #################
  } else if (distribution == "gamma") {
    if (allParametersFixed) {
      beta <- fix.arg[["shape"]] # shape
      theta <- 1/fix.arg[["rate"]] # scale
    } else {
      gammaPars <- try(.qcGammaMle(data, fix.arg = fix.arg))
      if (jaspBase::isTryError(gammaPars))
        stop(estimationErrorMessage, call. = FALSE)

      if (!is.null(fix.arg)) {
        gammaPars[names(fix.arg)] <- fix.arg
      }

      beta  <- gammaPars[["shape"]] # shape
      theta <- 1/gammaPars[["rate"]] # scale
    }
    #######################
    #### Exponential  #####
    #######################
  } else if (distribution == "exponential") {
    if (allParametersFixed) {
      beta <- NA # not relevant for this distribution
      theta <- 1/fix.arg[["rate"]] # scale
    } else {

      # Since there is only one parameter, we also don't need to check if any parameter is fixed

      beta <- NA # not relevant for this distribution
      theta <- mean(data, na.rm = TRUE) # scale
    }
    #######################
    ####   Logistic   #####
    #######################
  } else if (distribution == "logistic") {
    if (allParametersFixed) {
      beta <- fix.arg[["location"]] # location
      theta <- fix.arg[["scale"]] # scale
    } else {

      # The logistic MLE is location-scale equivariant, but optim's finite-difference Hessian (step 1e-3) fails for a
      # scale below ~0.002 (e.g. 10.000 +- 0.001). Fit the standardized data and transform the estimates back.
      center <- mean(data)
      spread <- .qcSpread(data)
      fixArgStandardized <- fix.arg
      if (!is.null(fix.arg[["location"]]))
        fixArgStandardized[["location"]] <- (fix.arg[["location"]] - center) / spread
      if (!is.null(fix.arg[["scale"]]))
        fixArgStandardized[["scale"]] <- fix.arg[["scale"]] / spread

      logFit <- try(fitdistrplus::fitdist((data - center) / spread, "logis", method = "mle",
                                          control = list(maxit = 10000),
                                          fix.arg = fixArgStandardized))

      if (jaspBase::isTryError(logFit))
        stop(estimationErrorMessage, call. = FALSE)

      logPars <- logFit$estimate
      if ("location" %in% names(logPars))
        logPars[["location"]] <- logPars[["location"]] * spread + center
      if ("scale" %in% names(logPars))
        logPars[["scale"]] <- logPars[["scale"]] * spread

      if (!is.null(fix.arg)) {
        logPars[names(fix.arg)] <- fix.arg
      }

      beta  <- logPars[["location"]] # location
      theta <- logPars[["scale"]] # scale
    }
    #######################
    ####  Loglogistic #####
    #######################
  } else if (distribution == "loglogistic") {
    if (allParametersFixed) {
      beta <- log(fix.arg[["scale"]]) # log(scale) -> loglocation
      theta <- 1/fix.arg[["shape"]] # 1/shape -> Scale
    } else {

      # Wrap distribution functions and make available in environment
      dllogisTemp <- function(x, shape, scale) {
        flexsurv::dllogis(x, shape = shape, scale = scale)
      }
      .GlobalEnv[["dllogisTemp"]] <- dllogisTemp

      pllogisTemp <- function(q, shape, scale) {
        flexsurv::pllogis(q, shape = shape, scale = scale)
      }
      .GlobalEnv[["pllogisTemp"]] <- pllogisTemp

      loglogStartList <- list(shape = 1,
                              scale = 1)

      # remove any parameters that are fixed
      if (!is.null(fix.arg)) {
        loglogStartList <- loglogStartList[!names(loglogStartList) %in% names(fix.arg)]
      }

      loglogPars <- try(.qcFitdistUnitFree(data, "llogisTemp", control = list(maxit = 10000),
                                           start = loglogStartList, fix.arg = fix.arg))
      if (jaspBase::isTryError(loglogPars))
        stop(estimationErrorMessage, call. = FALSE)

      if (!is.null(fix.arg)) {
        loglogPars[names(fix.arg)] <- fix.arg
      }

      beta  <- log(loglogPars[["scale"]]) # log(scale) -> loglocation
      theta <- 1/loglogPars[["shape"]] # 1/shape -> Scale
    }
  }
  list <- list(beta = beta,
               theta = theta)
  if (distribution == "3ParameterWeibull" | distribution == "3ParameterLognormal")
    list["threshold"] <- threshold
  return(list)
}

.getRuleListSubgroupCharts <- function(options, type = c("xBar", "R", "s")) {
  ruleSet <- options[["testSet"]]
  if (ruleSet == "jaspDefault") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 7),
                     "rule3" = list("enabled" = TRUE, "k" = 7),
                     "rule4" = NULL,
                     "rule5" = NULL,
                     "rule6" = NULL,
                     "rule7" = NULL,
                     "rule8" = NULL,
                     "rule9" = NULL
    )
  } else if (ruleSet == "nelsonLaws") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 9),
                     "rule3" = list("enabled" = TRUE, "k" = 6),
                     "rule4" = list("enabled" = TRUE, "k" = 14),
                     "rule5" = list("enabled" = TRUE, "k" = 2),
                     "rule6" = list("enabled" = TRUE, "k" = 4),
                     "rule7" = list("enabled" = TRUE, "k" = 15),
                     "rule8" = list("enabled" = TRUE, "k" = 8),
                     "rule9" = NULL
    )

  } else if (ruleSet == "westernElectric") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 8),
                     "rule3" = NULL,
                     "rule4" = NULL,
                     "rule5" = list("enabled" = TRUE, "k" = 2),
                     "rule6" = list("enabled" = TRUE, "k" = 4),
                     "rule7" = NULL,
                     "rule8" = NULL,
                     "rule9" = NULL
    )
  } else if (ruleSet == "custom") {
    ruleList <- list("rule1" = list("enabled" = options[["rule1"]]),
                     "rule2" = list("enabled" = options[["rule2"]], "k" = options[["rule2Value"]]),
                     "rule3" = list("enabled" = options[["rule3"]], "k" = options[["rule3Value"]]),
                     "rule4" = list("enabled" = options[["rule4"]], "k" = options[["rule4Value"]]),
                     "rule5" = list("enabled" = options[["rule5"]], "k" = options[["rule5Value"]]),
                     "rule6" = list("enabled" = options[["rule6"]], "k" = options[["rule6Value"]]),
                     "rule7" = list("enabled" = options[["rule7"]], "k" = options[["rule7Value"]]),
                     "rule8" = list("enabled" = options[["rule8"]], "k" = options[["rule8Value"]]),
                     "rule9" = NULL
    )
  }

  if (type != "xBar") { # never apply rules other than 1,2,3 or 4 to s or R chart
    ruleList[["rule5"]] <- NULL
    ruleList[["rule6"]] <- NULL
    ruleList[["rule7"]] <- NULL
    ruleList[["rule8"]] <- NULL
    ruleList[["rule9"]] <- NULL
  }
  return(ruleList)
}

.getRuleListIndividualCharts <- function(options, type = c("I", "MR")) {
  ruleSet <- options[["testSet"]]
  if (ruleSet == "jaspDefault") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 7),
                     "rule3" = list("enabled" = TRUE, "k" = 7),
                     "rule4" = NULL,
                     "rule5" = list("enabled" = TRUE, "k" = 2),
                     "rule6" = NULL,
                     "rule7" = list("enabled" = TRUE, "k" = 15),
                     "rule8" = list("enabled" = TRUE, "k" = 8),
                     "rule9" = NULL
    )
  } else if (ruleSet == "nelsonLaws") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 9),
                     "rule3" = list("enabled" = TRUE, "k" = 6),
                     "rule4" = list("enabled" = TRUE, "k" = 14),
                     "rule5" = list("enabled" = TRUE, "k" = 2),
                     "rule6" = list("enabled" = TRUE, "k" = 4),
                     "rule7" = list("enabled" = TRUE, "k" = 15),
                     "rule8" = list("enabled" = TRUE, "k" = 8),
                     "rule9" = NULL
    )

  } else if (ruleSet == "westernElectric") {
    ruleList <- list("rule1" = list("enabled" = TRUE),
                     "rule2" = list("enabled" = TRUE, "k" = 8),
                     "rule3" = NULL,
                     "rule4" = NULL,
                     "rule5" = list("enabled" = TRUE, "k" = 2),
                     "rule6" = list("enabled" = TRUE, "k" = 4),
                     "rule7" = NULL,
                     "rule8" = NULL,
                     "rule9" = NULL
    )
  } else if (ruleSet == "custom") {
    ruleList <- list("rule1" = list("enabled" = options[["rule1"]]),
                     "rule2" = list("enabled" = options[["rule2"]], "k" = options[["rule2Value"]]),
                     "rule3" = list("enabled" = options[["rule3"]], "k" = options[["rule3Value"]]),
                     "rule4" = list("enabled" = options[["rule4"]], "k" = options[["rule4Value"]]),
                     "rule5" = list("enabled" = options[["rule5"]], "k" = options[["rule5Value"]]),
                     "rule6" = list("enabled" = options[["rule6"]], "k" = options[["rule6Value"]]),
                     "rule7" = list("enabled" = options[["rule7"]], "k" = options[["rule7Value"]]),
                     "rule8" = list("enabled" = options[["rule8"]], "k" = options[["rule8Value"]]),
                     "rule9" = NULL
    )
  }

  if (type == "MR") { # never apply rules other than 1,2,3 or 4 to MR chart
    ruleList[["rule5"]] <- NULL
    ruleList[["rule6"]] <- NULL
    ruleList[["rule7"]] <- NULL
    ruleList[["rule8"]] <- NULL
    ruleList[["rule9"]] <- NULL
  }
  return(ruleList)
}

.getDependenciesControlChartRules <- function() {
  dependencies <- c("testSet", "rule1", "rule2", "rule2Value", "rule3", "rule3Value",
                    "rule4", "rule4Value", "rule5", "rule5Value", "rule6", "rule6Value",
                    "rule7", "rule7Value", "rule8", "rule8Value", "rule9", "rule9Value")
  return(dependencies)
}

# Inlined from archived CRAN package mle.tools (observed.varcov)
# Computes observed variance-covariance matrix from log-density expression.
.qcObservedVarcov <- function(logdensity, X, parms, mle) {
  p <- length(parms)
  l <- length(mle)
  n <- length(X)
  if (p != l)
    stop("The arguments 'parms' and 'mle' must have the same size")
  obs <- matrix(NA_real_, ncol = p, nrow = p)
  colnames(obs) <- parms
  rownames(obs) <- parms
  names(mle) <- parms
  H <- function(x) {}
  for (i in 1:p)
    assign(parms[i], mle[i])
  first <- sapply(1:p, function(i) D(logdensity, parms[i]))
  for (i in 1:p) {
    for (j in i:p) {
      second <- D(first[[i]], parms[j])
      if (length(grep("x", second)) == 0)
        second <- bquote(.(n) * .(second))
      body(H) <- bquote(.(second))
      obs[i, j] <- sum(H(x = X), na.rm = TRUE)
      if (j > i)
        obs[j, i] <- obs[i, j]
    }
  }
  if (any(eigen(-obs)$values < 0))
    stop("The final Hessian matrix has at least one negative eigenvalue")
  else return(list(mle = mle, varcov = solve(-obs)))
}

