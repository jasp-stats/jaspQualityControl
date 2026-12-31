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
msaGaugeLinearityInternal <- function(jaspResults, dataset, options, ...) {

  measurements <- unlist(options[["measurement"]])
  parts <- unlist(options[["part"]])
  standards <- unlist(options[["standard"]])

  ready <- (!identical(measurements, "") && !identical(parts, "") && !identical(standards, ""))

  numeric.vars <- c(measurements, standards)
  numeric.vars <- numeric.vars[numeric.vars != ""]

  factor.vars <- parts
  factor.vars <- factor.vars[factor.vars != ""]

  if (is.null(dataset)) {
    dataset         <- .readDataSetToEnd(columns.as.numeric  = numeric.vars, columns.as.factor = factor.vars,
                                         exclude.na.listwise = c(numeric.vars, factor.vars))
  }

  # Linearity and Bias Analysis

  if (is.null(jaspResults[["LB"]])) {
    jaspResults[["LB"]] <- createJaspContainer(gettext("Linearity and bias"))
    jaspResults[["LB"]]$position <- 1
  }
  jaspResults[["LB"]] <- .linearityAndBias(ready = ready, dataset = dataset, options = options, measurements = measurements, parts = parts, standards = standards)


  return()
}

.linearityAndBias <- function(ready, dataset, options, measurements, parts, standards) {

  tablesAndGraphs <- createJaspContainer(gettext("Linearity and bias"))

  tableGaugeBias <- createJaspTable(title = gettext("Gauge bias"))
  tableGaugeBias$info <- gettext("Per part: the reference values, the mean per reference value, the bias per reference value, and a t-test of the bias against zero, using the standard deviation of that part's measurements. The Total row tests the average bias against zero using the pooled within-part standard deviation (repeatability), with degrees of freedom equal to the number of measurements minus the number of parts.")
  tableGaugeBias$addColumnInfo(name = "part",  title = gettext("Part"), type = "string")
  tableGaugeBias$addColumnInfo(name = "referenceValue",  title = gettext("Reference value"), type = "number")
  tableGaugeBias$addColumnInfo(name = "observedMean", title = gettext("Observed mean"), type = "number")
  tableGaugeBias$addColumnInfo(name = "bias",            title = gettext("Mean bias"), type = "number")
  tableGaugeBias$addColumnInfo(name = "pvalue",            title = gettext("<i>p</i>-value"), type = "pvalue")
  if (options[["manualProcessVariation"]])
    tableGaugeBias$addColumnInfo(name = "percentBias", title = gettext("Percent bias"), type = "number")

  tableRegression <- createJaspTable(title = gettext("Regression model"))
  tableRegression$info <- gettext("The regression coefficients (intercept and slope), with their t-statistics, standard errors, and p-values.")
  tableRegression$addColumnInfo(name = "predictor",  title = gettext("Predictor"), type = "string")
  tableRegression$addColumnInfo(name = "coefficient", title = gettext("Coefficient"), type = "number")
  tableRegression$addColumnInfo(name = "SEcoefficient", title = gettext("Std. error"), type = "number")
  tableRegression$addColumnInfo(name = "Tvalues", title = gettext("<i>t</i>-value"), type = "number")
  tableRegression$addColumnInfo(name = "pvalue",            title = gettext("<i>p</i>-value"), type = "pvalue")

  tableEquation <- createJaspTable(gettext("Regression equation"))
  tableEquation$addColumnInfo(name = "formula", title = "", type = "string")

  tableGaugeLinearity <- createJaspTable(title = gettext("Gauge linearity"))
  tableGaugeLinearity$info <- gettext("The regression sigma (S), the absolute coefficient values multiplied by the process variation (linearity), R-squared, and the linearity as a percentage of the process variation.")

  tableGaugeLinearity$addColumnInfo(name = "S",  title = gettext("Std. error"), type = "number")
  tableGaugeLinearity$addColumnInfo(name = "rsq",       title = gettextf("R%1$s", "\u00B2"), type = "number")
  if (options[["manualProcessVariation"]]) {
    tableGaugeLinearity$addColumnInfo(name = "linearity", title = gettext("Linearity"), type = "number")
    tableGaugeLinearity$addColumnInfo(name = "percentLin", title = gettextf("%% Linearity"), type = "number")
  }

  plotBias <- createJaspPlot(title = gettext("Bias and linearity"), width = 500, height = 500)
  plotBias$info <- gettext("The linear relationship between the bias and the reference values, the reference values' means (red dots), and the values (black axes) given the linear equation.")
  plotProcessVar <- createJaspPlot(title = gettext("Percentage process variation graph"), width = 500, height = 500)
  plotProcessVar$info <- gettext("The percentage of linearity and bias relative to the process variation.")


  regressionError <- NULL
  if (ready) {
    # Error conditions
    if (length(dataset[[measurements]]) < 2) {
      tableRegression$setError(gettextf("t-test requires more than 1 measurement. %1$i valid measurement(s) detected in %2$s.", length(dataset[[measurements]]), measurements))
      return(tableRegression)
    }
    nReferences <- length(unique(dataset[[standards]]))
    if (nReferences != length(unique(dataset[[parts]]))) {
      tableRegression$setError(gettextf("Every unique part must have one corresponding reference value. %1$i reference values were found for %2$s unique parts.", nReferences, length(unique(dataset[[parts]]))))
      return(tableRegression)
    }
    if (any(table(dataset[[parts]]) < 2)) {
      singleMeasurementParts <- paste(names(which(table(dataset[[parts]]) < 2)), collapse = ", ")
      tableRegression$setError(gettextf("t-test requires more than 1 measurement per part. Less than 2 valid measurement(s) detected in Part(s) %s.", singleMeasurementParts))
      return(tableRegression)
    }
    variancePerPart <- tapply(dataset[[measurements]], dataset[[parts]], var)
    if (any(variancePerPart == 0)) {
      noVarParts <- paste(names(which(variancePerPart == 0)), collapse = ", ")
      tableRegression$setError(gettextf("t-test not possible. No variance detected in Part(s) %s.", noVarParts))
      return(tableRegression)
    }

    rawBiases <- dataset[[measurements]] - dataset[[standards]]
    biasPlotDf <- data.frame("Bias" = rawBiases, "Ref" = dataset[[standards]])
    if (nReferences < 2) {
      regressionError <- gettext("Linearity requires at least 2 different reference values.")
    } else {
      regressionFitRaw <- lm(Bias ~ Ref, biasPlotDf)
      if (regressionFitRaw$rank < 2)
        regressionError <- gettext("The linearity slope could not be estimated from the reference values.")
    }
  }

  linearityEstimable <- is.null(regressionError)
  if (!linearityEstimable)
    tableRegression$setError(regressionError)

  if (options[["biasTable"]])
    tablesAndGraphs[["tableGaugeBias"]] <- tableGaugeBias


  if (options[["linearityTable"]]) {
    tablesAndGraphs[["tableRegression"]] <- tableRegression
    if (linearityEstimable) {
      tablesAndGraphs[["tableEquation"]] <- tableEquation
      tablesAndGraphs[["tableGaugeLinearity"]] <- tableGaugeLinearity
    }
  }

  if (options[["linearityAndBiasPlot"]])
    tablesAndGraphs[["plotBias"]] <- plotBias

  if (options[["percentProcessVariationPlot"]])
    tablesAndGraphs[["plotProcessVar"]] <- plotProcessVar

  if (!ready)
    return(tablesAndGraphs)

  partsVec <- c()
  refsVec <- c()
  observedMeansVec <- c()
  biasesVec <- c()
  pValuesVec <- c()
  nVec <- c()
  varVec <- c()
  for (part in unique(dataset[[parts]])) {
    currentData <- dataset[dataset[[parts]] == part,]
    currentRef <- unique(currentData[[standards]]) # Check above establishes that length == 1
    currentMean <- mean(currentData[[measurements]], na.rm = TRUE)
    currentBias <- currentMean - currentRef
    currentPVal <-  t.test(currentData[[measurements]] - currentRef, mu = 0)$p.value

    partsVec <- c(partsVec, part)
    refsVec <- c(refsVec, currentRef)
    observedMeansVec <- c(observedMeansVec, currentMean)
    biasesVec <- c(biasesVec, currentBias)
    pValuesVec <- c(pValuesVec, currentPVal)
    nVec <- c(nVec, nrow(currentData))
    varVec <- c(varVec, var(currentData[[measurements]]))
  }

  biasDf <- data.frame("Part" = partsVec,
                       "Ref" = refsVec,
                       "ObservedMean" = observedMeansVec,
                       "Bias" = biasesVec,
                       "pvalue" = pValuesVec)

  meanBias <- mean(rawBiases)
  biasPlotMeanDf <- data.frame("meanBias" = biasesVec, "Ref" = refsVec)

  # t-test of the average bias against the repeatability (pooled within-reference SD), as in AIAG/Minitab;
  # the regression residual SD would also contain lack of fit (e.g. curvature) of the bias line
  pooledDf <- sum(nVec - 1)
  pooledSd <- sqrt(sum((nVec - 1) * varVec) / pooledDf)
  totalBiasT <- meanBias / (pooledSd / sqrt(sum(nVec)))
  totalBiasPValue <- 2 * pt(-abs(totalBiasT), pooledDf)

  fitBand <- NULL
  if (linearityEstimable) {
    regressionFit <- summary(regressionFitRaw)
    # index by name: summary() drops the rows of aliased coefficients
    coefficientsMatrix <- regressionFit$coefficients[c("(Intercept)", "Ref"), , drop = FALSE]
    coefficients <- unname(coefficientsMatrix[, "Estimate"])
    regressionFitConstant <- coefficients[1]
    regressionFitSlope <- coefficients[2]
    coefficientsSE <- unname(coefficientsMatrix[, "Std. Error"])
    regressionFitTvalues <- unname(coefficientsMatrix[, "t value"])
    regressionFitPvalues <- unname(coefficientsMatrix[, "Pr(>|t|)"])
    regressionFitSigma <- regressionFit$sigma
    regressionFitRsq <- regressionFit$r.squared
    plusOrMin <- if (regressionFitSlope > 0) "+" else "-"
    regressionEquation <- gettextf("Bias = %1$.2f %2$s %3$.2f * Reference value", regressionFitConstant, plusOrMin, abs(regressionFitSlope))
    fitBand <- predict(regressionFitRaw, data.frame("Ref" = range(biasPlotDf$Ref)), interval = "confidence")
  }

  # y limits: min bias to 2 x max bias. These cut off the biases, the zero line or the confidence band of the fitted line
  # (the ggplot then refits the line to the remaining points) when e.g. all biases are on one side of zero or the max bias is
  # (close to) zero: in that case use pretty breaks over the biases, zero and the band. The band is widest at the ends of Ref.
  yNeeded <- c(0, biasPlotDf$Bias, fitBand)
  yBreaks <- ggplot2::waiver()
  yLimits <- c(min(biasPlotDf$Bias, na.rm = TRUE), max(biasPlotDf$Bias, na.rm = TRUE) * 2)
  if (min(yNeeded, na.rm = TRUE) < yLimits[1] || max(yNeeded, na.rm = TRUE) > yLimits[2]) {
    yBreaks <- jaspGraphs::getPrettyAxisBreaks(yNeeded)
    yLimits <- range(yBreaks)
  }

  plotBiasPlotObject <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 0, lty = 2, color = "grey") +
    (if (linearityEstimable) ggplot2::geom_smooth(data = biasPlotDf, mapping = ggplot2::aes(x = Ref, y = Bias), method = "lm", color = "red")) +
    ggplot2::scale_x_continuous(name = gettext("Reference")) +
    ggplot2::geom_point(data = biasPlotDf, mapping = ggplot2::aes(x = Ref, y = Bias), size = 4, shape = "X") +
    ggplot2::geom_point(data = biasPlotMeanDf, mapping = ggplot2::aes(x = Ref, y = meanBias), fill = "red", shape = 21, col = "black", size = 4) +
    ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  plotBias$plotObject <- plotBiasPlotObject

  if (linearityEstimable) {
    tableRegression$setData(list(
      "predictor" = c(gettext("Intercept"), gettext("Slope")),
      "coefficient" = coefficients,
      "Tvalues" = regressionFitTvalues,
      "SEcoefficient" = coefficientsSE,
      "pvalue" = regressionFitPvalues))

    regressionEquationRow <- data.frame(formula = regressionEquation)
    tableEquation$addRows(regressionEquationRow)

    gaugeLinearityDataList <- list("S" = regressionFitSigma,
                                   "rsq" = regressionFitRsq)
  }

  gaugeBiasDataList <- list("part" = c(biasDf[["Part"]], gettext("Total")),
                            "referenceValue" = biasDf[["Ref"]],
                            "observedMean" = biasDf[["ObservedMean"]],
                            "bias" = c(biasDf[["Bias"]], meanBias),
                            "pvalue" = c(biasDf[["pvalue"]], totalBiasPValue))


  if (options[["manualProcessVariation"]]) {
    percentBiasParts <- abs(biasDf[["Bias"]]) / options[["manualProcessVariationValue"]] * 100
    percentBiasTotal <- abs(meanBias) / options[["manualProcessVariationValue"]] * 100
    gaugeBiasDataList[["percentBias"]] <- c(percentBiasParts, percentBiasTotal)

    plotProcessVarDf <- data.frame("Source" = factor(x = "Bias", levels = c("Linearity", "Bias")),
                                   "Percent" = percentBiasTotal)
    if (linearityEstimable) {
      linearity <- abs(regressionFitSlope) * options[["manualProcessVariationValue"]]
      percentLin <- (linearity / options[["manualProcessVariationValue"]]) * 100

      gaugeLinearityDataList[["linearity"]] <- linearity
      gaugeLinearityDataList[["percentLin"]] <- percentLin

      plotProcessVarDf <- data.frame("Source" = factor(x = c("Linearity", "Bias"), levels = c("Linearity", "Bias")),
                                     "Percent" = c(percentLin, percentBiasTotal)
      )
    }
    yBreaks <- jaspGraphs::getPrettyAxisBreaks(c(0, plotProcessVarDf[["Percent"]]))
    yLimits <- range(yBreaks)

    plotProcessVarPlotObject <- ggplot2::ggplot() +
      ggplot2::geom_col(data = plotProcessVarDf, mapping = ggplot2::aes(x = Source, y = Percent), fill = "gray", col = "black", linewidth = 1) +
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
      ggplot2::xlab("") +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()

    plotProcessVar$plotObject <- plotProcessVarPlotObject
  }

  tableGaugeBias$setData(gaugeBiasDataList)
  if (linearityEstimable)
    tableGaugeLinearity$setData(gaugeLinearityDataList)

  return(tablesAndGraphs)
}
