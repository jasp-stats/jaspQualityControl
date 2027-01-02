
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
msaAttributeInternal <- function(jaspResults, dataset, options, ...) {

  wideFormat <- options[["dataFormat"]] == "wideFormat"
  if (wideFormat){
    measurements <- unlist(options[["measurementsWideFormat"]])
    parts <- unlist(options[["partWideFormat"]])
    operators <- unlist(options[["operatorWideFormat"]])
    standards <- unlist(options[["standardWideFormat"]])
  } else {
    measurements <- unlist(options[["measurementLongFormat"]])
    parts <- unlist(options[["partLongFormat"]])
    operators <- unlist(options[["operatorLongFormat"]])
    standards <- unlist(options[["standardLongFormat"]])
  }

  numeric.vars <- measurements
  numeric.vars <- numeric.vars[numeric.vars != ""]
  factor.vars <- c(parts, operators, standards)
  factor.vars <- factor.vars[factor.vars != ""]

  # Ready
  if (wideFormat){
    ready <- (length(measurements) != 0 && !identical(operators, "") && !identical(parts, ""))
  } else {
    ready <- (!identical(measurements, "") && !identical(operators, "") && !identical(parts, ""))
  }


  # Ordinal ratings and standard are read as ordered factors, which keeps the order of their levels.
  ordinal.vars <- c(measurements[unlist(options[[if (wideFormat) "measurementsWideFormat.types" else "measurementLongFormat.types"]]) == "ordinal"],
                    standards[unlist(options[[if (wideFormat) "standardWideFormat.types" else "standardLongFormat.types"]]) == "ordinal"])

  if (is.null(dataset)) {
    dataset         <- .readDataSetToEnd(columns = setdiff(c(numeric.vars, factor.vars), ordinal.vars), columns.as.ordinal = ordinal.vars)
  }

  # Ordinal ratings (and standard) that are not numbers, e.g. "poor" < "fair" < "good", have no numbers for
  # Kendall's tau: it uses the order of their levels, which is lost once the columns are plain factors.
  ordinalRatings  <- dataset[numeric.vars]
  ordinalStandard <- if (standards != "") dataset[standards]

  # Ratings of nominal or ordinal variables arrive as factors: give them their numbers back, which Kendall's
  # tau and the rating correlations need.
  # Keep the same representation across columns when distinct labels map to the same number.
  # Otherwise, for example, "01" in one column and "1" in another would be conflated.
  categoryColumns <- c(numeric.vars, if (standards != "") standards)
  preserveNumericLabels <- .msaAttributeNumericLabelsCollide(dataset[categoryColumns])
  for (measurement in numeric.vars)
    dataset[[measurement]] <- .msaAttributeAsNumberIfPossible(dataset[[measurement]], preserveNumericLabels)
  # The standard is compared with the ratings, so it needs the same representation (e.g., 1 rather than "1.0").
  if (standards != "")
    dataset[[standards]] <- .msaAttributeAsNumberIfPossible(dataset[[standards]], preserveNumericLabels)

  # The scales of Kendall's tau for the ratings and standard that are not numbers. A standard in text shares the
  # scale of ratings in text, so that its levels cannot run in another order than theirs.
  ratingsText   <- !all(vapply(dataset[numeric.vars], is.numeric, logical(1)))
  standardText  <- standards != "" && !is.numeric(dataset[[standards]])
  sharedScale   <- if (ratingsText && standardText) .msaAttributeOrdinalScale(c(ordinalRatings, ordinalStandard))
  ratingScale   <- if (!is.null(sharedScale)) sharedScale else .msaAttributeOrdinalScale(ordinalRatings)
  standardScale <- if (!standardText) NULL else if (ratingsText) sharedScale else .msaAttributeOrdinalScale(ordinalStandard)

  # Check for missing values and infinity
  .hasErrors(dataset, type = c('infinity', 'missingValues'),
             all.target = c(measurements, standards, operators, parts),
             exitAnalysisIfErrors = TRUE)

  if (ready)
    .msaAttributeCheckDesign(dataset, operators, parts, standards, wideFormat)

  if (!wideFormat && ready) {
    # Trial number of each rating within its appraiser and part, in data order.
    trial   <- stats::ave(seq_len(nrow(dataset)), .msaAttributeKey(dataset[[operators]]), .msaAttributeKey(dataset[[parts]]),
                          FUN = seq_along)
    dataset <- cbind(dataset, data.frame(index = paste0("V", trial)))
    dataset <- tidyr::spread(dataset, index, measurements)
    measurements <- paste0("V", seq_len(max(trial)))

    if (standards != "")
      dataset <- dataset[,c(operators, parts, measurements,standards)]
    else
      dataset <- dataset[,c(operators, parts, measurements)]
  }

  # Agreement between appraisers, Fleiss' kappa between appraisers, Kendall's tau and the
  # rating correlations compare the appraisers' rows position by position.
  if (ready)
    dataset <- .msaAttributeOrderByAppraiserAndPart(dataset, operators, parts)


  # Error handling

  if (identical(standards, "") && !identical(options[["positiveReference"]], "") && options[["cohensKappa"]]) {
    jaspResults[["tableReference"]] <- createJaspContainer(title = gettext("Reference tables and plots"))
    jaspResults[["tableReference"]]$position <- 10
    jaspResults[["tableReference"]]$dependOn(c("positiveReference", "standardLongFormat", "standardWideFormat"))

    Container <- jaspResults[["tableReference"]]

    tableReference <- createJaspTable(title = gettext("Reference tables and plots"))
    tableReference$setError(gettext("Please insert a reference value before specifying a positive reference."))

    Container[["TableError"]] <- tableReference

    return()
  }


  # Attribute Agreement Analysis Table & Graph
  if (length(measurements) == 0) {
    if (is.null(jaspResults[["AAAtableGraphs"]])) {
      jaspResults[["AAAtableGraphs"]] <- createJaspContainer(gettext("Attributes agreement analysis"))
      jaspResults[["AAAtableGraphs"]]$position <- 16
    }
    jaspResults[["AAAtableGraphs"]] <- .aaaTableGraphs(ready = ready, dataset = dataset, measurements = measurements,
                                                       parts = parts, operators = operators, options =  options, standards = standards)
  }else{
    if (is.null(jaspResults[["AAAtableGraphs"]])) {
      jaspResults[["AAAtableGraphs"]] <- createJaspContainer(gettext("Attributes agreement analysis"))
      jaspResults[["AAAtableGraphs"]]$position <- 16
    }
    jaspResults[["AAAtableGraphs"]] <- .aaaTableGraphs(ready = ready, dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, standards = standards)
  }

  # Cohen's Kappa Operator vs Standard
  if (options[["cohensKappa"]] && ready) {
    if (is.null(jaspResults[["cohensKappa"]])) {
      jaspResults[["cohensKappa"]] <- createJaspContainer(gettext("Cohen's kappa"))
      jaspResults[["cohensKappa"]]$position <- 18
    }

    jaspResults[["cohensKappa"]] <- .cohensKappa(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, standards = standards)
    jaspResults[["cohensKappaCor"]] <- .corCohenTable(ready = ready, dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options)
  }


  # Fleiss' Kappa
  if (options[["fleissKappa"]] && ready) {
    if (is.null(jaspResults[["fleissKappa"]])) {
      jaspResults[["fleissKappa"]] <- createJaspContainer(gettext("Cohen's kappa"))
      jaspResults[["fleissKappa"]]$position <- 19
    }

    jaspResults[["fleissKappa"]] <- .fleissKappa(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, standards = standards)

  }

  # Kendall Tau
  if (options[["kendallsTau"]] && ready) {
    if (is.null(jaspResults[["KendallTau"]])) {
      jaspResults[["KendallTau"]] <- createJaspContainer(gettext("Kendall's tau"))
      jaspResults[["KendallTau"]]$position <- 20
    }

    jaspResults[["KendallTau"]] <- .kendallTau(dataset = dataset, measurements = measurements, parts = parts, operators = operators, options =  options, standards = standards, ready = ready,
                                              ratingScale = ratingScale, standardScale = standardScale)


  }
  return()
}


.cohensKappa <- function(dataset, measurements, parts, operators, standards, options) {

  dataset <- tidyr::gather(dataset, Repetition, Measurement, measurements[1]:measurements[length(measurements)], factor_key=TRUE)

  table <- createJaspTable(title = gettext("Cohen's kappa for appraiser vs standard"))

  table$dependOn(c("cohensKappa"))

  table$addColumnInfo(name = "Appraiser",  title = gettext("Appraiser"), type = "string")
  table$addColumnInfo(name = "CK", title = gettext("Cohen's kappa"), type = "number")

  appraiserVector <- vector(mode = "character")
  kappaVector <- vector(mode = "numeric")
  for (i in 1:length(unique(dataset[[operators]]))) {
    appraiser <- as.character(unique(dataset[[operators]])[i])
    appraiserVector[i] <- appraiser
    onlyAppraiser <- subset(dataset, dataset[operators] == appraiser)
    kappaFrame <- data.frame(standard = onlyAppraiser[[standards]], measurement = onlyAppraiser[["Measurement"]])
    kappa <- psych::cohen.kappa(kappaFrame)
    kappaVector[i] <- kappa$kappa
  }

  allKappa <- psych::cohen.kappa(data.frame(standard = dataset[[standards]], measurement = dataset[["Measurement"]]))
  appraiserVector <- c(appraiserVector, "All")
  kappaVector <- c(kappaVector, allKappa$kappa)

  table$setData(list(      "Appraiser"       = appraiserVector,
                           "CK"              = kappaVector))

  return(table)
}

.corCohenTable <- function(dataset, ready, measurements, parts, operators, options) {

  table <- createJaspTable(title = gettext("Correlations between appraisers' ratings"))
  table$dependOn(c("cohensKappa"))
  table$addColumnInfo(name = "appraiserVector",  title = gettext("Appraiser"), type = "string")

  appraiserVector <- vector(mode = "character")
  listRatings <- list()
  for (i in 1:length(unique(dataset[[operators]]))) {
    appraiser <- as.character(unique(dataset[[operators]])[i])
    appraiserVector[i] <- appraiser
    onlyAppraiser <- subset(dataset, dataset[operators] == appraiser)

    DataPerAppriaser <- as.matrix(onlyAppraiser[measurements])

    if (!is.numeric(DataPerAppriaser))
      DataPerAppriaser <- (DataPerAppriaser == options[["positiveReference"]]) * 1

    listRatings[[appraiser]] <- DataPerAppriaser
    table$addColumnInfo(name = appraiser,  title = gettext(appraiser), type = "integer")

  }

  corMatrix <- diag(length(appraiserVector))
  dimnames(corMatrix) <- list(appraiserVector, appraiserVector)
  for (i in seq_along(appraiserVector))
    for (j in seq_along(appraiserVector)[-i])
      corMatrix[i, j] <- .msaAttributeAllTrialPairsCor(listRatings[[i]], listRatings[[j]])

  cors <- round(corMatrix, 2)
  diag(cors) <- "-"
  cors <- cbind(appraiserVector, cors)

  if (!any(options[["positiveReference"]] == as.character(unique(unlist(dataset[measurements])))) && !identical(options[["positiveReference"]], "") && !options[["kendallsTau"]])
    table$setError(gettext("Please inseret a vaild positive reference as used in the results variables."))


  table$setData(cors)
  return(table)
}

# Correlation of two appraisers' ratings (parts x trials, rows matched by part), pairing every trial of
# one appraiser with every trial of the other on the same part. Trial numbers only label repeated ratings
# of a part, so pairing trial k with trial k would depend on them; with one trial both are the same.
.msaAttributeAllTrialPairsCor <- function(ratings1, ratings2) {
  pairs <- expand.grid(trial1 = seq_len(ncol(ratings1)), trial2 = seq_len(ncol(ratings2)))
  x     <- as.vector(ratings1[, pairs[["trial1"]], drop = FALSE])
  y     <- as.vector(ratings2[, pairs[["trial2"]], drop = FALSE])
  return(stats::cor(x, y))
}

# irr::kappam.fleiss (>= 0.85) drops a single-column data.frame to a vector in its
# internal NA-omit step, so ncol() is NULL and it errors on `1:nr`. Degenerate
# single-column input has no within-agreement; return NaN as older irr versions did.
# The ratings are passed as text: kappam.fleiss calls as.matrix(), which formats the numbers of a data.frame that
# also has a factor column to a common width (" 1", "-1"), so they would no longer match the factor's labels ("1").
.fleissKappaValue <- function(ratings) {
  ratings <- as.data.frame(lapply(ratings, as.character))
  value <- try(irr::kappam.fleiss(ratings)$value, silent = TRUE)
  if (jaspBase::isTryError(value))
    return(NaN)
  return(value)
}

.fleissKappa <- function(dataset, measurements, parts, operators, standards, options) {

  table <- createJaspTable(title = gettext("Fleiss' kappa"))

  table$dependOn(c("fleissKappa"))

  table$addColumnInfo(name = "appraiser",  title = gettext("Appraiser"), type = "string")
  table$addColumnInfo(name = "within", title = gettext("Within appraisers"), type = "number")
  if (standards != "")
    table$addColumnInfo(name = "vsStandard", title = gettext("Appraiser vs standard"), type = "number")
  table$addColumnInfo(name = "between", title = gettext("Between appraisers"), type = "number")

  appraiserVector <- vector(mode = "character")
  kappaWithinVector <- vector(mode = "numeric")
  kappaBetweenVector <- vector(mode = "numeric")
  kappaStandardVector <- vector(mode = "numeric")
  listBetween <- list()

  for (i in 1:length(unique(dataset[[operators]]))) {
    appraiser <- as.character(unique(dataset[[operators]])[i])
    appraiserVector[i] <- appraiser
    onlyAppraiser <- subset(dataset, dataset[operators] == appraiser)

    # Within
    kappaWithinVector[i] <- .fleissKappaValue(onlyAppraiser[measurements])

    # Versus Standard: as in Minitab, the kappa of each trial with the standard as another trial, averaged
    # over trials. It depends on which rating is trial k (long format: the k-th row of that appraiser and part).
    if (standards != "") {
      Kappa0 <- NULL
      count = 0
      for (j in measurements){
        count = count + 1
        Kappa0[count] <- .fleissKappaValue(cbind(onlyAppraiser[j], onlyAppraiser[[standards]]))
      }
      kappaStandardVector[i] <- mean(Kappa0)
    }

    # Between
    listBetween[[i]] <- onlyAppraiser[measurements]
  }

  kappaBetweenVector <- c(rep(NA,length(unique(dataset[[operators]]))), .fleissKappaValue(as.data.frame(listBetween)))
  appraiserVector <- c(appraiserVector, 'All')

  if (standards != "") {
    kappaStandardVector <- c(kappaStandardVector, mean(kappaStandardVector))
    table$setData(list(      "appraiser"       = appraiserVector,
                             "within"          = kappaWithinVector,
                             "vsStandard"      = kappaStandardVector,
                             "between"         = kappaBetweenVector))
    if (options[["dataFormat"]] == "longFormat" && length(measurements) > 1)
      table$addFootnote(gettext("Averaged over trials; trial k is the k-th row of an appraiser and part in the data."),
                        colNames = "vsStandard")
  }
  else{
    table$setData(list(      "appraiser"       = appraiserVector,
                             "within"          = kappaWithinVector,
                             "between"         = kappaBetweenVector))
  }

  return(table)
}

.aaaTableGraphs <- function(ready, dataset, measurements, parts, operators, standards, options) {

  AAA <- createJaspContainer(gettext("Attributes agreement analysis"))
  AAA$dependOn(c("measurementsWideFormat", "measurementLongFormat", "partWideFormat", "partLongFormat", "operatorWideFormat",
                 "operatorLongFormat", "standardLongFormat", "standardWideFormat"))

  if (standards != "") {
    tableWithin <- createJaspTable(title = gettext("Within appraisers"))
    tableWithin$info <- gettextf("The agreement between the inspected items and operators, with a 95%% confidence interval.")
    tableBetween <- createJaspTable(title = gettext("Between appraisers"))
    tableBetween$info <- gettextf("The agreement between the different operators, with a 95%% confidence interval.")
    tableEachVsStandard <- createJaspTable(title = gettext("Each appraiser vs standard"))
    tableEachVsStandard$info <- gettextf("The agreement between the known standard and the inspected items per operator, with a 95%% confidence interval.")
    tableAllVsStandard <- createJaspTable(title = gettext("All appraisers vs standard"))
    tableAllVsStandard$info <- gettextf("The agreement between all operators and the known standard, with a 95%% confidence interval.")


    allTables <- list(tableWithin, tableBetween, tableEachVsStandard, tableAllVsStandard)

    for (table in allTables[c(1,3)]) {
      table$addColumnInfo(name = "Appraiser",  title = gettext("Appraiser"), type = "string")
    }

    for (table in allTables) {
      table$addColumnInfo(name = "Inspected", title = gettext("Inspected"), type = "integer")
      table$addColumnInfo(name = "Matched", title = gettext("Matched"), type = "integer")
      table$addColumnInfo(name = "Percent", title = gettext("Percent"), type = "number")
      table$addColumnInfo(name = "CIL", title = gettext("Lower"), type = "integer", overtitle = gettextf("Confidence interval of 95%%"))
      table$addColumnInfo(name = "CIU", title = gettext("Upper"), type = "integer", overtitle = gettextf("Confidence interval of 95%%"))
    }

    if (ready) {
      appraiserVector <- as.character(unique(dataset[[operators]]))
      numberInspected <- length(unique(dataset[[parts]]))

      for (measurement in measurements) {
        dataset[measurement] <- as.character(dataset[[measurement]])
        dataset[standards] <- as.character(dataset[[standards]])
      }
      # Only the miss and false alarm rates need matching binary categories; agreement does not.
      twoCategories <- length(unique(unlist(dataset[measurements]))) == 2 && length(unique(dataset[[standards]])) == 2
      matchingCategories <- setequal(unique(unlist(dataset[measurements])), unique(dataset[[standards]]))

      matchesWithin <- vector(mode = "numeric")

      for (i in 1:length(appraiserVector)) {
        onlyAppraiser <- subset(dataset, dataset[operators] == appraiserVector[i])

        if (any(is.na(onlyAppraiser[measurements]))) {
          table$setError(gettextf("Invalid values (NA) found in appraiser %s.", appraiserVector[i]))
          return(table)
        }
        matchesWithin[i] <- .countRowMatches(onlyAppraiser[measurements])
      }

      percentWithin <- matchesWithin / numberInspected* 100

      matchesEachVsStandard <- vector(mode = "numeric")

      for (i in 1:length(appraiserVector)) {
        onlyAppraiser <- subset(dataset, dataset[operators] == appraiserVector[i])
        matchesEachVsStandard[i] <- .countRowMatches(onlyAppraiser[c(measurements, standards)])
      }


      percentEachVsStandard <- matchesEachVsStandard / numberInspected* 100

      reshapeData <- data.frame(subset(dataset, dataset[[operators]] == unique(dataset[[operators]])[1])[standards])
      for (i in 1:length(appraiserVector)) {
        appraiser <- as.character(unique(dataset[[operators]])[i])
        reshapeData <- cbind(reshapeData, subset(dataset, dataset[operators] == appraiser)[measurements])
      }

      matchesBetween <- .countRowMatches(reshapeData[2:ncol(reshapeData)])
      percentBetween <- matchesBetween / numberInspected* 100

      matchesAllVsStandard <- .countRowMatches(reshapeData)
      percentAllVsStandard <- matchesAllVsStandard / numberInspected* 100

      if (length(measurements) == 1 & !options[["kendallsTau"]]) {
        tableWithin$setError(gettext("More than 1 measurement per operator required."))
      }else{
        tableDecisions <- createJaspTable(title = gettext("Study effectiveness summary"))
        tableDecisions$info <- gettext("The effectiveness, miss rate, and false alarm rate per operator, with an acceptance evaluation. Miss rate: percentage of ratings of bad parts (standard = reject category) rated as the accept category (bad part accepted). False alarm rate: percentage of ratings of good parts (standard = accept category) rated as the reject category (good part rejected). A footnote names the accept category used.")
        tableDecisions$addColumnInfo(name = "Appraiser", title = gettext("Appraiser"), type = "string")
        tableDecisions$addColumnInfo(name = "Effectiveness", title = gettext("Effectiveness"), type = "string")
        tableDecisions$addColumnInfo(name = "Miss", title = gettext("Miss rate"), type = "string")
        tableDecisions$addColumnInfo(name = "False", title = gettext("False alarm rate"), type = "string")

        if (!any(options[["positiveReference"]] == as.character(unique(unlist(dataset[measurements])))) && !identical(options[["positiveReference"]], "") && !options[["kendallsTau"]])
          tableDecisions$setError(gettext("Please inseret a vaild positive reference as used in the results variables."))
        else if (!twoCategories && !identical(options[["positiveReference"]], "") && !options[["kendallsTau"]])
          tableDecisions$setError(gettext("The miss rate and false alarm rate need exactly two categories in the results and the standard."))
        else if (!matchingCategories && !identical(options[["positiveReference"]], "") && !options[["kendallsTau"]])
          tableDecisions$setError(gettext("The results and the standard must have the same categories to calculate miss and false alarm rates."))

        if (!options[["kendallsTau"]] && !identical(standards, "") && !identical(options[["positiveReference"]], "") && any(options[["positiveReference"]] == dataset[measurements]) && twoCategories && matchingCategories) {
          # Miss = bad part accepted, false alarm = good part rejected, so both are relative to the accept category.
          # The ratings have exactly two categories (twoCategories): the positive reference and the other one.
          positiveRef <- options[["positiveReference"]]
          otherCategory <- setdiff(unique(as.character(unlist(dataset[measurements]))), positiveRef)
          if (options[["positiveReferenceCategory"]] == "accept") {
            goodCategory <- positiveRef
            badCategory  <- otherCategory
          } else {
            goodCategory <- otherCategory
            badCategory  <- positiveRef
          }
          Misses <- vector()
          Falses <- vector()
          for (i in 1:length(appraiserVector)) {
            #Miss Rate
            dat_Neg <- subset(dataset, dataset[operators] == appraiserVector[i] & dataset[standards] != goodCategory)
            Misses[i] = sum(as.character(unlist(dat_Neg[measurements])) == goodCategory) / length(unlist(dat_Neg[measurements])) * 100

            #False Rate
            dat_Pos <- subset(dataset, dataset[operators] == appraiserVector[i] & dataset[standards] == goodCategory)
            Falses[i] = sum(as.character(unlist(dat_Pos[measurements])) != goodCategory) / length(unlist(dat_Pos[measurements])) * 100
          }

          tableDecisions$setData(list("Appraiser"     = appraiserVector,
                                      "Effectiveness" = .decisionNote(percentEachVsStandard),
                                      "Miss" = .decisionNote(Misses, type = "Miss"),
                                      "False" = .decisionNote(Falses, type = "Falses")))
          tableDecisions$addFootnote(gettextf("Acceptable: x >= 90%% (effectiveness), x =< 2%% (miss rate), x =< 5%% (false alarm rate)"))
          tableDecisions$addFootnote(gettextf("Marginally acceptable: x >= 80%% (effectiveness), x =< 5%% (miss rate), x =< 10%% (false alarm rate)"))
          tableDecisions$addFootnote(gettextf("Unacceptable: x < 80%% (effectiveness), x > 5%% (miss rate), x > 10%% (false alarm rate)"))
          tableDecisions$addFootnote(gettextf("Accept (good) category: %1$s. Miss rate: percentage of ratings of parts with standard %2$s that are %1$s. False alarm rate: percentage of ratings of parts with standard %1$s that are %2$s.",
                                              goodCategory, badCategory))
        }

        CIWithin <- .AAACI(matchesWithin, rep(numberInspected, length(appraiserVector)))
        tableWithin$setData(list(      "Appraiser"       = appraiserVector,
                                       "Inspected"       = rep(numberInspected, length(appraiserVector)),
                                       "Matched"         = matchesWithin,
                                       "Percent"         = round(percentWithin, 2),
                                       "CIL" = CIWithin$lower,
                                       "CIU" = CIWithin$upper))
      }

      CIEachVsStandard <- .AAACI(matchesEachVsStandard, rep(numberInspected, length(appraiserVector)))
      tableEachVsStandard$setData(list("Appraiser"     = appraiserVector,
                                       "Inspected"       = rep(numberInspected, length(appraiserVector)),
                                       "Matched"         = matchesEachVsStandard,
                                       "Percent"         = round(percentEachVsStandard, 2),
                                       "CIL" = CIEachVsStandard$lower,
                                       "CIU" = CIEachVsStandard$upper))

      CIBetween <- .AAACI(matchesBetween, rep(numberInspected, length(appraiserVector)))
      tableBetween$setData(list(     "Inspected"       = numberInspected,
                                     "Matched"         = matchesBetween,
                                     "Percent"         = round(percentBetween, 2),
                                     "CIL" = unique(CIBetween$lower),
                                     "CIU" = unique(CIBetween$upper)))

      CIAllVsStandard <- .AAACI(matchesAllVsStandard, rep(numberInspected, length(appraiserVector)))
      tableAllVsStandard$setData(list("Inspected"      = numberInspected,
                                      "Matched"         = matchesAllVsStandard,
                                      "Percent"         = round(percentAllVsStandard,2),
                                      "CIL" = unique(CIAllVsStandard$lower),
                                      "CIU" = unique(CIAllVsStandard$upper)))
    }

    AAA[["Within"]] <- tableWithin
    AAA[["Between"]] <- tableBetween
    AAA[["EachVsStandard"]] <- tableEachVsStandard
    AAA[["AllVsStandard"]] <- tableAllVsStandard

    if (ready) {

      if (length(measurements) > 1) {
        plotWithin <- createJaspPlot(title = "Within Appraisers", width = 500, height = 500)
        plotWithin$info <- gettext("The agreement percentages within appraisers and their confidence intervals.")

        withinDataframe <- data.frame(x = appraiserVector, y = percentWithin)

        pw <- ggplot2::ggplot(withinDataframe, ggplot2::aes(x = x, y = y)) +
          jaspGraphs::geom_point() +
          ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10))+
          ggplot2::geom_errorbar(ggplot2::aes(ymin = c(CIWithin$lower),
                                              ymax = c(CIWithin$upper))) +
          jaspGraphs::geom_rangeframe() +
          jaspGraphs::themeJaspRaw() +
          ggplot2::ylab("Percent") +
          ggplot2::xlab("Appraiser")
        plotWithin$plotObject <- pw

        AAA[["PlotWithin"]] <- plotWithin
      }

      plotVs <- createJaspPlot(title = "Each Appraiser vs Standard", width = 500, height = 500)
      plotVs$info <- gettext("The agreement percentages of each appraiser versus the standard and their confidence intervals.")

      vsDataframe <- data.frame(x = appraiserVector, y = percentEachVsStandard)

      pvs <- ggplot2::ggplot(vsDataframe, ggplot2::aes(x = x, y = y)) +
        jaspGraphs::geom_point() +
        ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
        ggplot2::geom_errorbar(ggplot2::aes(ymin = c(CIEachVsStandard$lower),
                                            ymax = c(CIEachVsStandard$upper))) +
        jaspGraphs::geom_rangeframe() +
        jaspGraphs::themeJaspRaw() +
        ggplot2::ylab("Percent") +
        ggplot2::xlab("Appraiser")

      plotVs$plotObject <- pvs

      AAA[["PlotVs"]] <- plotVs
    }

  } else{
    tableWithin <- createJaspTable(title = gettext("Within appraisers"))
    tableWithin$info <- gettextf("The agreement between the inspected items and operators, with a 95%% confidence interval.")
    tableBetween <- createJaspTable(title = gettext("Between appraisers"))
    tableBetween$info <- gettextf("The agreement between the different operators, with a 95%% confidence interval.")


    allTables <- list(tableWithin, tableBetween)

    for (table in allTables[1:2]) {
      table$addColumnInfo(name = "Appraiser",  title = gettext("Appraiser"), type = "string")
    }

    for (table in allTables) {
      table$addColumnInfo(name = "Inspected", title = gettext("Inspected"), type = "integer")
      table$addColumnInfo(name = "Matched", title = gettext("Matched"), type = "integer")
      table$addColumnInfo(name = "Percent", title = gettext("Percent"), type = "number")
      table$addColumnInfo(name = "CIL", title = gettext("Lower"), type = "integer", overtitle = gettextf("Confidence interval of 95%%"))
      table$addColumnInfo(name = "CIU", title = gettext("Upper"), type = "integer", overtitle = gettextf("Confidence interval of 95%%"))

    }

    if (ready) {
      appraiserVector <- as.character(unique(dataset[[operators]]))
      numberInspected <- length(unique(dataset[[parts]]))

      for (measurement in measurements) {
          dataset[measurement] <- as.character(dataset[[measurement]])
      }

      matchesWithin <- vector(mode = "numeric")

      for (i in 1:length(appraiserVector)) {
        onlyAppraiser <- subset(dataset, dataset[operators] == appraiserVector[i])
        matchesWithin[i] <- .countRowMatches(onlyAppraiser[measurements])
      }

      percentWithin <- matchesWithin / numberInspected* 100


      reshapeData <- data.frame(subset(dataset, dataset[[operators]] == unique(dataset[[operators]])[1])[measurements])
      for (i in 1:length(appraiserVector)) {
        appraiser <- as.character(unique(dataset[[operators]])[i])
        reshapeData <- cbind(reshapeData, subset(dataset, dataset[operators] == appraiser)[measurements])
      }

      matchesBetween <- .countRowMatches(reshapeData[2:ncol(reshapeData)])
      percentBetween <- matchesBetween / numberInspected* 100

      if (length(measurements) == 1 && !options[["kendallsTau"]]) {
        tableWithin$setError(gettext("More than one measurement per operator required."))
      }else{
        CIWithin <- .AAACI(matchesWithin, rep(numberInspected, length(appraiserVector)))
        tableWithin$setData(list(      "Appraiser"       = appraiserVector,
                                       "Inspected"       = rep(numberInspected, length(appraiserVector)),
                                       "Matched"         = matchesWithin,
                                       "Percent"         = round(percentWithin, 2),
                                       "CIL" = CIWithin$lower,
                                       "CIU" = CIWithin$upper))
      }

      CIBetween <- .AAACI(matchesBetween, rep(numberInspected, length(appraiserVector)))
      tableBetween$setData(list(     "Inspected"       = c(numberInspected),
                                     "Matched"         = c(matchesBetween),
                                     "Percent"         = round(percentBetween, 2),
                                     "CIL" = unique(CIBetween$lower),
                                     "CIU" = unique(CIBetween$upper)))
    }

    AAA <- createJaspContainer(gettext("Attributes agreement analysis"))

    AAA$dependOn(c("measurementsWideFormat", "measurementLongFormat", "partWideFormat", "partLongFormat", "operatorWideFormat",
                   "operatorLongFormat", "standardLongFormat", "standardWideFormat"))

    AAA[["Within"]] <- tableWithin
    AAA[["Between"]] <- tableBetween

    if (ready) {

      if (length(measurements) > 1) {
        plotWithin <- createJaspPlot(title = "Within Appraisers", width = 500, height = 500)
        plotWithin$info <- gettext("The agreement percentages within appraisers and their confidence intervals.")

        withinDataframe <- data.frame(x = appraiserVector, y = percentWithin)

        pw <- ggplot2::ggplot(withinDataframe, ggplot2::aes(x = x, y = y)) +
          jaspGraphs::geom_point() +
          ggplot2::ylab("Percent") +
          ggplot2::xlab("Appraiser") +
          ggplot2::scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
          ggplot2::geom_errorbar(ggplot2::aes(ymin = c(CIWithin$lower),
                                              ymax = c(CIWithin$upper))) +
          jaspGraphs::geom_rangeframe() +
          jaspGraphs::themeJaspRaw()

        plotWithin$plotObject <- pw

        AAA[["PlotWithin"]] <- plotWithin
      }
    }
  }

  if (options[["kendallsTau"]]) {
    AAA[["Within"]] <- NULL
    AAA[["Between"]] <- tableBetween

    if (standards != ""){
      AAA[["EachVsStandard"]] <- tableEachVsStandard
      AAA[["AllVsStandard"]] <- tableAllVsStandard
    }

  } else {
    AAA[["Within"]] <- tableWithin
    AAA[["Between"]] <- tableBetween

    if (standards != ""){
      AAA[["EachVsStandard"]] <- tableEachVsStandard
      AAA[["AllVsStandard"]] <- tableAllVsStandard
    }

    if (ready && length(standards) == 1L && !identical(standards, "") &&
        !identical(options[["positiveReference"]], "") && length(measurements) > 1)
      AAA[["StudyEffectiveness"]] <- tableDecisions
  }
  return(AAA)
}

# One integer per distinct ID, in sorted order. Checks, trial numbering and sorting all use this key, so
# they agree on which rows hold the same part (no locale collation ties, no 15-digit string rounding).
.msaAttributeKey <- function(x) {
  return(match(x, sort(unique(x))))
}

# Cross-appraiser agreement compares the appraisers' ratings part by part, so every appraiser must rate
# every part equally often (wide format: in one row), and each part needs one reference value. Checked on
# the raw data, as the long-to-wide reshape fails or hides missing trials as NA otherwise.
.msaAttributeCheckDesign <- function(dataset, operators, parts, standards, wideFormat) {
  keys <- data.frame(appraiser = .msaAttributeKey(dataset[[operators]]),
                     part      = .msaAttributeKey(dataset[[parts]]))

  if (!.checkIfCrossed(keys, "appraiser", "part"))
    .quitAnalysis(gettext("Each appraiser must rate each part, and each part the same number of times."))

  if (wideFormat && any(table(keys) != 1))
    .quitAnalysis(gettext("Each appraiser must have exactly one row per part."))

  if (standards != "" && any(tapply(dataset[[standards]], keys[["part"]], function(x) length(unique(x)) > 1)))
    .quitAnalysis(gettext("Each part must have a single reference value."))
}

# Rows ordered by appraiser (in order of appearance), then by part, so that row k of every
# appraiser holds the same part even when the data are in run order.
.msaAttributeOrderByAppraiserAndPart <- function(dataset, operators, parts) {
  appraiserKey <- match(dataset[[operators]], unique(dataset[[operators]]))
  partKey      <- .msaAttributeKey(dataset[[parts]])
  return(dataset[order(appraiserKey, partKey), , drop = FALSE])
}

.countRowMatches <- function(data) {
  count <- 0
  for (i in 1:nrow(data)) {
    matches <- unlist(data[i,]) == data[i,1]
    if (all(matches))
      count <- count + 1
  }
  return(count)
}


# Distinct labels must not collapse to the same number across ratings and the standard.
.msaAttributeNumericLabelsCollide <- function(columns) {
  labels <- unique(unlist(lapply(columns, as.character), use.names = FALSE))
  numbers <- suppressWarnings(as.numeric(labels))
  anyDuplicated(numbers[!is.na(numbers)]) > 0
}

# A factor (or character vector) whose values are all numbers, e.g. ratings 1 to 5, as those numbers;
# anything else as a plain factor or character vector. as.numeric() on the factor itself would give the level
# codes instead.
.msaAttributeAsNumberIfPossible <- function(x, preserveNumericLabels = FALSE) {
  if (is.numeric(x))
    return(x)

  values  <- as.character(x)
  numbers <- suppressWarnings(as.numeric(values))

  if (!preserveNumericLabels && all(is.na(numbers) == is.na(values)))
    return(numbers)

  if (is.ordered(x))
    return(factor(x, ordered = FALSE))

  return(x)
}

# The levels of ordinal (ordered factor) columns merged into one scale, the scale of Kendall's tau when the
# ratings are not numbers. Columns may lack some levels (e.g., a trial without every category), but the order of
# their levels must be consistent and leave only one possible order of all levels. NULL when a column is not
# ordinal, or the orders conflict or leave the order of some levels open.
.msaAttributeOrdinalScale <- function(columns) {
  if (length(columns) == 0 || !all(vapply(columns, is.ordered, logical(1))))
    return(NULL)

  levelsPerColumn <- lapply(columns, levels)
  remaining       <- unique(unlist(levelsPerColumn))
  # level `from` precedes level `to`: consecutive levels of a column
  from            <- unlist(lapply(levelsPerColumn, utils::head, -1))
  to              <- unlist(lapply(levelsPerColumn, utils::tail, -1))
  scale           <- character(0)

  # topological order: exactly one level without a predecessor at every step
  while (length(remaining) > 0) {
    first <- remaining[!remaining %in% to]
    if (length(first) != 1)
      return(NULL)

    scale     <- c(scale, first)
    remaining <- setdiff(remaining, first)
    to        <- to[from != first]
    from      <- from[from != first]
  }

  return(scale)
}

# The values of the columns as numbers for Kendall's tau: the numbers themselves, or the positions of ordinal
# values in the order of their levels (scale). NULL when the columns are neither numbers nor ordinal.
.msaAttributeKendallValues <- function(columns, scale) {
  isNumber <- vapply(columns, is.numeric, logical(1))

  if (all(isNumber))
    return(columns)

  if (any(isNumber) || is.null(scale))
    return(NULL)

  return(as.data.frame(lapply(columns, function(x) match(as.character(x), scale))))
}

.kendallTau <- function(dataset, measurements, parts, operators, standards, options, ready, ratingScale, standardScale) {

  operatorVector <- as.character(unique(dataset[[operators]]))

  table <- createJaspTable(title = gettext("Kendall's tau"))
  table$info <- gettext("Kendall's tau-b between each pair of operators and, if a standard is given, between each operator and the standard. With more than one trial, operator vs standard is the tau-b of each trial with the standard, averaged over trials (in the \"Single column\" format, an operator's k-th rating of a part, in data order, is trial k); between two operators, tau-b is computed over all combinations of the two operators' ratings of the same part, so it does not depend on the order of the trials.")

  table$dependOn(c("kendallsTau", "measurementsWideFormat", "measurementLongFormat", "partWideFormat", "partLongFormat",
                   "operatorWideFormat", "operatorLongFormat", "standardLongFormat", "standardWideFormat"))

  if (!ready & options[["kendallsTau"]])
    return(table)

  # Ratings and standard as numbers, or as the positions of their levels when they are ordinal
  ratingsRanked  <- !all(vapply(dataset[measurements], is.numeric, logical(1)))
  standardRanked <- standards != "" && !is.numeric(dataset[[standards]])
  ratingValues   <- .msaAttributeKendallValues(dataset[measurements], ratingScale)
  standardValues <- if (standards != "") .msaAttributeKendallValues(dataset[standards], standardScale)

  if (is.null(ratingValues)) {
    table$setError(gettext("Kendall's tau is only available for numeric or ordinal measurements, with the same order of the levels in every column."))
  } else if (standards != "" && is.null(standardValues)) {
    table$setError(gettext("Kendall's tau is only available for a numeric standard or an ordinal standard with the same order of the levels as the ratings."))
  } else if (length(unique(unlist(ratingValues))) <= 2) {
    table$setError(gettext("Kendall's tau is only available for non-binary measurements."))
  } else{
    dataset[measurements] <- ratingValues
    if (standards != "")
      dataset[[standards]] <- standardValues[[1]]
    table$addColumnInfo(name = "Operator",  title = gettext("Operator"), type = "string")

    for (operator in operatorVector) {
      table$addColumnInfo(name = operator, title = gettext(operator), type = "number")
    }

    if (standards != "")
      table$addColumnInfo(name = standards, title = gettext(standards), type = "number")

    # Ratings and reference matched by part ID: row p of every matrix holds part p.
    partKey   <- .msaAttributeKey(dataset[[parts]])
    partIds   <- sort(unique(partKey))
    ratings   <- lapply(operatorVector, function(operator) {
      rows <- which(dataset[[operators]] == operator)
      as.matrix(dataset[rows[match(partIds, partKey[rows])], measurements, drop = FALSE])
    })
    if (standards != "")
      reference <- dataset[[standards]][match(partIds, partKey)]

    standCorrVector <- vector(mode = "numeric")
    tableColumns <- list()
    for (i in 1:length(operatorVector)) {
      corrVector <- vector(mode = "numeric")
      for (j in 1:length(operatorVector)) {
        if (j == i) {
          corrVector <- c(corrVector, 1)
        }else{
          corrVector <- c(corrVector, .kendallTauBetweenAppraisers(ratings[[i]], ratings[[j]]))
        }
      }
      tableColumns[[operatorVector[i]]] <- corrVector

      if (standards != ""){
        # Minitab: tau-b of each trial with the standard, averaged over trials.
        standCorrVector <- c(standCorrVector, mean(apply(ratings[[i]], 2, stats::cor, y = reference, method = "kendall")))
      }
    }

    tableColumns[["Operator"]] <- operatorVector
    if (standards != "")
      tableColumns[[standards]] <- standCorrVector
    table$setData(tableColumns)

    if (length(measurements) > 1) {
      if (length(operatorVector) > 1)
        table$addFootnote(gettext("Between appraisers: Kendall's tau-b over all combinations of the two appraisers' ratings of each part."))
      if (standards != "")
        table$addFootnote(gettext("Appraiser vs standard: Kendall's tau-b of each trial with the standard, averaged over trials."))
    }
    # Text levels are ranked by their order in the data (the order of the labels in JASP), which need not be the
    # intended one: show it.
    if (ratingsRanked || standardRanked)
      table$addFootnote(gettextf("Order of the ordinal levels: %s.", paste(if (ratingsRanked) ratingScale else standardScale, collapse = " < ")))
  }

  return(table)
}

# Kendall's tau-b between two appraisers' ratings (parts x trials, rows matched by part). Every rating of a
# part by one appraiser is paired with every rating of that part by the other, so the value does not depend
# on trial labels or order; with one trial each it is the ordinary tau-b. Computed without expanding the
# pairs: pairs within a part add nothing to C - D, pairs of parts p, q add signSums(x)[p, q] * signSums(y)[p, q].
.kendallTauBetweenAppraisers <- function(x, y) {
  signSums <- function(m) {
    s <- matrix(0, nrow(m), nrow(m))
    for (i in seq_len(ncol(m))) for (k in seq_len(ncol(m)))
      s <- s + outer(m[, i], m[, k], ">") - outer(m[, i], m[, k], "<")
    return(s)
  }
  # pairs tied on one appraiser's ratings (exact equality); each rating occurs once per rating of the other appraiser
  tiedPairs <- function(m, copies) {
    counts <- as.numeric(tabulate(match(m, m))) * copies
    return(sum(counts * (counts - 1) / 2))
  }
  sx <- signSums(x)
  sy <- signSums(y)
  concordance <- sum((sx * sy)[upper.tri(sx)])
  pairs       <- choose(nrow(x) * ncol(x) * ncol(y), 2)
  denominator <- sqrt((pairs - tiedPairs(x, ncol(y))) * (pairs - tiedPairs(y, ncol(x))))
  if (denominator == 0)
    return(NA_real_)
  return(concordance / denominator)
}

.msaCheckErrors <- function(dataset, options) {

  #if (options[["gaugeScatterPlotOperators"]]) {
  #  .hasErrors(dataset = dataset, type = "factorLevels",
  #             factorLevels.target  = options$operators, factorLevels.amount  = "> 2",
  #             exitAnalysisIfErrors = TRUE)
  #}

}

.AAACI <- function(m, N) {
  count <- max(length(m), length(N))
  if (!length(m) || !length(N))
    return(list(lower = rep(NA_real_, count), upper = rep(NA_real_, count)))
  if (!(length(m) %in% c(1L, count)) || !(length(N) %in% c(1L, count)))
    stop(gettext("Agreement counts and totals must have compatible lengths."))
  m <- rep_len(m, count)
  N <- rep_len(N, count)
  valid <- is.finite(m) & is.finite(N) & N > 0 & N == floor(N) &
    m >= 0 & m <= N & m == floor(m)
  lower <- upper <- rep(NA_real_, count)

  # Fixed 95% Clopper-Pearson interval, equivalent to the interior F-quantile formula.
  # No interval is defined for zero observations or invalid binomial counts.
  lower[valid & m == 0] <- 0
  upper[valid & m == N] <- 1
  lowerIndex <- valid & m > 0
  upperIndex <- valid & m < N
  lower[lowerIndex] <- stats::qbeta(0.025, m[lowerIndex], N[lowerIndex] - m[lowerIndex] + 1)
  upper[upperIndex] <- stats::qbeta(0.975, m[upperIndex] + 1, N[upperIndex] - m[upperIndex])

  return(list(lower = round(lower * 100, 3), upper = round(upper * 100, 3)))
}

.decisionNote <- function(vec, type = "Effectiveness") {

  if (type == "Effectiveness")
    decisionCriterions <- c(80,90)
  else if (type == "Miss")
    decisionCriterions <- c(5,2)
  else
    decisionCriterions <- c(10, 5)

  decisionVec = vector()
  if (type == "Effectiveness"){
    for (i in 1:length(vec)){
      if (vec[i] < decisionCriterions[1])
        decisionVec[i] = gettextf("%g (unacceptable)", round(vec[i],2))
      else if (vec[i] >= decisionCriterions[1] & vec[i] <= decisionCriterions[2])
        decisionVec[i] = gettextf("%g (marginally acceptable)", round(vec[i],2))
      else
        decisionVec[i] = gettextf("%g (acceptable)", round(vec[i],2))
    }
  } else{
    for (i in 1:length(vec)){
      if (vec[i] > decisionCriterions[1])
        decisionVec[i] = gettextf("%g (unacceptable)", round(vec[i],2))
      else if (vec[i] <= decisionCriterions[1] & vec[i] >= decisionCriterions[2])
        decisionVec[i] = gettextf("%g (marginally acceptable)", round(vec[i],2))
      else
        decisionVec[i] = gettextf("%g (acceptable)", round(vec[i],2))
    }
  }

  return(decisionVec)
}
