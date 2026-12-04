context("[Quality Control] DoE Analysis - blocks in a response surface design")

# A central composite design in three blocks (RSM3contCCD, with two factorial blocks, one axial block and two center
# points per block), full quadratic model. Verified against lm() with sum-to-zero contrasts for the blocks and
# car::Anova() type III, both on the factors coded as in the analysis, with the lowest setting at -1 and the highest at
# +1. Here that divides A, B and C by their axial distance (1.633). Pure error comes from runs at the same settings
# within a block.

blockData        <- read.csv("datasets/doeAnalysis/RSM3contCCD.csv", fileEncoding = "UTF-8-BOM")
blockData$Blocks <- factor(blockData$Blocks)
codedBlockData   <- blockData
for (column in c("A", "B", "C"))
  codedBlockData[[column]] <- 2 * (blockData[[column]] - min(blockData[[column]])) / diff(range(blockData[[column]])) - 1

referenceFit   <- stats::lm(Result ~ Blocks + A + B + C + I(A^2) + I(B^2) + I(C^2) + A:B + A:C + B:C,
                            data = codedBlockData, contrasts = list(Blocks = "contr.sum"))
referenceAnova <- car::Anova(referenceFit, type = 3)

# Term labels of lm() and car::Anova() as the tables of the analysis show them. Interactions are A✻B in the
# coefficients table and A ✻ B, with thin spaces, in the ANOVA table.
coefficientsInteraction <- "\u273B"
anovaInteraction        <- "\u2009\u273B\u2009"
analysisLabel <- function(x, interaction) {
  x <- sub("^Blocks", "Block", x)
  x <- gsub("I\\((.)\\^2\\)", "\\1^2", x)
  gsub(":", interaction, x, fixed = TRUE)
}

options <- doeOptions("responseSurface", response = "Result", continuous = c("A", "B", "C"), blocks = "Blocks")
options$rsmPredefinedModel <- TRUE
options$rsmPredefinedTerms <- "fullQuadratic"
set.seed(123)
results <- doeRun("datasets/doeAnalysis/RSM3contCCD.csv", options, view = FALSE)

tableRows <- function(name) results[["results"]][["Result"]][["collection"]][[paste0("Result_", name)]][["data"]]
anovaRows <- tableRows("tableAnova")
# the ANOVA table indents its rows with no-break spaces
rowLabel  <- function(row) trimws(gsub("\u00A0", " ", row[["terms"]], fixed = TRUE))
anovaRow  <- function(label) Filter(function(row) rowLabel(row) == label, anovaRows)[[1]]

test_that("Response surface design with blocks: the ANOVA table has a block row before the model terms", {
  expect_identical(results[["status"]], "complete")
  expect_identical(vapply(anovaRows, rowLabel, character(1)),
                   c("Model", "Block", "Linear terms", "A", "B", "C", "Squared terms", "A^2", "B^2", "C^2",
                     "Interaction terms", paste0(c("A", "A", "B"), anovaInteraction, c("B", "C", "C")), "Error", "Lack of fit",
                     "Pure error", "Total"))
})

test_that("Response surface design with blocks: the coded coefficients match lm() with sum-to-zero block contrasts", {
  reference <- stats::coef(summary(referenceFit))
  rownames(reference) <- analysisLabel(rownames(reference), coefficientsInteraction)
  rows <- tableRows("tableCoefficients")
  expect_setequal(vapply(rows, function(row) row[["terms"]], character(1)), rownames(reference))
  for (row in rows) {
    expected <- reference[row[["terms"]], ]
    expect_equal(c(row[["coef"]], row[["se"]], row[["tval"]], row[["pval"]]), unname(expected), tolerance = 1e-8,
                 label = row[["terms"]])
  }
})

test_that("Response surface design with blocks: the ANOVA terms match a type III ANOVA", {
  for (term in setdiff(rownames(referenceAnova), c("(Intercept)", "Residuals"))) {
    row <- anovaRow(analysisLabel(term, anovaInteraction))
    expect_equal(c(row[["adjss"]], row[["df"]], row[["fval"]], row[["pval"]]),
                 unname(unlist(referenceAnova[term, c("Sum Sq", "Df", "F value", "Pr(>F)")])), tolerance = 1e-8, label = term)
  }
  expect_equal(c(anovaRow("Error")[["adjss"]], anovaRow("Error")[["df"]]),
               unname(unlist(referenceAnova["Residuals", c("Sum Sq", "Df")])), tolerance = 1e-8)
  expect_equal(anovaRow("Total")[["adjss"]], sum((blockData$Result - mean(blockData$Result))^2), tolerance = 1e-8)
})

test_that("Response surface design with blocks: lack of fit is tested against the pure error within blocks", {
  # the six center points are three pairs, one pair per block, which gives 3 df of pure error instead of 5
  settings   <- interaction(blockData$Blocks, blockData$A, blockData$B, blockData$C, drop = TRUE)
  pureSS     <- sum(tapply(blockData$Result, settings, function(y) sum((y - mean(y))^2)))
  pureDf     <- nrow(blockData) - nlevels(settings)
  errorSS    <- referenceAnova["Residuals", "Sum Sq"]
  errorDf    <- referenceAnova["Residuals", "Df"]
  lackOfFitF <- ((errorSS - pureSS) / (errorDf - pureDf)) / (pureSS / pureDf)
  expect_equal(pureDf, 3)
  expect_equal(c(anovaRow("Pure error")[["adjss"]], anovaRow("Pure error")[["df"]]), c(pureSS, pureDf), tolerance = 1e-8)
  expect_equal(c(anovaRow("Lack of fit")[["adjss"]], anovaRow("Lack of fit")[["df"]], anovaRow("Lack of fit")[["fval"]],
                 anovaRow("Lack of fit")[["pval"]]),
               c(errorSS - pureSS, errorDf - pureDf, lackOfFitF,
                 stats::pf(lackOfFitF, errorDf - pureDf, pureDf, lower.tail = FALSE)), tolerance = 1e-8)
})
