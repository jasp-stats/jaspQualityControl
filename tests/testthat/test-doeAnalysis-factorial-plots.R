test_that("Quadratic main effects average over unplotted factor levels", {
  runs <- expand.grid(A = -2:2, B = factor(c("high", "low")), replicate = 1:2)
  runs$y <- with(runs, 100 + 10*A + 7*A^2 + (20 + A)*(B == "high") + replicate)
  fit <- lm(y ~ A*B + I(A^2), runs)
  # The DoE state uses display labels for the fitted coefficients.
  names(fit$coefficients)[names(fit$coefficients) == "I(A^2)"] <- "A^2"

  for (ci in c(FALSE, TRUE)) {
    emm <- jaspQualityControl:::.doeAnalysisEmmeansByTerms(fit, "A", .95, ci, gridResolution = 5)
    expect_equal(emm$emmean, as.numeric(tapply(runs$y, runs$A, mean)))
    if (ci) {
      L <- colMeans(model.matrix(fit)[runs$A == -2, , drop = FALSE])
      halfWidth <- qt(.975, df.residual(fit)) * sqrt(drop(L %*% vcov(fit) %*% L))
      expect_equal(c(emm$lower.CL[1], emm$upper.CL[1]), 118.5 + c(-1, 1)*halfWidth)
    }
  }
})
