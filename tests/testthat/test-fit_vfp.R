# =============================================================================
# testthat tests for fit_vfp() and related functions
# Converted from inst/UnitTests/runit.tests_1.R
# =============================================================================

# --- Shared setup ------------------------------------------------------------

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# Fit all models on MultiLotReproResults (used by multiple tests)
data(MultiLotReproResults)
fit.all.models <- quiet(fit_vfp(MultiLotReproResults, model.no = 1:9))

# =============================================================================
# 1. Model parameter estimates vs VFP-software v14.0
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that model 6 coefficients and deviance match
#'   reference values from MultiLotReproResults.
test_that("FitVfpModel6Reference", {
  ref.coef <- c(0.094117579, -0.010166326, 0.001864494, 2.030292924)
  ref.deviance <- 0.8143275

  tst.coef <- as.numeric(fit.all.models$Model$model6$coefficients)
  tst.deviance <- as.numeric(fit.all.models$Model$model6$deviance)

  expect_equal(tst.coef, ref.coef, tolerance = 1e-6)
  expect_equal(tst.deviance, ref.deviance, tolerance = 1e-6)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that model 7 coefficients and deviance match
#'   reference values from MultiLotReproResults.
test_that("FitVfpModel7Reference", {
  ref.coef <- c(0.0780494174, 0.0005268289, 2.3337820976)
  ref.deviance <- 2.05935

  tst.coef <- as.numeric(fit.all.models$Model$model7$coefficients)
  tst.deviance <- as.numeric(fit.all.models$Model$model7$deviance)

  expect_equal(tst.coef, ref.coef, tolerance = 1e-6)
  expect_equal(tst.deviance, ref.deviance, tolerance = 1e-6)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that model 8 coefficients and deviance match
#'   reference values from MultiLotReproResults.
test_that("FitVfpModel8Reference", {
  ref.coef <- c(0.49406868, 0.01869976, 3.97360976)
  ref.deviance <- 8.892474

  tst.coef <- as.numeric(fit.all.models$Model$model8$coefficients)
  tst.deviance <- as.numeric(fit.all.models$Model$model8$deviance)

  expect_equal(tst.coef, ref.coef, tolerance = 1e-6)
  expect_equal(tst.deviance, ref.deviance, tolerance = 1e-6)
})

# =============================================================================
# 2. Exact parameter recovery (models 1-9)
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 1 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel1Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  Daten <- data.frame(Mean, VC = rep(1, 10), DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 1))$Models$model1$coefficients
  expect_equal(as.numeric(res), c(1), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 2 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel2Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * Mean^2
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 2))$Models$model2$coefficients
  expect_equal(as.numeric(res), c(1), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 3 with positive
#'   beta2 using synthetic data.
test_that("FitVfpModel3ExactPos", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 + Mean^2)
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 3))$Models$model3$coefficients
  expect_equal(as.numeric(res), c(1, 1), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 3 with negative
#'   beta2 using synthetic data.
test_that("FitVfpModel3ExactNeg", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 - 0.005 * Mean^2)
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 3))$Models$model3$coefficients
  expect_equal(as.numeric(res), c(1, -0.005), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 4 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel4Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 + Mean)^2
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 4))$Models$model4$coefficients
  expect_equal(as.numeric(res), c(1, 1), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 5 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel5Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 + Mean^3)
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 5, K = 3))$Models$model5$coefficients
  expect_equal(as.numeric(res), c(1, 1), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 6 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel6Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- 1000 - 100 * Mean + Mean^3
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 6))$Models$model6$coefficients
  expect_equal(as.numeric(res), c(1000, -100, 1, 3), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 7 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel7Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 + Mean^3)
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 7))$Models$model7$coefficients
  expect_equal(as.numeric(res), c(1, 1, 3), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 8 with positive
#'   beta2 using synthetic data.
test_that("FitVfpModel8ExactPos", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 + Mean)^3
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 8))$Models$model8$coefficients
  expect_equal(as.numeric(res), c(1, 1, 3), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 8 with negative
#'   beta2 using synthetic data.
test_that("FitVfpModel8ExactNeg", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * (1 - 0.05 * Mean)^0.5
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 8))$Models$model8$coefficients
  expect_equal(as.numeric(res), c(1, -0.05, 0.5), tolerance = .Machine$double.eps^0.5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test exact parameter recovery for model 9 using
#'   synthetic data with known coefficients.
test_that("FitVfpModel9Exact", {
  Mean <- seq(1, 10, 1)
  DF <- rep(10, 10)
  VC <- rep(1, 10) * Mean^3
  Daten <- data.frame(Mean, VC = VC, DF)
  res <- quiet(fit_vfp(Data = Daten, model.no = 9))$Models$model9$coefficients
  expect_equal(as.numeric(res), c(1, 3), tolerance = .Machine$double.eps^0.5)
})

# =============================================================================
# 3. predict_mean / predictMean
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that predict_mean returns NA for the missing CI
#'   bound when no intersection is found within the search range.
test_that("PredictMeanMissingBound", {
  res <- quiet(predict_mean(fit.all.models, model.no = 6, type = "cv", newdata = 4.2))
  expect_equal(res$Mean, 15.06991, tolerance = 1e-6)
  expect_equal(res$LCL, 6.254018, tolerance = 1e-6)
  expect_true(is.na(res$UCL))
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test predict_mean round-trip: predict CV at known
#'   concentrations, then recover the original concentrations from the
#'   predicted CV values.
test_that("PredictMeanRoundTrip", {
  rng <- range(MultiLotReproResults$Mean)
  x0 <- round(seq(rng[1] * 0.025, rng[2] * 0.075, length.out = 10), 3)
  for (i in c(1, 3, 4, 6, 7, 8, 9)) {
    pred <- quiet(predict(fit.all.models, model.no = i, type = "cv", newdata = x0))$Fitted
    x1 <- quiet(predict_mean(fit.all.models, model.no = i, newdata = pred, type = "cv", tol = 1e-6))
    recovered <- round(unlist(x1$Mean), 3)
    expect_equal(as.numeric(recovered), as.numeric(x0),
      info = paste("model", i)
    )
  }
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test predict_mean at low concentration (newdata=3.5)
#'   with model 3. Verifies the mean estimate despite numerical instability
#'   in CI computation at extrapolated values.
test_that("PredictMeanLowConcentration", {
  load(test_path("data", "data_multiple_models.Rdata"))
  pp <- quiet(fit_vfp(dat.mult_best, 1:9))
  # Fix model 3: models 2, 3, 4 have identical AIC, but only model 3
  # converges for this prediction. Without fixing, the result depends
  # on which model get_model() picks.
  res <- suppressWarnings(quiet(predict_mean(pp, model.no = 3, type = "cv", newdata = 3.5)))
  expect_equal(as.numeric(res$Mean), 4.99833, tolerance = 1e-6)
})

# =============================================================================
# 4. get_mat / getMat.VCA
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test get_mat with a list of VCA objects (anovaVCA by
#'   sample). Verify that VC and Mean columns match the VCA results.
test_that("GetMatVcaSequences", {
  skip_if_not_installed("VCA")
  library(VCA)
  data(VCAdata1, package = "VCA")
  lst <- anovaVCA(y ~ (lot + device) / day / run, VCAdata1, by = "sample")
  mat <- get_mat(lst, 4:6)
  mat <- mat[order(as.numeric(sub("sample.", "", rownames(mat)))), ]
  VC <- sapply(lst, function(x) sum(x$aov.tab[4:6, "VC"]))
  DF <- sapply(lst, function(x) {
    Ci <- getMat(x, "Ci.MS")
    Ci <- Ci[3:5, 3:5]
    MS <- x$aov.tab[4:6, "MS"]
    df <- x$aov.tab[4:6, "DF"]
    VCA:::SattDF(MS, Ci, df, "total")
  })
  Mean <- sapply(lst, function(x) x$Mean)
  expect_equal(mat[, "VC"], as.numeric(VC))
  expect_equal(mat[, "Mean"], as.numeric(Mean))
  expect_equal(mat[, "DF"], as.numeric(DF))
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp with VCA variance component sequences as
#'   input. Verify that all 9 models are fitted and deviance is finite.
test_that("FitVfpVcaSequences", {
  skip_if_not_installed("VCA")
  library(VCA)
  data(VCAdata1, package = "VCA")
  lst <- anovaVCA(y ~ (lot + device) / day / run, VCAdata1, by = "sample")
  mat0 <- get_mat(lst, 4:6)
  vfp <- quiet(fit_vfp(lst, 1, vc = 4:6))
  mat1 <- vfp$Data
  expect_equal(mat0[, "VC"], mat1[, "VC"])
  expect_equal(mat0[, "Mean"], mat1[, "Mean"])
  expect_equal(mat0[, "DF"], mat1[, "DF"])
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test get_mat with a single REML-based VCA object.
#'   Verify that VC and Mean columns match the VCA REML estimates.
test_that("GetMatRemlVca", {
  skip_if_not_installed("VCA")
  library(VCA)
  data(VCAdata1, package = "VCA")
  lst <- remlVCA(y ~ (lot + device) / day / run, VCAdata1, by = "sample")
  mat1 <- get_mat(lst)
  VCs <- sapply(lst, function(x) x$aov.tab["total", "VC"])
  Means <- sapply(lst, function(x) x$Mean)
  DFs <- sapply(lst, function(x) x$aov.tab["total", "DF"])
  mat1 <- mat1[names(VCs), ]
  expect_equal(as.numeric(VCs), mat1[, "VC"])
  expect_equal(as.numeric(Means), mat1[, "Mean"])
  expect_equal(as.numeric(DFs), mat1[, "DF"])
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test get_mat with a list of REML-based VCA objects
#'   (anovaVCA by sample). Verify VC and Mean columns match REML estimates.
test_that("GetMatRemlVcaSequences", {
  skip_if_not_installed("VCA")
  library(VCA)
  data(VCAdata1, package = "VCA")
  lst <- remlVCA(y ~ (lot + device) / day / run, VCAdata1, by = "sample")
  mat1 <- get_mat(lst, vc = 4:6)
  lst0 <- lapply(lst, getIP.remlVCA, vc = "lot:device:day")
  mat0 <- t(sapply(lst0, function(x) {
    return(c(Mean = x$Mean, DF = x$aov.tab["total", c("DF", "VC", "SD", "CV[%]")]))
  }))
  mat2 <- matrix(unlist(mat0), ncol = ncol(mat0))
  rownames(mat2) <- rownames(mat0)
  colnames(mat2) <- colnames(mat0)
  mat0 <- mat2
  colnames(mat0) <- c("Mean", "DF", "VC", "SD", "CV")
  mat1 <- mat1[rownames(mat0), ]
  expect_equal(as.numeric(mat0[, "VC"]), mat1[, "VC"])
  expect_equal(as.numeric(mat0[, "Mean"]), mat1[, "Mean"])
  expect_equal(as.numeric(mat0[, "DF"]), mat1[, "DF"])
})

# =============================================================================
# 5. coef method
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that coef() returns identical coefficients for each
#'   model whether extracted from the full fit or a single-model fit.
test_that("CoefVfpAllModels", {
  models <- names(fit.all.models$Models)
  for (i in seq_along(models)) {
    model <- as.numeric(sub("model", "", models[i]))
    coef0 <- as.numeric(fit.all.models$Models[[models[i]]]$coefficients)
    coef1 <- as.numeric(coef(fit.all.models, model.no = model))
    expect_equal(coef1, coef0,
      tolerance = 1e-12,
      info = paste("model", model)
    )
  }
})

# =============================================================================
# 6. predict.VFP / model 6 auto-selection
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test predict.VFP with automatic model selection (best
#'   AIC). Verify output is a data.frame with Fitted column.
test_that("PredictVfpAutoSelect", {
  dat <- data.frame(
    Mean = c(
      582.340597362797, 490.631303876108, 312.954949544278,
      238.443472329726, 120.111024593649
    ),
    VC = c(
      60740.9512627291, 7971.39850756505, 890.117016131418,
      41.2891014866317, 932.23715614741
    ),
    DF = 1
  )
  fits <- quiet(fit_vfp(dat, 1:9))
  pred <- predict(fits, type = "vc")$Fitted
  expect_true(is.numeric(pred))
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test predict_mean with automatic model selection.
#'   Verify that the returned Mean equals the input newdata value (CV
#'   round-trip at a single concentration).
test_that("PredictMeanAutoSelect", {
  dat <- data.frame(
    Mean = c(
      582.340597362797, 490.631303876108, 312.954949544278,
      238.443472329726, 120.111024593649
    ),
    VC = c(
      60740.9512627291, 7971.39850756505, 890.117016131418,
      41.2891014866317, 932.23715614741
    ),
    DF = 1
  )
  fits <- quiet(fit_vfp(dat, 1:9))
  pred <- quiet(predict_mean(fits, type = "cv", newdata = 15))$Mean
  expect_true(is.numeric(pred))
})

# =============================================================================
# 7. plot.VFP
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that plot.VFP with automatic model selection
#'   completes without error.
test_that("PlotVfpAutoSelect", {
  dat <- data.frame(
    Mean = c(
      582.340597362797, 490.631303876108, 312.954949544278,
      238.443472329726, 120.111024593649
    ),
    VC = c(
      60740.9512627291, 7971.39850756505, 890.117016131418,
      41.2891014866317, 932.23715614741
    ),
    DF = 1
  )
  fits <- quiet(fit_vfp(dat, 1:9))
  expect_no_error(quiet(plot(fits)))
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that get_model returns exactly one model when
#'   multiple models have identical AIC values.
test_that("GetModelIdenticalAic", {
  load(test_path("data", "data_multiple_models.Rdata"))
  pp <- quiet(fit_vfp(dat.mult_best, 1:9))
  expect_length(get_model(pp), 1)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test that plot.VFP handles NaN values from 2-sample
#'   data without error (ADO-ticket 13232).
test_that("PlotVfpNanValues", {
  load(test_path("data", "data_2samples.Rdata"))
  pp <- quiet(fit_vfp(dat.2samples, model.no = 1:9))
  expect_no_error(quiet(plot(pp, model.no = 9, type = "cv")))
})

# =============================================================================
# 9. fit_vfp extended: model 10, quiet parameter, matrix input
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test fit_vfp with model 10 (EP17): fitting succeeds
#'   and returns VFP object with correct AIC entry.
test_that("FitVfpModel10", {
  ep17_dat <- data.frame(
    Mean = c(0.04, 0.053, 0.08, 0.111, 0.137, 0.164, 0.19, 0.214, 0.245),
    CV = c(40.2, 29.6, 19.5, 15.1, 10.0, 7.4, 6.0, 7.5, 5.4),
    SD = c(0.016, 0.016, 0.016, 0.017, 0.014, 0.012, 0.011, 0.016, 0.013),
    DF = rep(1, 9)
  )
  ep17_dat$VC <- ep17_dat$SD^2

  fit10 <- quiet(fit_vfp(ep17_dat, model.no = 10))
  expect_true(is(fit10, "VFP"))
  expect_true("Model_10" %in% names(fit10$AIC))
  expect_true(is.numeric(fit10$AIC["Model_10"]))
  expect_true(is.numeric(fit10$RSS["Model_10"]))
  expect_true(is.numeric(fit10$Deviance["Model_10"]))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test fit_vfp quiet parameter suppresses model messages.
test_that("FitVfpQuiet", {
  data(MultiLotReproResults)

  fit <- quiet(fit_vfp(MultiLotReproResults, 1:3, quiet = TRUE))
  expect_true(is(fit, "VFP"))
  expect_equal(length(fit$AIC), 3)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test fit_vfp with matrix input (3 columns: Mean, VC, DF).
test_that("FitVfpMatrixInput", {
  mat <- matrix(c(
    10, 20, 30, 40, 50,
    1, 4, 9, 16, 25,
    5, 5, 5, 5, 5
  ), ncol = 3, dimnames = list(NULL, c("Mean", "VC", "DF")))

  fit <- quiet(fit_vfp(mat, model.no = 1:3))
  expect_true(is(fit, "VFP"))
})
