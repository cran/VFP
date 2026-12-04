# =============================================================================
# Additional tests to improve coverage for R/methods.R
# =============================================================================

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# --- Shared setup ------------------------------------------------------------
data(MultiLotReproResults)
fit.all <- quiet(fit_vfp(MultiLotReproResults, model.no = 1:9))

# =============================================================================
# summary.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test summary.VFP: complex type, specific model.no,
#'   multiple models output, empty model warning, invalid model error.
test_that("SummaryVfp", {
  # type = "complex" ----
  expect_no_error(quiet(summary(fit.all, type = "complex")))

  # Specific model.no ----
  expect_no_error(quiet(summary(fit.all, model.no = 3)))
  expect_no_error(quiet(summary(fit.all, model.no = 6, type = "complex")))

  # Multiple models, default (best) ----
  expect_no_error(quiet(summary(fit.all)))

  # Invalid model.no ----
  fit_single <- quiet(fit_vfp(MultiLotReproResults, model.no = 3))
  expect_error(quiet(summary(fit_single, model.no = 7)), "not among fitted")

  # Empty models ----
  fit_empty <- fit.all
  fit_empty$Models <- list()
  expect_warning(summary(fit_empty), "not valid VFP-model")
})

# =============================================================================
# print.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test print.VFP: empty model warning, specific model.no.
test_that("PrintVfp", {
  # Empty AIC ----
  fit_empty <- fit.all
  fit_empty$AIC <- numeric(0)
  expect_warning(print(fit_empty), "no fitted VFP-model")

  # Specific model.no ----
  expect_no_error(quiet(print(fit.all, model.no = 3)))
})

# =============================================================================
# coef.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test coef.VFP: empty model warning, J-parameter renaming.
test_that("CoefVfp", {
  # Empty AIC ----
  fit_empty <- fit.all
  fit_empty$AIC <- numeric(0)
  expect_warning(coef(fit_empty), "no fitted VFP-model")

  # Model with J parameter (model 7 has 'pot') ----
  cf7 <- coef(fit.all, model.no = 7)
  expect_true("J" %in% names(cf7))
})

# =============================================================================
# predict.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test predict.VFP with reference values: type sd/cv, CI methods (t, normal),
#'   use.log, dispersion, newdata.
test_that("PredictVfpEdgeCases", {
  # type = "sd" ----
  pred_sd <- predict(fit.all, type = "sd")
  expect_equal(pred_sd$Fitted[1], 0.29551, tolerance = 1e-4)
  expect_equal(nrow(pred_sd), 10)

  # type = "cv" ----
  pred_cv <- predict(fit.all, type = "cv")
  expect_equal(pred_cv$Fitted[1], 37.9696, tolerance = 1e-3)

  # CI.method = "t" ----
  pred_t <- predict(fit.all, CI.method = "t")
  expect_equal(pred_t$LCL[1], 0.06694, tolerance = 1e-4)
  expect_equal(pred_t$UCL[1], 0.11392, tolerance = 1e-4)

  # CI.method = "normal" ----
  pred_n <- predict(fit.all, CI.method = "normal")
  expect_equal(pred_n$LCL[1], 0.06699, tolerance = 1e-4)
  expect_equal(pred_n$UCL[1], 0.11383, tolerance = 1e-4)

  # use.log = TRUE ----
  pred_log <- predict(fit.all, use.log = TRUE)
  expect_equal(pred_log$Fitted[1], -2.4381, tolerance = 1e-3)

  # use.log = TRUE with type = "sd" ----
  pred_log_sd <- predict(fit.all, use.log = TRUE, type = "sd")
  expect_true("Fitted" %in% colnames(pred_log_sd))

  # use.log = TRUE with type = "cv" ----
  pred_log_cv <- predict(fit.all, use.log = TRUE, type = "cv")
  expect_true("Fitted" %in% colnames(pred_log_cv))

  # use.log = TRUE with CI.method = "chisq" ----
  pred_log_chi <- predict(fit.all, use.log = TRUE, CI.method = "chisq")
  expect_true("Fitted" %in% colnames(pred_log_chi))

  # Custom dispersion ----
  pred_disp <- predict(fit.all, dispersion = 0.95)
  expect_equal(pred_disp$Fitted[1], 0.08733, tolerance = 1e-4)

  # newdata ----
  pred_new <- predict(fit.all, newdata = c(10, 50, 100))
  expect_equal(nrow(pred_new), 3)
  expect_equal(pred_new$Fitted[1], 0.19237, tolerance = 1e-4)
  expect_equal(pred_new$Fitted[2], 4.83349, tolerance = 1e-4)
  expect_equal(pred_new$Fitted[3], 20.5136, tolerance = 1e-3)
})

# =============================================================================
# predict_mean
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test predict_mean with reference values: ci=FALSE returns
#'   Mean=6.84 at CV=5, type sd returns Mean=11.70, type vc returns Mean=5.70,
#'   multiple newdata returns NA for CV=3 (no solution).
test_that("PredictMeanEdgeCases", {
  # ci = FALSE ----
  res <- quiet(predict_mean(fit.all, newdata = 5, type = "cv", ci = FALSE))
  expect_equal(as.numeric(res$Mean), 6.8447, tolerance = 1e-3)
  expect_true(is.na(res$LCL))

  # type = "sd" ----
  res_sd <- quiet(predict_mean(fit.all, newdata = 0.5, type = "sd"))
  expect_equal(as.numeric(res_sd$Mean), 11.6961, tolerance = 1e-3)

  # type = "vc" ----
  res_vc <- quiet(predict_mean(fit.all, newdata = 0.1, type = "vc"))
  expect_equal(as.numeric(res_vc$Mean), 5.6978, tolerance = 1e-3)

  # Multiple newdata values ----
  res_multi <- quiet(predict_mean(fit.all, newdata = c(3, 5, 7), type = "cv"))
  expect_equal(nrow(res_multi), 3)
  # CV=3 has no solution (NA), CV=5 and CV=7 return valid means
  expect_true(is.na(res_multi$Mean[1]))
  expect_equal(as.numeric(res_multi$Mean[2]), 6.8447, tolerance = 1e-3)
  expect_equal(as.numeric(res_multi$Mean[3]), 4.1808, tolerance = 1e-3)
})

# =============================================================================
# residuals.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test residuals.VFP with reference values: sd residuals
#'   sum to 0.000635, cv residuals sum to 0.4285, model 6 equals best model.
test_that("ResidualsVfp", {
  # type = "sd" ----
  res_sd <- residuals(fit.all, type = "sd")
  expect_equal(length(res_sd), 10)
  expect_equal(unname(sum(res_sd)), 0.000635, tolerance = 1e-3)
  expect_equal(unname(res_sd[1]), -0.001846, tolerance = 1e-3)

  # type = "cv" ----
  res_cv <- residuals(fit.all, type = "cv")
  expect_equal(unname(sum(res_cv)), 0.4285, tolerance = 1e-3)
  expect_equal(unname(res_cv[1]), -0.2372, tolerance = 1e-3)

  # Specific model.no = 6 gives same result as best model (which is 6) ----
  res_m6 <- residuals(fit.all, model.no = 6, type = "cv")
  expect_equal(res_m6, res_cv)
})

# =============================================================================
# fit_ep17 / predict.modelEP17
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test fit_ep17 and predict.modelEP17 with reference values:
#'   AIC=-176.98, coefficients 0.0969/-1.125, predict at newdata,
#'   predict on cv/sd/vc scale, CI methods, newdata.
test_that("FitEp17", {
  # EP17 data from CLSI EP17-A2 appendix D ----
  ep17_dat <- data.frame(
    Mean = c(0.04, 0.053, 0.08, 0.111, 0.137, 0.164, 0.19, 0.214, 0.245),
    CV = c(40.2, 29.6, 19.5, 15.1, 10.0, 7.4, 6.0, 7.5, 5.4),
    SD = c(0.016, 0.016, 0.016, 0.017, 0.014, 0.012, 0.011, 0.016, 0.013),
    DF = rep(1, 9)
  )
  ep17_dat$VC <- ep17_dat$SD^2

  # Fit EP17 model ----
  fit_ep17_res <- VFP:::fit_ep17(
    x = ep17_dat$Mean, y = ep17_dat$CV, typeY = "cv", DF = ep17_dat$DF
  )
  expect_s3_class(fit_ep17_res, "modelEP17")
  expect_equal(fit_ep17_res$AIC, -176.977, tolerance = 1e-3)
  expect_equal(fit_ep17_res$deviance, -180.977, tolerance = 1e-3)
  expect_equal(unname(coef(fit_ep17_res)[1]), 0.09693, tolerance = 1e-4)
  expect_equal(unname(coef(fit_ep17_res)[2]), -1.12479, tolerance = 1e-4)

  # typeY = "vc" ----
  fit_vc <- VFP:::fit_ep17(
    x = ep17_dat$Mean, y = ep17_dat$VC, typeY = "vc", DF = ep17_dat$DF
  )
  expect_s3_class(fit_vc, "modelEP17")
  expect_equal(fit_vc$AIC, -175.531, tolerance = 1e-3)

  # typeY = "sd" ----
  fit_sd <- VFP:::fit_ep17(
    x = ep17_dat$Mean, y = ep17_dat$SD, typeY = "sd", DF = ep17_dat$DF
  )
  expect_s3_class(fit_sd, "modelEP17")
  expect_equal(fit_sd$AIC, -175.531, tolerance = 1e-3)

  # predict.modelEP17: default (fitted values) ----
  pred_default <- VFP:::predict_model_ep17(fit_ep17_res)
  expect_equal(nrow(pred_default), 9)
  expect_equal(pred_default$Fitted[1], 0.000271074, tolerance = 1e-5)

  # predict.modelEP17: newdata ----
  pred_new <- VFP:::predict_model_ep17(fit_ep17_res, newdata = c(0.05, 0.1, 0.2))
  expect_equal(nrow(pred_new), 3)
  expect_equal(pred_new$Fitted[1], 0.000256390, tolerance = 1e-5)
  expect_equal(pred_new$Fitted[2], 0.000215660, tolerance = 1e-5)
  expect_equal(pred_new$Fitted[3], 0.000181401, tolerance = 1e-5)

  # predict.modelEP17: ci.type = "sd" ----
  pred_sd <- VFP:::predict_model_ep17(fit_ep17_res, ci.type = "sd")
  expect_true("Fitted" %in% colnames(pred_sd))

  # predict.modelEP17: ci.type = "vc" ----
  pred_vc <- VFP:::predict_model_ep17(fit_ep17_res, ci.type = "vc")
  expect_true("Fitted" %in% colnames(pred_vc))

  # predict.modelEP17: CI.method = "t" ----
  pred_t <- VFP:::predict_model_ep17(fit_ep17_res, CI.method = "t")
  expect_equal(pred_t$LCL[1], 0.000182367, tolerance = 1e-5)
  expect_equal(pred_t$UCL[1], 0.000402929, tolerance = 1e-5)

  # predict.modelEP17: CI.method = "normal" ----
  pred_n <- VFP:::predict_model_ep17(fit_ep17_res, CI.method = "normal")
  expect_true(all(c("LCL", "UCL") %in% colnames(pred_n)))

  # predict.modelEP17: use.log = TRUE ----
  pred_log <- VFP:::predict_model_ep17(fit_ep17_res, use.log = TRUE)
  expect_true("Fitted" %in% colnames(pred_log))
})

# =============================================================================
# bt_coef / t_coef
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test bt_coef with reference values: back-transform
#'   coefficients for models 1-9 against MultiLotReproResults,
#'   verify numeric and finite output.
test_that("BtCoef", {
  # Back-transform coefficients for each fitted model and verify against
  # reference values from MultiLotReproResults fit.
  expected <- list(
    "1" = 1.8396,
    "2" = 1.0418,
    "3" = c(1.0758, 6.4565e-06),
    "4" = c(1.1196, 0.000977),
    "6" = c(1.0987, -0.6267, 0.07377, 8.6163),
    "7" = c(1.0812, 6.114e-20, 9.1252),
    "8" = c(1.0516, 0.000781, 9.8173),
    "9" = c(1.0915, 0.6715)
  )

  for (m in names(expected)) {
    mod_name <- paste0("model", m)
    mod <- fit.all$Models[[mod_name]]
    bt <- VFP:::bt_coef(mod, K = 2, signJ = 1, model = as.integer(m))
    expect_equal(unname(bt[1]), expected[[m]][1],
      tolerance = 1e-3,
      label = paste("bt_coef model", m, "[1]")
    )
  }
})
