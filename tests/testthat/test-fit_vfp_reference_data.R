# =============================================================================
# testthat tests for fit_vfp() against published reference datasets
# Converted from inst/UnitTests/runit.tests_2.R
#
# Each test compares the deviance of the fitted model against a reference
# value from Sadler's VFP software. The evidence ratio er = exp((d_tst - d_ref)/2)
# should be close to 1 (or below er.max for models 7/8 where local optima exist).
# =============================================================================

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# Helper: check deviance evidence ratio equals 1
check_deviance_er <- function(fit, model_name, ref.deviance, tolerance) {
  tst.deviance <- as.numeric(fit$Models[[model_name]]$deviance)
  er <- exp((tst.deviance - ref.deviance) / 2)
  expect_equal(er, 1,
    tolerance = tolerance,
    info = paste("deviance ER for", model_name)
  )
}

# Helper: check deviance evidence ratio is below a maximum
check_deviance_er_max <- function(fit, model_name, ref.deviance, er.max) {
  tst.deviance <- as.numeric(fit$Models[[model_name]]$deviance)
  er <- exp((tst.deviance - ref.deviance) / 2)
  expect_lt(er, er.max,
    label = paste("deviance ER for", model_name)
  )
}

# =============================================================================
# Bla99T2 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Bla99T2LowModels", {
  load(test_path("data", "Bla99T2.Rdata"))
  fit <- quiet(fit_vfp(Bla99T2, model.no = 1:8))

  # TF001: model 1
  check_deviance_er(fit, "model1", 14.07743, 1e-6)
  # TF002: model 2
  check_deviance_er(fit, "model2", 10.128, 0.001)
  # TF003: model 3
  check_deviance_er(fit, "model3", 10.12739, 1e-5)
  # TF004: model 4
  check_deviance_er(fit, "model4", 10.12552, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Bla99T2HighModels", {
  load(test_path("data", "Bla99T2.Rdata"))
  fit <- quiet(fit_vfp(Bla99T2, model.no = 1:8))

  # TF005: model 7
  check_deviance_er_max(fit, "model7", 9.68988, 1.24)
  # TF006: model 8
  check_deviance_er_max(fit, "model8", 9.69371, 1.24)
})

# =============================================================================
# Bla99T3 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Bla99T3LowModels", {
  load(test_path("data", "Bla99T3.Rdata"))
  fit <- quiet(fit_vfp(Bla99T3, model.no = 1:8))

  # TF007: model 1
  check_deviance_er(fit, "model1", 55.73716, 1e-6)
  # TF008: model 2
  check_deviance_er(fit, "model2", 68.79862, 1e-5)
  # TF009: model 3
  check_deviance_er(fit, "model3", 53.4067, 1e-5)
  # TF010: model 4
  check_deviance_er(fit, "model4", 53.60044, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Bla99T3HighModels", {
  load(test_path("data", "Bla99T3.Rdata"))
  fit <- quiet(fit_vfp(Bla99T3, model.no = 1:8))

  # TF011: model 7
  check_deviance_er(fit, "model7", 53.71046, 0.17)
  # TF012: model 8
  check_deviance_er(fit, "model8", 53.55989, 0.001)
})

# =============================================================================
# Haw02Cyc dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02CycLowModels", {
  load(test_path("data", "Haw02Cyc.Rdata"))
  fit <- quiet(fit_vfp(Haw02Cyc, model.no = 1:8))

  # TF013: model 1
  check_deviance_er(fit, "model1", 97.65446, 1e-6)
  # TF014: model 2
  check_deviance_er(fit, "model2", 61.99071, 1e-5)
  # TF015: model 3
  check_deviance_er(fit, "model3", 61.09947, 1e-5)
  # TF016: model 4
  check_deviance_er(fit, "model4", 61.96624, 1e-6)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02CycHighModels", {
  load(test_path("data", "Haw02Cyc.Rdata"))
  fit <- quiet(fit_vfp(Haw02Cyc, model.no = 1:8))

  # TF017: model 7
  check_deviance_er_max(fit, "model7", 60.02054, 2.212)
  # TF018: model 8
  check_deviance_er_max(fit, "model8", 60.09694, 2.13)
})

# =============================================================================
# Haw02Dig dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02DigLowModels", {
  load(test_path("data", "Haw02Dig.Rdata"))
  fit <- quiet(fit_vfp(Haw02Dig, model.no = 1:8))

  # TF019: model 1
  check_deviance_er(fit, "model1", 263.66121, 1e-6)
  # TF020: model 2
  check_deviance_er(fit, "model2", 396.55144, 1e-5)
  # TF021: model 3
  check_deviance_er(fit, "model3", 178.94931, 1e-5)
  # TF022: model 4
  check_deviance_er(fit, "model4", 189.15385, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02DigHighModels", {
  load(test_path("data", "Haw02Dig.Rdata"))
  fit <- quiet(fit_vfp(Haw02Dig, model.no = 1:8))

  # TF023: model 7
  check_deviance_er(fit, "model7", 159.70102, 1e-6)
  # TF024: model 8
  check_deviance_er(fit, "model8", 173.6397, 1e-6)
})

# =============================================================================
# Haw02E2 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02E2LowModels", {
  load(test_path("data", "Haw02E2.Rdata"))
  fit <- quiet(fit_vfp(Haw02E2, model.no = 1:8))

  # TF025: model 1
  check_deviance_er(fit, "model1", 586.51188, 1e-6)
  # TF026: model 2
  check_deviance_er(fit, "model2", 375.46942, 1e-5)
  # TF027: model 3
  check_deviance_er(fit, "model3", 225.16906, 1e-5)
  # TF028: model 4
  check_deviance_er(fit, "model4", 213.09684, 1e-6)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02E2HighModels", {
  load(test_path("data", "Haw02E2.Rdata"))
  fit <- quiet(fit_vfp(Haw02E2, model.no = 1:8))

  # TF029: model 8
  check_deviance_er(fit, "model8", 210.86539, 1e-5)
})

# =============================================================================
# Haw02VitD dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02VitDLowModels", {
  load(test_path("data", "Haw02VitD.Rdata"))
  fit <- quiet(fit_vfp(Haw02VitD, model.no = 1:8))

  # TF030: model 1
  check_deviance_er(fit, "model1", 50.71256, 1e-5)
  # TF031: model 2
  check_deviance_er(fit, "model2", 42.24244, 1e-5)
  # TF032: model 3
  check_deviance_er(fit, "model3", 33.23147, 1e-5)
  # TF033: model 4
  check_deviance_er(fit, "model4", 32.389, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Haw02VitDHighModels", {
  load(test_path("data", "Haw02VitD.Rdata"))
  fit <- quiet(fit_vfp(Haw02VitD, model.no = 1:8))

  # TF034: model 7
  check_deviance_er(fit, "model7", 31.40406, 1e-5)
  # TF035: model 8
  check_deviance_er(fit, "model8", 31.44783, 1e-6)
})

# =============================================================================
# Sad19aTSH dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTshLowModels", {
  load(test_path("data", "Sad19aTSH.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH, model.no = 1:8))

  # TF036: model 1
  check_deviance_er(fit, "model1", 905.74602, 1e-6)
  # TF037: model 2
  check_deviance_er(fit, "model2", 303.36766, 1e-5)
  # TF038: model 4
  check_deviance_er(fit, "model4", 173.60248, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTshHighModels", {
  load(test_path("data", "Sad19aTSH.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH, model.no = 1:8))

  # TF039: model 8
  check_deviance_er(fit, "model8", 152.99512, 1e-6)
})

# =============================================================================
# Sad19aTSH1 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh1LowModels", {
  load(test_path("data", "Sad19aTSH1.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH1, model.no = 1:8))

  # TF040: model 1
  check_deviance_er(fit, "model1", 801.9527, 1e-5)
  # TF041: model 2
  check_deviance_er(fit, "model2", 50.42702, 1e-5)
  # TF042: model 3
  check_deviance_er(fit, "model3", 46.1748, 1e-5)
  # TF043: model 4
  check_deviance_er(fit, "model4", 46.30418, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh1HighModels", {
  load(test_path("data", "Sad19aTSH1.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH1, model.no = 1:8))

  # TF044: model 8
  check_deviance_er(fit, "model8", 46.17093, 1e-5)
})

# =============================================================================
# Sad19aTSH2 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh2LowModels", {
  load(test_path("data", "Sad19aTSH2.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH2, model.no = 1:8))

  # TF045: model 1
  check_deviance_er(fit, "model1", 560.74508, 1e-5)
  # TF046: model 2
  check_deviance_er(fit, "model2", 285.14888, 1e-5)
  # TF047: model 3
  check_deviance_er(fit, "model3", 63.58781, 1e-5)
  # TF048: model 4
  check_deviance_er(fit, "model4", 69.46337, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh2HighModels", {
  load(test_path("data", "Sad19aTSH2.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH2, model.no = 1:8))

  # TF049: model 8
  check_deviance_er(fit, "model8", 57.28004, 1e-6)
})

# =============================================================================
# Sad19aTSH3 dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh3LowModels", {
  load(test_path("data", "Sad19aTSH3.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH3, model.no = 1:8))

  # TF050: model 1
  check_deviance_er(fit, "model1", 708.25334, 1e-5)
  # TF051: model 2
  check_deviance_er(fit, "model2", 122.36382, 1e-6)
  # TF052: model 4
  check_deviance_er(fit, "model4", 56.1549, 1e-6)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("Sad19aTsh3HighModels", {
  load(test_path("data", "Sad19aTSH3.Rdata"))
  fit <- quiet(fit_vfp(Sad19aTSH3, model.no = 1:8))

  # TF053: model 6
  check_deviance_er(fit, "model6", 21.59875, 1e-5)
  # TF054: model 7
  check_deviance_er(fit, "model7", 36.6157, 1e-5)
  # TF055: model 8
  check_deviance_er(fit, "model8", 44.77763, 1e-6)
})

# =============================================================================
# sPCaEP5bR dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("SPCaEP5bRLowModels", {
  load(test_path("data", "sPCaEP5bR.Rdata"))
  fit <- quiet(fit_vfp(sPCaEP5bR, model.no = 1:8))

  # TF056: model 1
  check_deviance_er(fit, "model1", 13.22457, 1e-5)
  # TF057: model 2
  check_deviance_er(fit, "model2", 1.91713, 1e-5)
  # TF058: model 3
  check_deviance_er(fit, "model3", 0.17905, 1e-5)
  # TF059: model 4
  check_deviance_er(fit, "model4", 0.03352, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("SPCaEP5bRHighModels", {
  load(test_path("data", "sPCaEP5bR.Rdata"))
  fit <- quiet(fit_vfp(sPCaEP5bR, model.no = 1:8))

  # TF060: model 8
  check_deviance_er(fit, "model8", 0.01172, 1e-6)
})

# =============================================================================
# sPCaEP5bT dataset
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("SPCaEP5bTLowModels", {
  load(test_path("data", "sPCaEP5bT.Rdata"))
  fit <- quiet(fit_vfp(sPCaEP5bT, model.no = 1:8))

  # TF061: model 1
  check_deviance_er(fit, "model1", 13.508, 1e-5)
  # TF062: model 2
  check_deviance_er(fit, "model2", 1.60816, 1e-6)
  # TF063: model 3
  check_deviance_er(fit, "model3", 0.13659, 1e-5)
  # TF064: model 4
  check_deviance_er(fit, "model4", 0.02702, 1e-5)
})

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Test fit_vfp deviance against published reference datasets.
test_that("SPCaEP5bTHighModels", {
  load(test_path("data", "sPCaEP5bT.Rdata"))
  fit <- quiet(fit_vfp(sPCaEP5bT, model.no = 1:8))

  # TF065: model 7
  check_deviance_er(fit, "model7", 0.00225, 1e-6)
  # TF066: model 8
  check_deviance_er(fit, "model8", 0.00534, 1e-6)
})
