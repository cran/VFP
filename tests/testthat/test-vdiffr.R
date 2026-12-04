# =============================================================================
# Visual regression tests using vdiffr
# Reference SVGs are stored in tests/testthat/_snaps/vdiffr/
#
# Skipped on CI because font rendering differs between platforms.
# Run locally to verify plot output has not changed.
# =============================================================================

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# --- Shared setup ------------------------------------------------------------
library(VCA)
data(VCAdata1)
lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
mat <- get_mat(lst)
fit.all <- quiet(fit_vfp(model.no = 1:9, Data = mat))

# =============================================================================
# plot.VFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Visual regression tests for plot.VFP: variance, SD, and CV
#'   scale, CI band and lines, Prediction with x and y values, log scale.
#'   Skipped on CI due to platform-dependent font rendering.
test_that("PlotVfpVdiffr", {
  skip_on_ci()
  skip_if_not_installed("vdiffr")

  # Default: variance scale with CI band ----
  vdiffr::expect_doppelganger("plot-vfp-vc-default", function() {
    plot(fit.all)
  })

  # SD scale ----
  vdiffr::expect_doppelganger("plot-vfp-sd", function() {
    plot(fit.all, type = "sd")
  })

  # CV scale ----
  vdiffr::expect_doppelganger("plot-vfp-cv", function() {
    plot(fit.all, type = "cv")
  })

  # CI as lines ----
  vdiffr::expect_doppelganger("plot-vfp-ci-lines", function() {
    plot(fit.all, ci.type = "lines", ci.col = "blue")
  })

  # No CI ----
  vdiffr::expect_doppelganger("plot-vfp-ci-none", function() {
    plot(fit.all, ci.type = "none")
  })

  # Specific model ----
  vdiffr::expect_doppelganger("plot-vfp-model3", function() {
    plot(fit.all, model.no = 3)
  })

  # Prediction from y-value (CV = 5) ----
  vdiffr::expect_doppelganger("plot-vfp-prediction-y", function() {
    plot(fit.all, type = "cv", Prediction = 5)
  })

  # Prediction from x-value (Mean = 10) ----
  vdiffr::expect_doppelganger("plot-vfp-prediction-x", function() {
    plot(fit.all, type = "cv", Prediction = list(x = 10))
  })

  # Log scale ----
  vdiffr::expect_doppelganger("plot-vfp-log", function() {
    plot(fit.all, use.log = TRUE)
  })
})

# =============================================================================
# precision_plot
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Visual regression tests for precision_plot: single cutoff,
#'   dual cutoff, with legend. Uses set.seed for deterministic random draws.
#'   Skipped on CI due to platform-dependent font rendering.
test_that("PrecisionPlotVdiffr", {
  skip_on_ci()
  skip_if_not_installed("vdiffr")

  # Single cutoff ----
  vdiffr::expect_doppelganger("precision-plot-single-cutoff", function() {
    set.seed(42)
    precision_plot(fit.all, cutoff = 20, model.no = 6)
  })

  # Dual cutoff ----
  vdiffr::expect_doppelganger("precision-plot-dual-cutoff", function() {
    set.seed(42)
    precision_plot(fit.all, cutoff = c(10, 30), model.no = 6)
  })

  # With legend ----
  vdiffr::expect_doppelganger("precision-plot-legend", function() {
    set.seed(42)
    precision_plot(fit.all, cutoff = 20, model.no = 6, Legend = TRUE)
  })
})

# =============================================================================
# derive_cx (plot = TRUE)
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Visual regression tests for derive_cx with plot output:
#'   C95 and C5 at cutoff. Uses set.seed for deterministic histogram draws.
#'   Skipped on CI due to platform-dependent font rendering.
test_that("DeriveCxVdiffr", {
  skip_on_ci()
  skip_if_not_installed("vdiffr")

  # C95 at cutoff 10, model 6 ----
  vdiffr::expect_doppelganger("derive-cx-c95", function() {
    set.seed(42)
    derive_cx(fit.all, model.no = 6, cutoff = 10, start = 9, plot = TRUE)
  })

  # C5 at cutoff 10, model 6 ----
  vdiffr::expect_doppelganger("derive-cx-c5", function() {
    set.seed(42)
    derive_cx(fit.all,
      model.no = 6, cutoff = 10, start = 11,
      Cx = 0.95, plot = TRUE
    )
  })
})

# =============================================================================
# plot_outliers
# =============================================================================

# Helper to create data with a clear outlier (same as test-find_outliers.R)
make_precision_data <- function(means, cv_pct = 5, df = 10, outlier_idx = NULL,
                                outlier_factor = 10, seed = 42) {
  set.seed(seed)
  n <- length(means)
  true_sd <- cv_pct / 100 * means
  true_vc <- true_sd^2
  obs_vc <- true_vc * rchisq(n, df = df) / df
  if (!is.null(outlier_idx)) {
    obs_vc[outlier_idx] <- obs_vc[outlier_idx] * outlier_factor
  }
  data.frame(Mean = means, VC = obs_vc, DF = rep(df, n))
}

dat_out <- make_precision_data(seq(10, 100, by = 10),
  cv_pct = 5, df = 20,
  outlier_idx = 5, outlier_factor = 50
)
fit_out <- quiet(fit_vfp(dat_out, 1:9))
fit_out <- quiet(find_outliers(fit_out, mult = "none"))

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Visual regression tests for plot_outliers: CV, SD, and VC
#'   scale, with robust fit overlay. Skipped on CI due to platform-dependent
#'   font rendering.
test_that("PlotOutliersVdiffr", {
  skip_on_ci()
  skip_if_not_installed("vdiffr")

  # CV scale ----
  vdiffr::expect_doppelganger("plot-outliers-cv", function() {
    plot_outliers(fit_out, type = "cv")
  })

  # SD scale ----
  vdiffr::expect_doppelganger("plot-outliers-sd", function() {
    plot_outliers(fit_out, type = "sd")
  })

  # VC scale ----
  vdiffr::expect_doppelganger("plot-outliers-vc", function() {
    plot_outliers(fit_out, type = "vc")
  })

  # With robust fit ----
  vdiffr::expect_doppelganger("plot-outliers-robust", function() {
    plot_outliers(fit_out, type = "cv", add.robust = TRUE)
  })
})
