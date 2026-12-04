# =============================================================================
# testthat tests for plotting functions and deriveCx
# Converted from inst/UnitTests/runit.plots.R
# =============================================================================

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# Shared setup
data(MultiLotReproResults)
fit.all.models <- quiet(fit_vfp(MultiLotReproResults, model.no = 1:9))

# =============================================================================
# 1. plot.VFP comprehensive parameter combinations (MD5-based)
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Ported from runit.plots.R TF001. Original test compared
#'   MD5 hashes of generated PNGs against reference values. Already deactivated
#'   in the RUnit version due to R-version differences. Replaced by vdiffr
#'   visual regression tests in test-vdiffr.R.
test_that("PlotVfpMd5", {
  skip("MD5-based plot comparison replaced by vdiffr tests in test-vdiffr.R")
})

# =============================================================================
# 2. deriveCx
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Ported from runit.plots.R TF002. Test derive_cx round-trip:
#'   derive C95/C5 concentrations at cutoff 10 for models 6 and 8, then verify
#'   that qnorm at the derived mean equals the cutoff (tolerance 1e-12).
test_that("DeriveCxConcentrations", {
  internal.fun <- function(obj, model.no = NULL, Mean, perc = 5) {
    tmp <- predict(obj, model.no = model.no, newdata = Mean, type = "sd")
    qnorm(mean = Mean, sd = tmp$Fitted, p = (100 - perc) / 100)
  }

  # model 8: C95 at cutoff 10
  tmp1 <- quiet(derive_cx(fit.all.models,
    model.no = 8, cutoff = 10,
    start = 8, tol = 1e-15
  ))
  co1 <- internal.fun(fit.all.models, model.no = 8, Mean = tmp1["Mean"], perc = 5)
  expect_equal(co1, 10, tolerance = 1e-12)

  # model 8: C5 at cutoff 10
  tmp2 <- quiet(derive_cx(fit.all.models,
    model.no = 8, cutoff = 10,
    start = 11, Cx = 0.95, tol = 1e-15
  ))
  co2 <- internal.fun(fit.all.models, model.no = 8, Mean = tmp2["Mean"], perc = 95)
  expect_equal(co2, 10, tolerance = 1e-12)

  # model 6: C95 at cutoff 10
  tmp1 <- quiet(derive_cx(fit.all.models,
    model.no = 6, cutoff = 10,
    start = 9, tol = 1e-15
  ))
  co1 <- internal.fun(fit.all.models, model.no = 6, Mean = tmp1["Mean"], perc = 5)
  expect_equal(co1, 10, tolerance = 1e-12)

  # model 6: C5 at cutoff 10
  tmp2 <- quiet(derive_cx(fit.all.models,
    model.no = 6, cutoff = 10,
    start = 11, Cx = 0.95, tol = 1e-15
  ))
  co2 <- internal.fun(fit.all.models, model.no = 6, Mean = tmp2["Mean"], perc = 95)
  expect_equal(co2, 10, tolerance = 1e-12)
})

# =============================================================================
# 3. precisionPlot (MD5-based)
# =============================================================================

#' @meta author Andre Schuetzenmeister
#' @meta reviewer Florian Dufey
#' @meta review_date 2026-07-21
#' @meta description Ported from runit.plots.R TF003. Original test compared
#'   MD5 hashes of precision_plot PNGs against reference values. Already
#'   deactivated in the RUnit version. Replaced by vdiffr visual regression
#'   tests in test-vdiffr.R.
test_that("PrecisionPlotMd5", {
  skip("MD5-based plot comparison replaced by vdiffr tests in test-vdiffr.R")
})

# =============================================================================
# 4. plot.VFP options (coverage)
# =============================================================================

# Setup with VCA data for extended plot tests
library(VCA)
data(VCAdata1)
lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
mat <- get_mat(lst)
fit.all <- quiet(fit_vfp(model.no = 1:9, Data = mat))

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test plot.VFP options: type cv/sd, ci.type lines/none,
#'   Prediction with x and y values, Pred.CI, add=TRUE, custom xlim/ylim,
#'   Model=FALSE, use.log, Title/Xlabel/Ylabel, Grid, Crit, BG.
test_that("PlotVfpOptions", {
  # type = "cv" ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, type = "cv")))
  dev.off()

  # type = "sd" ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, type = "sd")))
  dev.off()

  # ci.type = "lines" ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, ci.type = "lines", ci.col = "red")))
  dev.off()

  # ci.type = "none" ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, ci.type = "none")))
  dev.off()

  # Specific model.no ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, model.no = 3)))
  dev.off()

  # Custom xlim/ylim ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, xlim = c(0, 50), ylim = c(0, 5))))
  dev.off()

  # xlim starting at 0 ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, xlim = c(0, 50))))
  dev.off()

  # Model = FALSE ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, Model = FALSE)))
  dev.off()

  # Prediction with y-value (CV scale) ----
  pdf(NULL)
  res <- quiet(plot(fit.all, type = "cv", Prediction = 5))
  dev.off()
  expect_true(all(c("Mean", "CV") %in% colnames(res)))
  expect_true(res$CV > 0)
  expect_equal(as.numeric(res$CV), 5, tolerance = 1e-6)

  # Prediction with x-value (returns matrix) ----
  pdf(NULL)
  res <- quiet(plot(fit.all, type = "cv", Prediction = list(x = 10)))
  dev.off()
  expect_true(all(c("Mean", "CV") %in% colnames(res)))
  expect_equal(as.numeric(res[1, "Mean"]), 10, tolerance = 1e-6)
  expect_true(res[1, "CV"] > 0)

  # Prediction with both x and y ----
  pdf(NULL)
  res <- quiet(plot(fit.all,
    type = "cv",
    Prediction = list(x = 10, y = 5)
  ))
  dev.off()
  expect_equal(nrow(res), 2)
  expect_equal(as.numeric(res[2, "Mean"]), 10, tolerance = 1e-6)
  expect_equal(as.numeric(res[1, "CV"]), 5, tolerance = 1e-6)

  # Prediction with Pred.CI ----
  pdf(NULL)
  res <- quiet(plot(fit.all,
    type = "cv", Prediction = 5,
    Pred.CI = list()
  ))
  dev.off()

  # add = TRUE ----
  pdf(NULL)
  quiet(plot(fit.all, type = "cv"))
  expect_no_error(quiet(plot(fit.all,
    type = "cv", add = TRUE,
    Line = list(col = "red")
  )))
  dev.off()

  # Custom Title, Xlabel, Ylabel as character ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all,
    Title = "Test",
    Xlabel = "X", Ylabel = "Y"
  )))
  dev.off()

  # Grid = NULL ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, Grid = NULL)))
  dev.off()

  # Crit = NULL ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, Crit = NULL)))
  dev.off()

  # BG color ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, BG = "gray90")))
  dev.off()

  # use.log = TRUE ----
  pdf(NULL)
  expect_no_error(quiet(plot(fit.all, use.log = TRUE)))
  dev.off()

  # use.log = TRUE with type = "cv" (produces NaN for some predictions) ----
  pdf(NULL)
  expect_no_error(suppressWarnings(quiet(plot(fit.all, use.log = TRUE, type = "cv"))))
  dev.off()
})

# =============================================================================
# 5. precision_plot options (coverage)
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test precision_plot: single cutoff, two cutoffs,
#'   custom prob, Legend, custom colors, alpha2.
test_that("PrecisionPlot", {
  # Single cutoff ----
  pdf(NULL)
  res <- quiet(precision_plot(fit.all, cutoff = 20))
  dev.off()
  expect_true(is.matrix(res))
  expect_true(all(c("Cx", "Mean", "SD", "Actual.p") %in% colnames(res)))
  expect_true(all(res[, "Cx"] > 0 & res[, "Cx"] < 1))
  expect_true(all(res[, "Mean"] > 0))
  expect_true(all(res[, "SD"] > 0))

  # Two cutoffs (equivocal zone) ----
  pdf(NULL)
  res2 <- quiet(precision_plot(fit.all, cutoff = c(17, 19)))
  dev.off()
  expect_true(is.list(res2))
  expect_equal(length(res2), 2)
  expect_true(all(c("cutoff1", "cutoff2") %in% names(res2)))
  expect_true(is.matrix(res2$cutoff1))
  expect_true(is.matrix(res2$cutoff2))
  expect_true(all(c("Cx", "Mean", "SD", "Actual.p") %in% colnames(res2$cutoff1)))

  # Custom prob ----
  pdf(NULL)
  res3 <- quiet(precision_plot(fit.all,
    cutoff = 20,
    prob = c(0.05, 0.95),
    col = c("blue", "red")
  ))
  dev.off()

  # With Legend ----
  pdf(NULL)
  expect_no_error(quiet(precision_plot(fit.all,
    cutoff = 20,
    prob = c(0.05, 0.95),
    col = c("blue", "red"),
    Legend = TRUE
  )))
  dev.off()

  # With alpha2 > 0 ----
  pdf(NULL)
  expect_no_error(quiet(precision_plot(fit.all,
    cutoff = 20,
    prob = c(0.05, 0.95),
    col = c("blue", "red"),
    alpha2 = 0.5
  )))
  dev.off()

  # Two cutoffs with Legend ----
  pdf(NULL)
  expect_no_error(quiet(precision_plot(fit.all,
    cutoff = c(17, 19),
    prob = c(0.05, 0.95),
    col = c("blue", "red"),
    Legend = TRUE,
    HRLine = list(col = c("blue", "red"))
  )))
  dev.off()
})

# =============================================================================
# 6. derive_cx options (coverage)
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test derive_cx: C5 and C95, plot=TRUE, multiple Cx values,
#'   monotonicity of means across Cx quantiles.
test_that("DeriveCxOptions", {
  # C5 ----
  res_c5 <- quiet(derive_cx(fit.all, cutoff = 20, Cx = 0.05))
  expect_true(all(c("Mean", "SD") %in% names(res_c5)))
  expect_true(res_c5["Mean"] > 0)
  expect_true(res_c5["SD"] > 0)

  # C95 ----
  res_c95 <- quiet(derive_cx(fit.all, start = 25, cutoff = 20, Cx = 0.95))
  expect_true(res_c95["Mean"] > 0)
  expect_gt(as.numeric(res_c95["Mean"]), as.numeric(res_c5["Mean"]))

  # plot = TRUE ----
  pdf(NULL)
  res_plot <- quiet(derive_cx(fit.all, cutoff = 20, Cx = 0.05, plot = TRUE))
  dev.off()
  expect_equal(as.numeric(res_plot["Mean"]), as.numeric(res_c5["Mean"]),
    tolerance = 1e-10
  )

  # Multiple Cx values ----
  res_multi <- quiet(derive_cx(fit.all,
    cutoff = 20,
    Cx = c(0.05, 0.5, 0.95)
  ))
  expect_true(is.matrix(res_multi))
  expect_equal(nrow(res_multi), 3)
  means <- res_multi[, "Mean"]
  expect_true(all(diff(means) > 0))
})
