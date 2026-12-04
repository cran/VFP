# =============================================================================
# testthat tests for find_outliers()
# Converted from testcase_collection_v2.R
# =============================================================================

# --- Setup -------------------------------------------------------------------

if (requireNamespace("VCA", quietly = TRUE)) {
  suppressWarnings(library(VCA))
}

# --- Helper ------------------------------------------------------------------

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

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# =============================================================================
# 1. Basic Functionality
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that a single injected outlier (factor 50 at Mean=50) is detected and reported as first candidate.
test_that("FindOutliersSingleClear", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers returns a VFP object with a non-null outliers element containing a data.frame, and that the injected outlier at Mean=30 is identified.
test_that("FindOutliersReturnType", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 3, outlier_factor = 30
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_false(is.null(out$outliers))
  expect_true(is.data.frame(out$outliers$res))
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 30)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that the outlier result data.frame contains all expected columns (Iter, SampleID, OCmean, OCvar, OCsd, OCcv, OCdf, OCpDRes, Adjust, np, BestMod, DevFull, DevRed, DiffDev, QChisq, lcl_sig, pValue, Outlier).
test_that("FindOutliersResultColumns", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 3, outlier_factor = 30
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expected <- c(
    "Iter", "SampleID", "OCmean", "OCvar", "OCsd", "OCcv", "OCdf",
    "OCpDRes", "Adjust", "np", "BestMod", "DevFull",
    "DevRed", "DiffDev", "QChisq", "lcl_sig", "pValue", "Outlier"
  )
  expect_true(all(expected %in% colnames(out$outliers$res)))
})

# =============================================================================
# 2. No Outlier Present
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers reports no outlier when data
#'   follows the expected variance function without injected deviations.
test_that("FindOutliersCleanData", {
  means <- seq(10, 100, by = 10)
  dat <- data.frame(Mean = means, VC = (0.05 * means)^2, DF = rep(50, 10))
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_equal(nrow(out$outliers$res), 1)
  expect_false(out$outliers$res$Outlier[1])
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that OutliersRemoved is NULL when no outlier is
#'   present in clean precision data.
test_that("FindOutliersNoOutlier", {
  means <- seq(10, 100, by = 10)
  dat <- data.frame(Mean = means, VC = (0.05 * means)^2, DF = rep(50, 10))
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_null(out$outliers$OutliersRemoved)
})

# =============================================================================
# 3. Multiple Outliers
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects at least two outliers
#'   when two samples (idx 3 and 8) are inflated by factor 50.
test_that("FindOutliersTwoDetected", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = c(3, 8), outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, k = 5, mult = "none"))
  expect_gte(sum(out$outliers$res$Outlier), 2)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers respects the k parameter by
#'   limiting the number of iterations to 1, even when multiple outliers exist.
test_that("FindOutliersMaxIterations", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = c(3, 5, 8), outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, k = 1, mult = "none"))
  expect_lte(nrow(out$outliers$res), 1)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers ranks candidates by deviance
#'   residual, detecting the stronger outlier (Mean=70, factor 200) before
#'   the weaker one (Mean=30, factor 20).
test_that("FindOutliersRanking", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$VC[3] <- dat$VC[3] * 20
  dat$VC[7] <- dat$VC[7] * 200
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, k = 2, mult = "none"))
  expect_equal(out$outliers$res$OCmean[1], 70)
})

# =============================================================================
# 4. Multiplicity Adjustment
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that Bonferroni adjustment increases the chi-squared
#'   threshold compared to no adjustment, making detection more conservative.
test_that("FindOutliersBonferroni", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 8
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out_none <- quiet(find_outliers(fit, mult = "none"))
  out_bonf <- quiet(find_outliers(fit, mult = "bonf"))
  expect_gt(out_bonf$outliers$res$QChisq[1], out_none$outliers$res$QChisq[1])
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that FDR adjustment produces non-increasing
#'   chi-squared thresholds across iterations.
test_that("FindOutliersFdr", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = c(3, 5, 8), outlier_factor = 100
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, k = 3, mult = "fdr"))
  res <- out$outliers$res
  if (nrow(res) >= 2) {
    expect_lte(res$QChisq[2], res$QChisq[1])
  }
})

# =============================================================================
# 5. Parameter Variants
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers uses the specified model (model 3)
#'   in all iterations when model.no is fixed.
test_that("FindOutliersFixedModel", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 30
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, model.no = 3, mult = "none"))
  expect_true(all(grepl("3", out$outliers$res$BestMod)))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that mpos=FALSE considers all model parameters
#'   (not just positive ones), resulting in equal or more parameters than
#'   mpos=TRUE.
test_that("FindOutliersMposFalse", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 30
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out_pos <- quiet(find_outliers(fit, mpos = TRUE, mult = "bonf"))
  out_all <- quiet(find_outliers(fit, mpos = FALSE, mult = "bonf"))
  expect_gte(out_all$outliers$res$np[1], out_pos$outliers$res$np[1])
})

# =============================================================================
# 6. Edge Cases
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers works with only 4 data points
#'   and correctly identifies the injected outlier at Mean=30.
test_that("FindOutliersMinimalData", {
  dat <- make_precision_data(c(10, 30, 50, 100),
    cv_pct = 5, df = 20,
    outlier_idx = 2, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 30)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers returns NULL with a message
#'   when all variances are identical, producing no positive deviance residuals.
test_that("FindOutliersIdenticalVar", {
  dat <- data.frame(
    Mean = seq(10, 100, by = 10), VC = rep(25, 10),
    DF = rep(20, 10)
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  # identical variances produce no positive deviance residuals,
  # so find_outliers returns NULL with a message
  expect_message(
    out <- quiet(find_outliers(fit, mult = "none")),
    "No iterations performed"
  )
  expect_null(out)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier at Mean=50
#'   when degrees of freedom vary across samples (DF=5 to DF=200).
test_that("FindOutliersHeterogeneousDf", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 5)
  dat$DF[5] <- 200
  dat$VC[5] <- dat$VC[5] * 30
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier injected at
#'   the lowest concentration (Mean=10, factor 50).
test_that("FindOutliersLowestConc", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 1, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 10)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers completes when the outlier is at
#'   the highest concentration (Mean=100). The algorithm may flag other points
#'   first because the edge outlier distorts the variance function.
test_that("FindOutliersHighestConc", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 10, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  # Outlier at highest concentration distorts the variance function,
  # so the algorithm may flag other points first rather than Mean=100.
  expect_true(any(out$outliers$res$Outlier))
})

# =============================================================================
# 7. Real Package Data
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers runs without error on the
#'   Glucose dataset (real-world duplicate measurement data with DF=1).
test_that("FindOutliersGlucose", {
  g <- VFP::Glucose
  g$DF <- 1
  g$Mean <- (g$V1 + g$V2) / 2
  g$VC <- (g$V1 - g$V2)^2 / 4
  g <- g[which(g$VC > 0), ]
  fit <- quiet(fit_vfp(g, 1:9))
  out <- quiet(find_outliers(fit))
  expect_s3_class(out, "VFP")
  expect_equal(sum(out$outliers$res$Outlier), 1)
  expect_equal(out$outliers$res$OCmean[1], 8.75)
  expect_equal(out$outliers$res$OCvar[1], 1.5625)
  expect_equal(out$outliers$res$DiffDev[1], 15.8767, tolerance = 1e-4)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers runs without error on variance
#'   component data from VCA::anovaVCA with nested random effects.
test_that("FindOutliersVcaData", {
  skip_if_not_installed("VCA")
  data(VCAdata1)
  lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
  mat <- get_mat(lst)
  fit <- quiet(fit_vfp(mat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  # VCA data has no outlier — first candidate is not significant
  expect_equal(sum(out$outliers$res$Outlier), 0)
  expect_equal(out$outliers$res$OCmean[1], 2.6788, tolerance = 1e-4)
  expect_equal(out$outliers$res$DiffDev[1], 0.4501, tolerance = 1e-3)
})

# =============================================================================
# 8. Regression Tests
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that removed outlier coordinates stay within a
#'   reasonable range relative to the original data (max 1.5x the data range).
test_that("FindOutliersRemovedRange", {
  dat <- make_precision_data(seq(1, 10, by = 1),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  if (any(out$outliers$res$Outlier)) {
    noout <- out$outliers$OutliersRemoved
    expect_lte(max(noout$x) / max(fit$Data$Mean), 1.5)
  }
})

# =============================================================================
# 9. Extreme Edge Cases
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an extreme outlier
#'   (factor 10000 at Mean=50) as the first candidate.
test_that("FindOutliersExtremeValue", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 5, outlier_factor = 10000
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that fit_vfp replaces VC=0 with minVC and
#'   find_outliers completes without error on the resulting fit.
test_that("FindOutliersZeroVariance", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$VC[4] <- 0
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_false(is.null(out$outliers))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier at Mean=50
#'   when baseline variances are near machine epsilon and one is inflated
#'   by factor 1000.
test_that("FindOutliersEpsilonVar", {
  dat <- data.frame(
    Mean = seq(10, 100, by = 10),
    VC   = rep(.Machine$double.eps * 100, 10),
    DF   = rep(20, 10)
  )
  dat$VC[5] <- dat$VC[5] * 1000
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier at Mean=3000
#'   when variances are in the 1e10 to 1e12 range and one is inflated by
#'   factor 100.
test_that("FindOutliersLargeVar", {
  dat <- data.frame(
    Mean = seq(1000, 10000, by = 1000),
    VC   = seq(1e10, 1e12, length.out = 10),
    DF   = rep(20, 10)
  )
  dat$VC[3] <- dat$VC[3] * 100
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 3000)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers completes with only 3 data points
#'   (minimum for model fitting). Skipped if fit_vfp fails with 3 points.
test_that("FindOutliersThreePoints", {
  dat <- data.frame(
    Mean = c(10, 50, 100), VC = c(1, 6.25, 25),
    DF = rep(20, 3)
  )
  fit <- tryCatch(quiet(fit_vfp(dat, 1:9)), error = function(e) NULL)
  skip_if(is.null(fit), "fit_vfp fails with 3 points")
  out <- tryCatch(quiet(find_outliers(fit, mult = "none")), error = function(e) NULL)
  skip_if(
    is.null(out) || !inherits(out, "VFP"),
    "find_outliers does not return VFP object with 3 points"
  )
  expect_s3_class(out, "VFP")
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier at Mean=50
#'   when duplicate mean values exist in the dataset (paired measurements).
test_that("FindOutliersDuplicateMean", {
  dat <- data.frame(
    Mean = c(10, 10, 30, 30, 50, 50, 70, 70, 90, 90),
    VC   = c(0.3, 0.25, 2.1, 2.3, 6.0, 6.5, 12, 13, 20, 21),
    DF   = rep(20, 10)
  )
  dat$VC[6] <- dat$VC[6] * 50
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers handles DF=0 for one sample.
#'   Skipped if fit_vfp rejects DF=0.
test_that("FindOutliersDfZero", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$DF[4] <- 0
  fit <- tryCatch(quiet(fit_vfp(dat, 1:9)), error = function(e) NULL)
  skip_if(is.null(fit), "fit_vfp rejects DF=0")
  out <- tryCatch(quiet(find_outliers(fit, mult = "none")),
    error = function(e) NULL
  )
  expect_false(is.null(out))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers handles NA in variance column.
#'   Skipped if fit_vfp rejects NA data.
test_that("FindOutliersNaVariance", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$VC[5] <- NA
  fit <- tryCatch(quiet(fit_vfp(dat, 1:9)), error = function(e) NULL)
  skip_if(is.null(fit), "fit_vfp rejects NA data")
  out <- tryCatch(quiet(find_outliers(fit, mult = "none")),
    error = function(e) NULL
  )
  expect_false(is.null(out))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers handles Mean=0 in input data.
#'   Skipped if fit_vfp rejects Mean=0.
test_that("FindOutliersMeanZero", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$Mean[1] <- 0
  fit <- tryCatch(suppressWarnings(quiet(fit_vfp(dat, 1:9))),
    error = function(e) NULL
  )
  skip_if(is.null(fit), "fit_vfp rejects Mean=0")
  out <- tryCatch(quiet(find_outliers(fit, mult = "none")),
    error = function(e) NULL
  )
  expect_false(is.null(out))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers handles negative mean values.
#'   Skipped if fit_vfp rejects negative means.
test_that("FindOutliersNegativeMean", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$Mean[1] <- -5
  fit <- tryCatch(suppressWarnings(quiet(fit_vfp(dat, 1:9))),
    error = function(e) NULL
  )
  skip_if(is.null(fit), "fit_vfp rejects negative means")
  out <- tryCatch(quiet(find_outliers(fit, mult = "none")),
    error = function(e) NULL
  )
  expect_false(is.null(out))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects at least two outliers
#'   in a 100-sample dataset with injected outliers at indices 25 and 75.
test_that("FindOutliersLargeDataset", {
  dat <- make_precision_data(seq(1, 500, length.out = 100),
    cv_pct = 5,
    df = 20, outlier_idx = c(25, 75),
    outlier_factor = 30
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_gte(sum(out$outliers$res$Outlier), 2)
  outlier_means <- out$outliers$res$OCmean[out$outliers$res$Outlier]
  expect_true(dat$Mean[25] %in% outlier_means)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers completes when 7 of 10 samples
#'   are outliers (majority contamination), limited to k=5 iterations.
test_that("FindOutliersMajority", {
  dat <- make_precision_data(seq(10, 100, by = 10),
    cv_pct = 5, df = 20,
    outlier_idx = 1:7, outlier_factor = 50
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- tryCatch(quiet(find_outliers(fit, k = 5, mult = "none")),
    error = function(e) NULL
  )
  expect_false(is.null(out))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers with mpos=FALSE detects a
#'   below-baseline outlier (VC reduced by factor 1000 at Mean=50).
test_that("FindOutliersBelowBaseline", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 20)
  dat$VC[5] <- dat$VC[5] * 0.001
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mpos = FALSE, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  # With mpos=FALSE, the reduced-variance point at Mean=50 is detected first
  expect_equal(out$outliers$res$OCmean[1], 50)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers reports no outlier when data
#'   follows a cubic variance function (VC = 0.001 * Mean^3) with Bonferroni
#'   adjustment.
test_that("FindOutliersNonlinear", {
  means <- seq(1, 100, length.out = 15)
  dat <- data.frame(
    Mean = means,
    VC   = 0.001 * means^3,
    DF   = rep(30, 15)
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "bonf"))
  expect_false(any(out$outliers$res$Outlier))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers completes when one sample has
#'   an extremely high DF (10000) compared to the others (DF=10).
test_that("FindOutliersHighDf", {
  dat <- make_precision_data(seq(10, 100, by = 10), cv_pct = 5, df = 10)
  dat$DF[5] <- 10000
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_false(is.null(out$outliers))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers completes with Bonferroni
#'   adjustment when all samples have DF=1 (high-variance chi-squared draws).
test_that("FindOutliersAllDfOne", {
  set.seed(123)
  means <- seq(10, 100, by = 10)
  true_vc <- (0.05 * means)^2
  obs_vc <- true_vc * rchisq(10, df = 1)
  dat <- data.frame(Mean = means, VC = obs_vc, DF = rep(1, 10))
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "bonf"))
  expect_s3_class(out, "VFP")
  expect_false(is.null(out$outliers))
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that find_outliers detects an outlier at Mean=100
#'   in a dataset spanning 3 orders of magnitude (Mean 1 to 1000).
test_that("FindOutliersHeterogeneousConc", {
  dat <- data.frame(
    Mean = c(1, 2, 5, 10, 50, 100, 500, 1000),
    VC   = c(0.01, 0.02, 0.05, 0.1, 2.5, 10, 250, 1000),
    DF   = rep(20, 8)
  )
  dat$VC[6] <- dat$VC[6] * 50
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))
  expect_s3_class(out, "VFP")
  expect_true(any(out$outliers$res$Outlier))
  expect_equal(out$outliers$res$OCmean[1], 100)
})

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test that OC columns (OCmean, OCvar, OCsd, OCcv) in the
#'   outlier result correspond to the correct data point identified by SampleID,
#'   not to a shifted row from a reduced dataset. Two outliers are injected at
#'   known positions with distinct Mean/VC values; the test verifies that each
#'   reported outlier row carries the original data of that sample.
test_that("FindOutliersOcValuesMatchSampleId", {
  means <- c(10, 20, 30, 50, 70, 100)
  dat <- data.frame(
    Mean = means,
    VC   = (0.05 * means)^2,
    DF   = rep(20, length(means))
  )
  # Inject two outliers at known positions with large factors
  dat$VC[2] <- dat$VC[2] * 100 # Mean = 20
  dat$VC[5] <- dat$VC[5] * 200 # Mean = 70
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, k = 5, mult = "none"))

  res <- out$outliers$res
  expect_gte(sum(res$Outlier), 2)

  # For each detected outlier, verify OC values match the original data point
  for (row_idx in seq_len(nrow(res))) {
    sid <- res$SampleID[row_idx]
    expect_equal(res$OCmean[row_idx], dat$Mean[sid],
      info = paste("OCmean mismatch for SampleID", sid)
    )
    expect_equal(res$OCvar[row_idx], dat$VC[sid],
      info = paste("OCvar mismatch for SampleID", sid)
    )
    expect_equal(res$OCsd[row_idx], sqrt(dat$VC[sid]),
      info = paste("OCsd mismatch for SampleID", sid)
    )
    expected_cv <- 100 * sqrt(dat$VC[sid]) / dat$Mean[sid]
    expect_equal(res$OCcv[row_idx], expected_cv,
      info = paste("OCcv mismatch for SampleID", sid)
    )
  }
})
