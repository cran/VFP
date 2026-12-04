# =============================================================================
# Additional tests to improve coverage for R/utils.R
# =============================================================================

# nolint start: Use eval(parse()) so quiet() has no srcref — prevents covr from
# collapsing all tests that call quiet() into a single trace key.
quiet <- eval(parse(text = "function(expr) { invisible(capture.output(r <- expr)); r }"))
# nolint end

# --- No top-level setup; each test creates its own fit -----------------------

# =============================================================================
# aicVFP
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test aicVFP: VFP object input, raw vector input,
#'   saturated model AIC, quiet mode, deviance equals AIC difference.
test_that("AicVfp", {
  g <- VFP::Glucose
  g$DF <- 1
  g$Mean <- (g$V1 + g$V2) / 2
  g$VC <- (g$V1 - g$V2)^2 / 4
  g <- g[which(g$VC > 0), ]
  fit_glucose <- quiet(fit_vfp(g, 1:9))

  # VFP object input, auto-predict ----
  aic1 <- aicVFP(fit_glucose)
  expect_true(is.numeric(aic1))
  expect_true(is.finite(aic1))

  # VFP object with explicit mu (saturated model) ----
  aic0 <- aicVFP(fit_glucose, mu = fit_glucose$Data$VC)
  expect_true(is.numeric(aic0))

  # Deviance equals AIC difference ----
  num <- get_model(fit_glucose)
  dev_stored <- fit_glucose$Deviance[[num]]
  expect_equal(as.numeric(aic1 - aic0), as.numeric(dev_stored), tolerance = 1e-4)

  # Specific model.no ----
  aic_m3 <- aicVFP(fit_glucose, model.no = 3)
  expect_true(is.numeric(aic_m3))

  # Raw vector input ----
  y <- fit_glucose$Data$VC
  mu <- predict(fit_glucose)$Fitted
  nu <- fit_glucose$Data$DF
  k <- length(coef(fit_glucose))
  aic_raw <- aicVFP(y = y, mu = mu, nu = nu, k = k)
  expect_equal(aic_raw, aic1, tolerance = 1e-10)

  # quiet = TRUE suppresses warnings ----
  aic_q <- aicVFP(fit_glucose, quiet = TRUE)
  expect_equal(aic_q, aic1, tolerance = 1e-10)
})

# =============================================================================
# get_mon
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test get_mon: monotonically increasing, decreasing,
#'   and non-monotonic vectors.
test_that("GetMon", {
  # Monotonically increasing ----
  expect_equal(get_mon(1:10), 1)

  # Monotonically decreasing ----
  expect_equal(get_mon(10:1), -1)

  # Non-monotonic ----
  x <- c(1, 3, 2, 5, 4)
  res <- get_mon(x)
  expect_equal(length(res), length(x) - 1)
  expect_equal(res, sign(diff(x)))
})

# =============================================================================
# get_model
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test get_model: auto-select best model, specific model.no,
#'   force.gnm filtering, invalid model error.
test_that("GetModel", {
  g <- VFP::Glucose
  g$DF <- 1
  g$Mean <- (g$V1 + g$V2) / 2
  g$VC <- (g$V1 - g$V2)^2 / 4
  g <- g[which(g$VC > 0), ]
  fit_glucose <- quiet(fit_vfp(g, 1:9))

  # Auto-select best model ----
  num <- get_model(fit_glucose)
  expect_true(is.numeric(num))
  expect_true(num >= 1 && num <= length(fit_glucose$Models))
  expect_true(!is.null(attr(num, "model")))

  # Specific model.no ----
  num3 <- get_model(fit_glucose, model.no = 3)
  expect_equal(attr(num3, "model"), "Model_3")

  # force.gnm = TRUE ----
  num_gnm <- get_model(fit_glucose, force.gnm = TRUE)
  expect_true(is.numeric(num_gnm))

  # Invalid model.no raises error ----
  fit_single <- quiet(fit_vfp(g, model.no = 3))
  expect_error(get_model(fit_single, model.no = 7), "not among fitted models")
})

# =============================================================================
# get_deviance
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test get_deviance: auto-select and specific model.no.
test_that("GetDeviance", {
  g <- VFP::Glucose
  g$DF <- 1
  g$Mean <- (g$V1 + g$V2) / 2
  g$VC <- (g$V1 - g$V2)^2 / 4
  g <- g[which(g$VC > 0), ]
  fit_glucose <- quiet(fit_vfp(g, 1:9))

  # Auto-select ----
  dev <- get_deviance(fit_glucose)
  expect_true(is.numeric(dev))
  expect_true(dev > 0)

  # Specific model.no ----
  dev3 <- get_deviance(fit_glucose, model.no = 3)
  expect_true(is.numeric(dev3))
  expect_equal(as.numeric(dev3), as.numeric(fit_glucose$Deviance["Model_3"]))
})

# =============================================================================
# resid_dev
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test resid_dev: returns numeric vector of correct length,
#'   sum of squared deviance residuals equals total deviance.
test_that("ResidDev", {
  g <- VFP::Glucose
  g$DF <- 1
  g$Mean <- (g$V1 + g$V2) / 2
  g$VC <- (g$V1 - g$V2)^2 / 4
  g <- g[which(g$VC > 0), ]
  fit_glucose <- quiet(fit_vfp(g, 1:9))

  dres <- resid_dev(fit_glucose)
  expect_true(is.numeric(dres))
  expect_equal(length(dres), nrow(fit_glucose$Data))

  # sum(d^2) must equal total deviance ----
  expect_equal(
    sum(dres^2),
    as.numeric(get_deviance(fit_glucose)),
    tolerance = 1e-6
  )
})

# =============================================================================
# signif2
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test signif2: special values (Inf, NA, NaN), negative
#'   numbers, as.char toggle, vector input.
test_that("Signif2", {
  # Special values ----
  expect_equal(signif2(Inf), Inf)
  expect_true(is.na(signif2(NA_real_)))
  expect_true(is.nan(signif2(NaN)))
  expect_equal(signif2(-Inf), -Inf)

  # Negative number ----
  expect_equal(signif2(-12.5678, digits = 2), "-13")

  # as.char = FALSE ----
  res <- signif2(1.203, digits = 3, as.char = FALSE)
  expect_true(is.numeric(res))
  expect_equal(res, 1.20)

  # Vector input ----
  res_vec <- signif2(c(1.203, 4.56), digits = 3)
  expect_equal(length(res_vec), 2)
})

# =============================================================================
# condition_handler
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test condition_handler: captures warnings, errors,
#'   and messages correctly.
test_that("ConditionHandler", {
  # Warning captured ----
  res <- condition_handler(warning("test warning"))
  expect_equal(res$status, 1)
  expect_true(length(res$warnings) > 0)

  # Error captured ----
  res <- condition_handler(stop("test error"))
  expect_equal(res$status, 2)
  expect_true(length(res$errors) > 0)
  expect_true(is.na(res$result))

  # Normal result ----
  res <- condition_handler(1 + 1)
  expect_equal(res$status, 0)
  expect_equal(res$result, 2)
})

# =============================================================================
# as_rgb
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test as_rgb: named color, hex input, alpha transparency,
#'   vector input.
test_that("AsRgb", {
  # Named color ----
  res <- as_rgb("red")
  expect_true(is.character(res))
  expect_true(grepl("^#", res))

  # Named color with alpha ----
  res_alpha <- as_rgb("red", alpha = 0.5)
  expect_true(nchar(res_alpha) == 9) # #RRGGBBAA

  # Hex input ----
  res_hex <- as_rgb("#FF0000FF", alpha = 0.25)
  expect_true(grepl("^#", res_hex))

  # Vector of colors ----
  res_vec <- as_rgb(c("red", "blue"), alpha = 0.5)
  expect_equal(length(res_vec), 2)

  # Vector of colors with vector of alphas ----
  res_vec2 <- as_rgb(c("red", "blue"), alpha = c(0.3, 0.7))
  expect_equal(length(res_vec2), 2)
})

# =============================================================================
# add_grid
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test add_grid: default grid, numeric vectors, single
#'   integer cell count.
test_that("AddGrid", {
  # Default grid (NULL, NULL) ----
  pdf(NULL)
  plot(1:10)
  expect_no_error(add_grid())

  # Numeric vectors ----
  expect_no_error(add_grid(x = 1:5, y = seq(0, 10, 2)))

  # Single integer (cell count) ----
  expect_no_error(add_grid(x = 3, y = 4))

  # Only x specified ----
  expect_no_error(add_grid(x = 1:5))

  # Only y specified ----
  expect_no_error(add_grid(y = 1:5))
  dev.off()
})

# =============================================================================
# plot_outliers
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test plot_outliers: with outliers on cv/sd/vc scale,
#'   without outliers, missing outlier info message.
test_that("PlotOutliers", {
  # Setup: create outlier data ----
  dat <- data.frame(
    Mean = seq(10, 100, by = 10),
    VC = c(1, 2, 3, 4, 500, 6, 7, 8, 9, 10),
    DF = rep(20, 10)
  )
  fit <- quiet(fit_vfp(dat, 1:9))
  out <- quiet(find_outliers(fit, mult = "none"))

  # Plot on CV scale ----
  pdf(NULL)
  expect_no_error(quiet(plot_outliers(out, type = "cv")))
  dev.off()

  # Plot on SD scale ----
  pdf(NULL)
  expect_no_error(quiet(plot_outliers(out, type = "sd")))
  dev.off()

  # Plot on VC scale ----
  pdf(NULL)
  expect_no_error(quiet(plot_outliers(out, type = "vc")))
  dev.off()

  # Plot without outliers (clean data) ----
  dat_clean <- data.frame(
    Mean = seq(10, 100, by = 10),
    VC = seq(1, 10),
    DF = rep(20, 10)
  )
  fit_clean <- quiet(fit_vfp(dat_clean, 1:9))
  out_clean <- quiet(find_outliers(fit_clean, mult = "none"))
  if (!is.null(out_clean)) {
    pdf(NULL)
    expect_no_error(quiet(plot_outliers(out_clean, type = "cv")))
    dev.off()
  }

  # No outlier info: message ----
  expect_message(plot_outliers(fit), "No outlier information")
})

# =============================================================================
# legend_rm
# =============================================================================

#' @meta author Friederike Bauland
#' @meta reviewer Andre Schuetzenmeister
#' @meta review_date 2026-07-03
#' @meta description Test legend_rm: all character position keywords.
test_that("LegendRm", {
  pdf(NULL)
  plot(1:10, mar = c(5, 4, 4, 10))

  # Character positions ----
  positions <- c(
    "center", "topleft", "topright", "bottomleft",
    "bottomright", "left", "right", "top", "bottom"
  )
  for (pos in positions) {
    expect_no_error(legend_rm(x = pos, legend = "test"))
  }

  # Numeric coordinates (not supported without xjust/yjust) ----
  # legend_rm with numeric x requires y, which sets xjust/yjust internally
  # only character positions are fully supported
  dev.off()
})
