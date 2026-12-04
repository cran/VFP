#' @meta author Claude
#' @meta reviewer Friederike Bauland
#' @meta review_date 2026-12-01
#' @meta description Test that all functions exported by VFP 1.4.4 are still
#'   exported (reverse dependencies such as VCA and ivdtools rely on them),
#'   that legacy aliases are identical to the snake_case functions, and that
#'   aliased calls work.
test_that("LegacyExports", {
  # Exports of VFP 1.4.4 are still available ----
  exports_144 <- c(
    "Signif",
    "addGrid",
    "add_grid",
    "as_rgb",
    "coef.VFP",
    "condition_handler",
    "deriveCx",
    "derive_cx",
    "fit.EP17",
    "fit.vfp",
    "fit_ep17",
    "fit_vfp",
    "getMat.VCA",
    "get_mat",
    "get_model",
    "get_mon",
    "legend.rm",
    "legend_rm",
    "plot.VFP",
    "powfun2simple",
    "powfun3",
    "powfun3simple",
    "powfun4",
    "powfun4simple",
    "powfun5",
    "powfun5simple",
    "powfun6",
    "powfun6simple",
    "powfun7",
    "powfun7simple",
    "powfun8",
    "powfun8simple",
    "powfun9simple",
    "precisionPlot",
    "precision_plot",
    "predict.VFP",
    "predictMean",
    "predict_mean",
    "predict_model_ep17",
    "print.VFP",
    "residuals.VFP",
    "signif2",
    "summary.VFP"
  )
  expect_equal(
    setdiff(exports_144, getNamespaceExports("VFP")),
    character(0)
  )

  # Legacy aliases are identical to the new functions ----
  expect_identical(VFP::fit.vfp, VFP::fit_vfp)
  expect_identical(VFP::fit.EP17, VFP::fit_ep17)
  expect_identical(VFP::predictMean, VFP::predict_mean)
  expect_identical(VFP::deriveCx, VFP::derive_cx)
  expect_identical(VFP::precisionPlot, VFP::precision_plot)
  expect_identical(VFP::addGrid, VFP::add_grid)
  expect_identical(VFP::getMat.VCA, VFP::get_mat)
  expect_identical(VFP::Signif, VFP::signif2)
  expect_identical(VFP::legend.rm, VFP::legend_rm)

  # Old call syntax works ----
  data(MultiLotReproResults, package = "VFP")
  fit <- suppressMessages(
    VFP::fit.vfp(MultiLotReproResults, model.no = 3, quiet = TRUE)
  )
  expect_s3_class(fit, "VFP")
  expect_true(is.numeric(VFP::get_model(fit)))
})
