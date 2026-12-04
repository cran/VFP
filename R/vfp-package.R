#' @keywords internal
"_PACKAGE"

# This is a dummy roxyreqs import to include macro
## usethis namespace: start
#' @importFrom roxyreqs JunitReporterMeta
#' @import graphics
#' @import grDevices
#' @import stats
#' @import methods
#' @import gnm
#' @importFrom MASS gamma.dispersion
#' @importFrom utils capture.output
#' @importFrom utils tail
#' @importFrom VCA stepwiseVCA
#' @importFrom VCA getIP.remlVCA
## usethis namespace: end
NULL

# Backward-compatible names exported by VFP 1.4.4.

#' @export
#' @noRd
fit.vfp <- fit_vfp

#' @export
#' @noRd
fit.EP17 <- fit_ep17

#' @export
#' @noRd
predictMean <- predict_mean

#' @export
#' @noRd
deriveCx <- derive_cx

#' @export
#' @noRd
precisionPlot <- precision_plot

#' @export
#' @noRd
addGrid <- add_grid

#' @export
#' @noRd
getMat.VCA <- get_mat

#' @export
#' @noRd
Signif <- signif2

#' @export
#' @noRd
legend.rm <- legend_rm
