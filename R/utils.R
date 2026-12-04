# TODO: Add comment
#
# Author: schueta6
###############################################################################


#' Calculation of AIC According to VFP Model
#'
#' Computes the AIC for a VFP model based on the Gamma likelihood. This is the
#' correct AIC for variance function models where the variance is assumed to
#' follow a Gamma distribution.
#'
#' @param y         (numeric, object) vector of numerical response or object of
#'                  class 'VFP' from which all variables are extracted
#' @param mu        (numeric) predicted values of the fitted model, use values
#'                  'y' to get the AIC of the saturated model
#' @param nu        (numeric) degrees of freedom for each observation
#' @param k         (numeric) number of parameters of the fitted model
#' @param model.no  (integer) the VFP-model to use in case y is an object of
#'                  class 'VFP'. If NULL, the best fitting model will be used.
#' @param quiet     (logical) TRUE = suppress warnings from dgamma
#'
#' @return (numeric) AIC value
#'
#' @author Florian Dufey \email{florian.dufey@@roche.com}
#'
#' @examples
#' data(Glucose)
#' Glucose$DF <- 1
#' Glucose$Mean <- (Glucose$V1 + Glucose$V2) / 2
#' Glucose$VC <- (Glucose$V1 - Glucose$V2)^2 / 4
#' Glucose <- Glucose[which(Glucose$VC > 0), ]
#' fit <- fit_vfp(Glucose, 1:9)
#' # AIC of the saturated model
#' aic0 <- aicVFP(fit, mu = fit$Data$VC)
#' # AIC of best-fitting model
#' aic1 <- aicVFP(fit)
#' # deviance of the best-fitting model
#' num <- get_model(fit)
#' fit$Deviance[[num]]
#' # is equal to the difference of AIC-values
#' aic1 - aic0
#'
#' @noRd
aicVFP <- function(y = NULL, mu = NULL, nu = NULL, k = NULL,
                   model.no = NULL, quiet = FALSE) {
  if (is(y, "VFP")) {
    if (is.null(mu)) {
      mu <- predict(y, model.no = model.no)$Fitted
    }
    nu <- y$Data$DF
    k <- length(coef(y, model.no = model.no))
    y <- y$Data$VC
  }
  stopifnot(is.numeric(y))
  stopifnot(is.numeric(mu))
  stopifnot(is.numeric(k))
  stopifnot(is.numeric(nu))
  # actual AIC calculation
  disp <- 2 / nu
  if (quiet) {
    aic <- -2 * suppressWarnings(
      sum(dgamma(y, 1 / disp, scale = mu * disp, log = TRUE))
    ) + 2 * k
  } else {
    aic <- -2 * sum(
      dgamma(y, 1 / disp, scale = mu * disp, log = TRUE)
    ) + 2 * k
  }
  aic
}


#' Determine Monotony of Vector.
#'
#' @param x		(numeric) vector
#'
#' @return 1 if monotonically increasing, -1 if monotonically decreasing, otherwise,
#'         a vector of 1 or -1 indicating increasing or decreasing status
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @examples
#' x1 <- seq(-1, 1, .1)
#' x2 <- seq(1, -1, -.1)
#' y <- x1^2 / 2 + x1 / 3 - 5
#' get_mon(x1)
#' get_mon(x2)
#' get_mon(y)
#'
#' @meta id FUN417
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
get_mon <- function(x) {
  if (all(x == cummax(x))) { # monotonically increasing
    return(1)
  } else if (all(-1 * x == cummax(-1 * x))) { # monotonically decreasing
    return(-1)
  } else {
    return(sign(diff(x)))
  }
}


#' Select the Best Fitting Model.
#'
#' In case the user has not specified a specific model out of multiple fitted
#' models the one with the lowes AIC value will be selected. If multiple models
#' have the same AIC the one with the lowes complexity will be chosen.
#'
#' @param object		(object) of class "VFP"
#' @param model.no		(integer) specifying a fitted model stored in 'object'
#' @param cpx			(integer) vector specifying the order of complexity
#' 						used to select the less complex model when multiple,
#'                      identical AIC values occur, taken from the fitted object
#' 						or c(1, 2, 3, 9, 5, 4, 7, 6, 8) is used if not specified
#'
#' @return (integer) index of selected model in 'object$Models' or 'object$AIC'
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @examples
#' \donttest{
#' library(VCA)
#' data(VCAdata1)
#' lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
#' mat <- get_mat(lst) # automatically selects "total"
#' res <- fit_vfp(model.no = 1:9, Data = mat)
#' get_model(res)
#' }
#'
#' @meta id FUN416
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
get_model <- function(object, model.no = NULL, cpx = NULL, force.gnm = FALSE) {
  stopifnot(is(object, "VFP"))
  stopifnot(model.no %in% 1:9)

  if (is.null(cpx)) {
    if (is.null(object$complexity)) {
      cpx <- c(1, 2, 3, 9, 5, 4, 7, 6, 8)
    } else {
      cpx <- object$complexity
    }
  }

  cpx <- paste0("Model_", cpx)

  if (is.null(model.no)) { # automatically determine best fitting model
    AIC0 <- object$AIC # original AIC

    if (force.gnm) { # filter for models that are gnm-objects
      cls <- sapply(object$Models, function(x) class(x)[1])
      irm <- which(cls != "gnm")
      if (length(irm) > 0) {
        object$Models <- object$Models[-irm]
        object$AIC <- object$AIC[-irm]
      }
    }

    AIC <- object$AIC
    nam <- names(AIC)
    if ("Model_10" %in% nam) {
      AIC <- AIC[-which(nam == "Model_10")]
    }
    idx <- which(AIC == min(AIC, na.rm = TRUE))
    if (length(idx) > 1) { # more than one optimum, use least complex model
      mods <- nam[idx]
      bmod <- cpx[which(cpx %in% mods)[1]]
      num <- which(names(AIC0) == bmod)
      attr(num, "model") <- bmod
    } else {
      num <- which(names(AIC0) == names(AIC)[idx])
      attr(num, "model") <- nam[idx]
    }

    AIC <- NULL
  } else {
    models <- sub("Model_", "", names(object$RSS))
    if (!model.no %in% models) {
      stop(
        "Specified model ", paste0("'", model.no, "'"),
        " is not among fitted models: ",
        paste(models, collapse = ", "), "!"
      )
    } else {
      num <- which(models == model.no)
      attr(num, "model") <- paste0("Model_", model.no)
    }
  }
  num
}


#' Extract deviance residuals from a VFP object.
#'
#' @param obj        (object) class 'VFP' representing a fitted model
#' @param model.no   (integer) specifying the model No. to be used, if NULL
#'                   the best fitting model will be used.
#'
#' @noRd
resid_dev <- function(obj, model.no = NULL) {
  stopifnot(is(obj, "VFP"))
  idx.mod <- get_model(obj, model.no = model.no, force.gnm = TRUE)
  bfmod <- obj$Models[[idx.mod]]
  # call resid-function from package 'gnm'
  dres <- resid(bfmod, type = "deviance")
  dres
}

#' Extract Deviance from VFP-Object.
#'
#' The user-specified model is used or, if 'model.no=NULL' the best fitting
#' model is selected to extract the respective deviance.
#'
#' @param obj       (object) of class 'VFP'
#' @param model.no  (integer) specifying the model number to be used, if NULL,
#'                  the best fitting model will be selected
#'
#' @noRd
get_deviance <- function(obj, model.no = NULL) {
  stopifnot(is(obj, "VFP"))
  if (is.null(model.no)) {
    mod <- get_model(obj)
    dev <- obj$Deviance[mod]
  } else {
    dev <- obj$Deviance[paste0("Model_", model.no)]
  }
  dev
}


#' Iterative Outlier Detection for Fitted Precision Profile Models.
#'
#' Identifies outliers in Variance Function Profiling (VFP) models using a
#' two-phase approach. In the first phase, deviance residuals from the fitted
#' model are used to rank observations and select the \code{k} most extreme
#' candidates. In the second phase, each candidate is evaluated using a
#' Likelihood Ratio Test (LRT): the candidate is temporarily removed, the
#' best-fitting model is identified on the reduced data, and the same model
#' structure is fitted to the full data. Because the model structures are
#' identical the deviance difference is compared against a chi-squared(1)
#' distribution. The significance level \code{alpha} can be adjusted for
#' multiple testing using Bonferroni correction or False Discovery Rate (FDR).
#' The procedure stops at the first candidate that is not confirmed as an
#' outlier.
#'
#' @param obj        (object) of class \code{VFP} representing a fitted model.
#' @param model.no   (integer) model number to use. If \code{NULL}, the
#'                   model with the lowest AIC will be selected automatically.
#' @param k          (integer) maximum number of outlier candidates to evaluate.
#' @param alpha      (numeric) global significance level for the LRT.
#' @param mult       (character) multiplicity adjustment method:
#'                   \code{"fdr"} (default) = False Discovery Rate,
#'                   \code{"bonf"} = Bonferroni,
#'                   \code{"none"} = no adjustment.
#' @param mpos       (logical) if \code{TRUE}, only positive deviance residuals
#'                   (observed variance larger than predicted) are considered as
#'                   candidates and used for multiplicity adjustment. If
#'                   \code{FALSE}, all residuals are considered.
#' @param plot       (logical) if \code{TRUE}, calls \code{\link{plot_outliers}}
#'                   on the result.
#' @param type       (character) scale for plotting: \code{"cv"} (coefficient of
#'                   variation), \code{"sd"} (standard deviation), or
#'                   \code{"vc"} (variance).
#' @param ...        additional arguments passed to \code{\link{plot_outliers}},
#'                   e.g. \code{ylim}, \code{xlim}.
#'
#' @return The original \code{VFP} object with an additional list element
#'   \code{outliers} containing:
#'   \describe{
#'     \item{\code{res}}{A \code{data.frame} with one row per evaluated
#'       candidate, including the deviance residual (\code{OCpDRes}), the
#'       best-fitting model (\code{BestMod}), deviances of the full
#'       (\code{DevFull}) and reduced (\code{DevRed}) model, the deviance
#'       difference (\code{DiffDev}), the critical value (\code{QChisq}),
#'       the p-value, and a logical flag \code{Outlier}.}
#'     \item{\code{OutliersRemoved}}{A \code{data.frame} with smooth plotting
#'       coordinates of the final VFP model after outlier removal, or
#'       \code{NULL} if no outliers were found.}
#'     \item{\code{ind.out}}{Integer vector of confirmed outlier indices.}
#'   }
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @examples
#' \dontrun{
#' data(Glucose)
#' Glucose$DF <- 1
#' Glucose$Mean <- (Glucose$V1 + Glucose$V2) / 2
#' Glucose$VC <- (Glucose$V1 - Glucose$V2)^2 / 4
#' Glucose <- Glucose[which(Glucose$VC > 0), ]
#' fit <- fit_vfp(Glucose, 1:9)
#' out <- find_outliers(fit)
#' out <- find_outliers(fit, plot = TRUE)
#' out <- find_outliers(fit, plot = TRUE, mult = "none")
#' }
#'
#' @meta id FUN301
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @export
find_outliers <- function(obj, model.no = NULL, k = 5, alpha = 0.05,
                          mult = c("fdr", "bonf", "none"), mpos = TRUE,
                          plot = FALSE, type = c("cv", "sd", "vc"),
                          ...) {
  # --- check input ----------------------------------------------------------
  stopifnot(is(obj, "VFP"))

  mult <- match.arg(mult)
  type <- match.arg(type)

  dots <- list(...)

  obj0 <- obj
  res_list <- vector("list", k)
  outliers <- FALSE

  # --- add ID to data -------------------------------------------------------
  if (!"ID" %in% colnames(obj$Data)) {
    obj$Data$ID <- seq_len(nrow(obj$Data))
  }

  # --- find outlier candidates -----------------------------------------------
  dev_resids <- resid_dev(obj)

  if (mpos) {
    n_pos <- length(dev_resids[dev_resids > 0])
    k_adj <- min(k, n_pos)
    candidates <- order(dev_resids, decreasing = TRUE)[seq_len(k_adj)]
  } else {
    k_adj <- k
    n_pos <- length(dev_resids)
    candidates <- order(abs(dev_resids), decreasing = TRUE)[seq_len(k_adj)]
  }

  # --- confirm candidates via LRT -------------------------------------------
  ind.out <- NULL
  data_initial <- obj$Data

  for (i in candidates) {
    Iter <- which(candidates == i)

    data_orig <- obj$Data
    data_reduced <- obj$Data[obj$Data$ID != i, ]

    if (is.null(model.no)) {
      m <- regexpr("\\d+", names(obj$Models))
      model.no.matched <- as.numeric(regmatches(names(obj$Models), m))
      obj_reduced <- fit_vfp(data_reduced, model.no.matched)
      best_mod <- as.integer(sub(
        "Model_", "",
        attr(get_model(obj_reduced, force.gnm = TRUE), "model")
      ))
    } else {
      obj_reduced <- fit_vfp(data_reduced, model.no)
      best_mod <- as.integer(sub(
        "Model_", "",
        attr(get_model(obj_reduced, force.gnm = TRUE), "model")
      ))
    }

    obj_full_fixed <- fit_vfp(data_orig, best_mod)

    dev_full <- get_deviance(obj_full_fixed, model.no = best_mod)
    dev_reduced <- get_deviance(obj_reduced, model.no = best_mod)

    devdiff <- dev_full - dev_reduced

    if (mult == "bonf") {
      crit <- qchisq(p = 1 - alpha / n_pos, df = 1)
      lsig <- alpha / n_pos
    } else if (mult == "fdr") {
      ccl <- 1 - (seq_len(n_pos) / n_pos) * alpha
      crit <- qchisq(p = ccl[Iter], df = 1)
      lsig <- ccl[Iter]
    } else {
      crit <- qchisq(p = 1 - alpha, df = 1)
      lsig <- alpha
    }

    mod_name <- paste0("model_", best_mod)

    out <- data.frame(
      Iter = Iter,
      SampleID = i,
      OCmean = data_initial[i, "Mean"],
      OCvar = data_initial[i, "VC"],
      OCsd = sqrt(data_initial[i, "VC"]),
      OCcv = 100 * sqrt(data_initial[i, "VC"]) / data_initial[i, "Mean"],
      OCdf = data_initial[i, "DF"],
      OCpDRes = dev_resids[i],
      Adjust = mult,
      np = k_adj,
      BestMod = mod_name,
      DevFull = dev_full,
      DevRed = dev_reduced,
      DiffDev = devdiff,
      QChisq = crit,
      lcl_sig = lsig,
      pValue = pchisq(devdiff, df = 1, lower.tail = FALSE),
      Outlier = devdiff >= crit
    )

    if (devdiff >= crit) {
      ind.out <- c(ind.out, i)
    }

    res_list[[Iter]] <- out

    if (devdiff < crit) {
      break
    } else {
      outliers <- TRUE
      obj <- obj_reduced
    }
  }

  # --- compile results -------------------------------------------------------
  res_list <- Filter(Negate(is.null), res_list)
  if (length(res_list) == 0) {
    message("No iterations performed.")
    return(invisible(NULL))
  }
  res <- do.call(rbind, res_list)

  noout <- NULL
  if (outliers) {
    x <- seq(min(obj$Data$Mean), max(obj$Data$Mean), length.out = 200)
    noout <- data.frame(
      x = x,
      y_vc = predict(obj, newdata = x, type = "vc")$Fitted,
      y_sd = predict(obj, newdata = x, type = "sd")$Fitted,
      y_cv = predict(obj, newdata = x, type = "cv")$Fitted
    )
  }

  res.out <- list(
    RobustCoords = NULL,
    OutliersRemoved = noout,
    model = obj,
    model.no = model.no,
    res = res,
    alpha = alpha,
    mult = mult,
    ind.out = ind.out,
    robust = NULL
  )

  obj0$outliers <- res.out

  if (plot) {
    plot_outliers(obj0, type = type, ...)
  }

  obj0
}


#' Plot Outlier Detection Results for Precision Profiles.
#'
#' Visualizes the result of \code{\link{find_outliers}}. Shows the original
#' parametric VFP fit, highlights confirmed outliers and optionally overlays
#' the refitted model after outlier removal.
#'
#' @param obj        (object) of class \code{VFP} with an \code{outliers}
#'                   element as produced by \code{\link{find_outliers}}.
#' @param type       (character) scale for the y-axis: \code{"cv"} (coefficient
#'                   of variation), \code{"sd"} (standard deviation), or
#'                   \code{"vc"} (variance).
#' @param add.robust (logical) if \code{TRUE}, adds the robust baseline curve
#'                   as a dashed green line.
#' @param add.final  (logical) if \code{TRUE} and outliers were found, adds the
#'                   refitted VFP model (without outliers) as a red line.
#' @param ...        additional arguments, e.g. \code{ylim}, \code{xlim}.
#'
#' @return Called for its side effect (plot). Returns \code{invisible(NULL)}.
#'
#' @seealso \code{\link{find_outliers}}
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @examples
#' \dontrun{
#' data(Glucose)
#' Glucose$DF <- 1
#' Glucose$Mean <- (Glucose$V1 + Glucose$V2) / 2
#' Glucose$VC <- (Glucose$V1 - Glucose$V2)^2 / 4
#' Glucose <- Glucose[which(Glucose$VC > 0), ]
#' fit <- fit_vfp(Glucose, 1:9)
#' out <- find_outliers(fit)
#' plot_outliers(out)
#' }
#'
#' @meta id FUN302
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @export
plot_outliers <- function(obj, type = c("cv", "sd", "vc"), add.robust = FALSE,
                          add.final = TRUE, ...) {
  # --- check input -----------------------------------------------------------
  stopifnot(is(obj, "VFP"))

  if (is.null(obj$outliers)) {
    message("No outlier information available! Run 'find_outliers' first!")
    return()
  }
  type <- match.arg(type)

  stopifnot(!is.null(obj$Data$Mean))
  stopifnot(!is.null(obj$Data$VC) || !is.null(obj$Data$SD))

  # --- prepare plot data -----------------------------------------------------
  if (type == "sd" && is.null(obj$Data$SD)) {
    obj$Data$SD <- sqrt(obj$Data$VC)
  }
  if (type == "vc" && is.null(obj$Data$VC)) {
    obj$Data$VC <- (obj$Data$SD)^2
  }
  if (type == "cv" && is.null(obj$Data$CV)) {
    obj$Data$CV <- sqrt(obj$Data$VC) / obj$Data$Mean * 100
  }

  dots <- list(...)
  ylim <- dots$ylim
  xlim <- dots$xlim

  res.out <- obj$outliers
  res <- res.out$res
  noout <- res.out$OutliersRemoved
  rcoords <- res.out$RobustCoords

  outliers <- any(res$Outlier)
  model.no <- res.out$model.no
  alpha <- res.out$alpha
  mult <- res.out$mult

  if (is.null(ylim)) {
    ylim <- c(0, switch(type,
      cv = max(obj$Data$CV, res$OCcv, na.rm = TRUE),
      sd = max(obj$Data$SD, res$OCsd, na.rm = TRUE),
      vc = max(obj$Data$VC, res$OCvar, na.rm = TRUE)
    ) * 1.15)
  }

  if (is.null(xlim)) {
    xlim <- range(obj$Data$Mean, na.rm = TRUE)
  }

  # --- original model info ---------------------------------------------------
  orig_mod_idx <- get_model(obj, model.no = model.no, force.gnm = TRUE)
  orig_mod_name <- sub("_", " ", names(obj$AIC)[orig_mod_idx])
  orig_mod_formula <- obj$Formulas[orig_mod_idx]
  orig_aic <- signif2(obj$AIC[orig_mod_idx])
  orig_rss <- signif2(obj$RSS[orig_mod_idx])

  # --- final model data ------------------------------------------------------
  if (outliers) {
    obj_outlier <- obj$outliers$model
    final_model_idx <- get_model(
      obj_outlier,
      model.no = obj_outlier$model.no, force.gnm = TRUE
    )
    final_mod_name <- sub("_", " ", names(obj_outlier$AIC)[final_model_idx])
    final_mod_formula <- obj_outlier$Formulas[final_model_idx]
    final_aic <- signif2(obj_outlier$AIC[final_model_idx])
    final_rss <- signif2(obj_outlier$RSS[final_model_idx])
  }

  # --- colors ----------------------------------------------------------------
  if (outliers) {
    orig_col <- "blue"
    final_col <- "red"
  } else {
    orig_col <- "black"
  }

  # --- build plot ------------------------------------------------------------
  xval <- seq(xlim[1] * 0.75, xlim[2] * 1.05, length.out = 200)
  preds_orig <- predict(obj, model.no = model.no, newdata = xval, type = type)

  y_points <- switch(type,
    vc = obj$Data$VC,
    sd = obj$Data$SD,
    cv = obj$Data$CV
  )

  ylab_text <- switch(type,
    vc = "Variance",
    sd = "Standard Deviation",
    cv = "Coefficient of Variation [percent]"
  )

  Main <- paste0(
    "Outlier Detection: Precision Profile on ",
    switch(type,
      vc = "Variance",
      sd = "SD",
      cv = "CV"
    ),
    "-Scale"
  )

  top_margin <- ifelse(outliers && add.final, 5, 3.5)
  par(mar = c(5, 6, top_margin, 1), mgp = c(3, 0.75, 0))

  plot(xval, preds_orig$Fitted,
    type = "n", xlab = "", ylab = "",
    main = "", ylim = ylim,
    xlim = c(xlim[1] * 0.75, xlim[2] * 1.05),
    las = 1, axes = FALSE
  )

  axis(1)
  axis(2, las = 1)
  box()
  grid(col = "gray70", lty = 2)

  # --- plot header -----------------------------------------------------------
  if (outliers && add.final) {
    mtext(side = 3, line = 3, text = Main, cex = 1.3, font = 2)
    mtext(
      side = 3, line = 1.5, adj = 0,
      text = parse(text = paste0(
        "\"", orig_mod_name, ": \" ~ ", orig_mod_formula,
        " ~ \" | complete dataset |  AIC =", orig_aic,
        ",  RSS = ", orig_rss, "\""
      )),
      cex = 0.85, col = orig_col
    )
    mtext(
      side = 3, line = 0.5, adj = 0,
      text = parse(text = paste0(
        "\"", final_mod_name, ": \" ~ ", final_mod_formula,
        " ~ \" | ", sum(res$Outlier),
        " outlier(s) removed |  AIC = ", final_aic,
        ",  RSS = ", final_rss, "\""
      )),
      cex = 0.85, col = final_col
    )
    par(xpd = TRUE)
    legend(
      x = par("usr")[2],
      y = par("usr")[4] + 0.02 * diff(par("usr")[3:4]),
      legend = "Confirmed Outlier",
      col = "red", pch = 17, pt.cex = 1.5, bty = "n",
      xjust = 1, yjust = 0
    )
    par(xpd = FALSE)
  } else {
    mtext(side = 3, line = 2, text = Main, cex = 1.3, font = 2)
    mtext(
      side = 3, line = 0.5, adj = 0,
      text = parse(text = paste0(
        "\"", orig_mod_name, ": \" ~ ", orig_mod_formula,
        " ~ \" | complete dataset |  AIC =", orig_aic,
        ",  RSS = ", orig_rss, "\""
      )),
      cex = 0.85
    )
  }

  # --- axis labels -----------------------------------------------------------
  mtext(side = 1, line = 3, text = "Mean", cex = 1.25)
  mtext(side = 2, line = 4, text = ylab_text, cex = 1.25)

  # --- original model line ---------------------------------------------------
  lines(xval, preds_orig$Fitted, col = orig_col, lwd = 2)

  # --- data points -----------------------------------------------------------
  points(obj$Data$Mean, y_points, pch = 16, col = "blue", cex = 1)

  # --- final model line ------------------------------------------------------
  if (outliers && add.final) {
    y_final <- switch(type,
      vc = noout$y_vc,
      sd = noout$y_sd,
      cv = noout$y_cv
    )
    lines(noout$x, y_final, col = final_col, lwd = 2)
  }

  # --- multiplicity info -----------------------------------------------------
  madj <- c(
    bonf = "Bonferroni", fdr = "False Discovery Rate",
    none = "No Adjustment"
  )
  mtext(
    side = 1, line = 2.5, at = par("usr")[1], adj = 0, col = "blue",
    text = paste0("Multiplicity Adj:  ", madj[mult])
  )
  mtext(
    side = 1, line = 2.5, at = par("usr")[2], adj = 1, col = "blue",
    text = paste0("Global alpha:  ", alpha)
  )

  # --- outlier points --------------------------------------------------------
  if (outliers) {
    tmp.out <- res[which(res$Outlier), ]
    y.out <- switch(type,
      cv = tmp.out$OCcv,
      sd = tmp.out$OCsd,
      vc = tmp.out$OCvar
    )
    points(tmp.out$OCmean, y.out, pch = 17, col = "red", cex = 1.5)
  }

  # --- robust baseline -------------------------------------------------------
  if (add.robust && !is.null(rcoords)) {
    y_line <- switch(type,
      vc = rcoords$y_vc,
      sd = rcoords$y_sd,
      cv = rcoords$y_cv
    )
    lines(rcoords$x, y_line, col = "darkgreen", lwd = 2, lty = 2)
  }

  invisible(NULL)
}


#' Condition-Handling Without Losing Information.
#'
#' Function is intented to wrap expressions provided and catching
#' all potentially useful information generated by the wrapped expression, i.e.
#' errors, warnings, and messages.
#'
#' @param expr		(expression) for which exception handling should be provided
#' @param file		(character) string specifying a file to which all captured output
#' 					shall be written
#'
#' @return 	(list) with element "result", "status" (0 = no warnings, no errors), 1 = warnings
#' 			were caught, 2 = errors were caught no result generated, "warnings", "errors",
#' 			"messages"
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @aliases conditionHandler
#'
#' @examples
#' condition_handler(warning("This is a warning!"))
#' f <- function(expr) {
#'   warning("This a warning!")
#'   eval(expr)
#' }
#' condition_handler(f(1 / 2))
#' condition_handler(stop("This is an error!"))
#' condition_handler(1 / "a")
#'
#' @meta id FUN421
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
condition_handler <- function(expr, file = NULL) {
  Warnings <- Errors <- Messages <- NULL
  status <- 0
  # handle warnings
  WHandler <- function(w) {
    status <<- 1
    Warnings <<- c(Warnings, w$message) # list(w))
    invokeRestart("muffleWarning")
  }
  # handle messages
  MHandler <- function(m) {
    Messages <<- c(Messages, m$message) # list(m))
    invokeRestart("muffleMessage")
  }
  # handle errors
  if (!is.null(file) && file.exists(file)) {
    capture.output(
      result <- try(withCallingHandlers(expr, warning = WHandler, message = MHandler), silent = TRUE),
      file = file, append = TRUE
    )
  } else {
    result <- try(withCallingHandlers(expr, warning = WHandler, message = MHandler), silent = TRUE)
  }

  if (is(result[[1]], "try-error") || is(result, "try-error")) {
    Errors <- attr(result, "condition")$message
    result <- NA
    status <- 2
  }

  if (is.null(result)) {
    status <- 2
    # 	Errors <- "A model could not be fitted. Please check 'messages' and 'warnings'!"
    Errors <- paste("A model could not be fitted:", Warnings, Messages, sep = " | ")
  }

  res <- list(result = result, status = status, warnings = Warnings, errors = Errors, messages = Messages)

  res
}


#' Transform list of VCA-object into VFP-matrix required for fitting.
#'
#' @param obj		(list) of VCA-objects
#' @param vc		(integer, character) either an integer specifying a variance component
#' 					or the name of a variance component; can also be a vector of integers
#' 					specifying a continuous sequence of variance components always including
#' 					'error' (repeatability)
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @aliases getMat.VCA
#'
#' @examples
#' \donttest{
#' library(VCA)
#' data(VCAdata1)
#' lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
#' get_mat(lst) # automatically selects 'total'
#' # pooled version of intermediate precision (error+run+day)
#' get_mat(lst, 4:6)
#' # only repeatability ('error')
#' get_mat(lst, "error")
#' # use remlVCA instead
#' lst2 <- remlVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
#' get_mat(lst2)
#' }

#'
#' @meta id FUN201
#' @meta compliance_risk low
#' @meta implementation_complexity low
#'
#' @export
get_mat <- function(obj, vc = 1) {
  stopifnot(is(obj, "list"))
  stopifnot(all(sapply(obj, class) == "VCA"))
  stopifnot(is.numeric(vc) || is.character(vc))
  tab <- obj[[1]]$aov.tab
  if (is.numeric(vc)) {
    stopifnot(all(vc %in% 1:nrow(tab)))
    nm <- vc
    vc <- rownames(tab)[vc]
  } else {
    stopifnot(all(vc %in% rownames(tab)))
    nm <- (1:nrow(tab))[which(rownames(tab) %in% vc)]
  }

  if (length(nm) > 1) {
    if (max(nm) != nrow(tab) || !(all(diff(nm) == 1))) {
      stop("When specifying a sequence of variance components, it must include 'error' and be continuous!")
    }
  }
  if (length(vc) > 1) {
    if (obj[[1]]$EstMethod == "ANOVA") {
      tmp <- lapply(obj, stepwiseVCA) # perform all combinations of VCA if ANOVA was used
      idx <- suppressWarnings(which(unlist(lapply(tmp[[1]], function(x) all(rownames(x$aov.tab) == c("total", vc))))))
      for (i in 1:length(tmp)) {
        tmp[[i]] <- tmp[[i]][[idx]]
      }
    } else { # objects generated by REML-estimation
      tmp <- lapply(obj, getIP.remlVCA, vc = vc[1])
    }

    obj <- tmp
    vc <- "total"
  }

  mat <- t(sapply(obj, function(x) c(Mean = x$Mean, x$aov.tab[vc, c("DF", "VC")])))
  rn <- rownames(mat)
  cn <- colnames(mat)
  mat <- matrix(as.numeric(mat), ncol = 3, dimnames = list(rn, cn))
  mat <- mat[order(unlist(mat[, "Mean"])), ]
  mat <- as.data.frame(mat)
  mat$SD <- sqrt(mat$VC)
  mat$CV <- mat$SD * 100 / mat$Mean
  mat
}


#' Adapted Version of Function 'signif'
#'
#' This function adapts base-function \code{\link{signif}}
#' by always returning integer values in case the number of
#' requested significant digits is less than the the number of
#' digits in front of the decimal separator. In case of -Inf, Inf,
#' NA, and NaN the same value will be returned.
#'
#' @param x			(numeric) value to be rounded to the desired number
#' 					of significant digits
#' @param digits	(integer) number of significant digits
#' @param as.char	(logical) TRUE = return character string, otherwise,
#' 					a numeric value will be returned
#' @param ...		additional parameters
#'
#' @return 	number with 'digits' significant digits, if 'as.char=TRUE' "character" objects will be
#' 			returned otherwise objects of mode "numeric"
#'
#' @aliases Signif
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @examples
#' identical(signif2(1.23456, 4), "1.235")
#' identical(signif2(-1.23456, 4), "-1.235")
#' identical(signif2(0.123456, 5), "0.12346")
#' identical(signif2(-12.5678, digits = 2), "-13")
#' identical(signif2(0.490021, digits = 4), "0.4900")
#' identical(signif2(c(1.203, 4.56), digits = 3, as.char = FALSE), c(1.20, 4.56))
#' identical(signif2(c(1.203, 4.56), digits = 3, as.char = TRUE), c("1.20", "4.56"))
#' identical(signif2(0.003404, 3), "0.00340")
#' identical(signif2(0.00034004, 4), "0.0003400")
#' identical(signif2(12345.67, 4), "12346")
#' identical(signif2(12345.67, 3), "12346")
#' identical(signif2(123456, 3), "123456")
#'
#' @meta id FUN420
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
signif2 <- function(x, digits = 4, as.char = TRUE, ...) {
  call <- match.call()
  stopifnot(is.numeric(x))
  if (length(x) > 1) {
    return(sapply(x, signif2, digits = digits, as.char = as.char))
  }
  if (x %in% c(-Inf, NA, NaN, Inf)) {
    return(x)
  }
  sgn <- sign(x)
  x <- abs(x)
  # number of digits left of comma
  Ndbc <- nchar(substr(as.character(x), 1, regexpr("\\.", as.character(x)) - 1))
  if (Ndbc == 0) {
    Ndbc <- nchar(x)
  } else if (Ndbc == 1 && substr(x, 1, 1) == "0") {
    Ndbc <- 0
  }
  x <- signif(x, ifelse(Ndbc > digits, Ndbc, digits))
  NcX <- nchar(x)
  comma <- grepl("\\.", x)
  if (comma) {
    if (Ndbc > 0) {
      NcX <- NcX - 1
    } else {
      x2 <- sub("0.", "", x)
      Nz <- regexpr("^[0]+", x2)
      if (Nz > -1) { # non-significant zeros right of comma
        NcX <- NcX - (2 + attr(Nz, "match.length"))
      } else {
        NcX <- NcX - 2
      }
    }
  }

  if (NcX < digits) {
    x <- paste0(x, ifelse(comma, "", "."), paste(rep(0, digits - NcX), collapse = ""))
  }
  if (sgn == -1) {
    x <- paste0("-", x)
  }
  if (as.char) {
    x <- as.character(x)
  } else {
    x <- as.numeric(x)
  }
  x
}


#' Add a Grid to an Existing Plot.
#'
#' It is possible to use automatically determined grid lines (\code{x=NULL, y=NULL}) or specifying the number
#' of cells \code{x=3, y=4} as done by \code{grid}. Additionally, x- and y-locations of grid-lines can be specified,
#' e.g. \code{x=1:10, y=seq(0,10,2)}.
#'
#' @param x         (integer, numeric) single integer specifies number of cells, numeric vector specifies vertical grid-lines
#' @param y         (integer, numeric) single integer specifies number of cells, numeric vector specifies horizontal grid-lines
#' @param col       (character) color of grid-lines
#' @param lwd       (integer) line width of grid-lines
#' @param lty       (integer) line type of grid-lines
#'
#' @aliases addGrid
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @meta id FUN422
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
add_grid <- function(x = NULL, y = NULL, col = "lightgray", lwd = 1L, lty = 3L) {
  if (all(is.null(c(x, y))) || all(length(c(x, y)) < 2)) { # call grid function
    grid(nx = x, ny = y, col = col, lwd = lwd, lty = lty)
  } else {
    if (length(x) == 0) { # NULL
      xticks <- axTicks(side = 1)
    } else if (length(x) == 1) {
      U <- par("usr")
      xticks <- seq.int(U[1L], U[2L], length.out = x + 1)
    } else {
      xticks <- x
    }

    if (length(y) == 0) { # NULL
      yticks <- axTicks(side = 2)
    } else if (length(y) == 1) {
      U <- par("usr")
      yticks <- seq.int(U[3L], U[4L], length.out = y + 1)
    } else {
      yticks <- y
    }

    abline(v = xticks, col = col, lwd = lwd, lty = lty)
    abline(h = yticks, col = col, lwd = lwd, lty = lty)
  }
}


#' Convert Color-Name or RGB-Code to Possibly Semi-Transparent RGB-code.
#'
#' Function takes the name of a color and converts it into the rgb space. Parameter "alpha" allows
#' to specify the transparency within \[0,1\], 0 meaning completey transparent and 1 meaning completey
#' opaque. If an RGB-code is provided and alpha != 1, the RGB-code of the transparency adapted color
#' will be returned.
#'
#' @param col (character) name of the color to be converted/transformed into RGB-space (code). Only
#'               those colors can be used which are part of the set returned by function colors(). Defaults
#'               to "black".
#' @param alpha (numeric) value specifying the transparency to be used, 0 = completely transparent,
#'               1 = opaque.
#'
#' @return RGB-code
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @aliases as.rgb
#'
#' @examples
#' # convert character string representing a color to RGB-code
#' # using alpha-channel of .25 (75 percent transparent)
#' as_rgb("red", alpha = .25)
#'
#' # same thing now using the RGB-code of red (alpha=1, i.e. as_rgb("red"))
#' as_rgb("#FF0000FF", alpha = .25)

#'
#'
#' @meta id FUN423
#' @meta compliance_risk low
#' @meta implementation_complexity low
#' @keywords internal
#' @export
as_rgb <- function(col = "black", alpha = 1) {
  if (length(col) > 1 && (length(alpha) == 1 || length(alpha) < length(col))) # unclear which alpha to use or only one alpha specified
    {
      if (length(alpha) < length(col) && length(alpha) > 1) {
        warning("Multiple (but too few) 'alpha' specified! Only use 'alpha[1]' for each color!")
      }
      return(sapply(col, as_rgb, alpha = alpha[1]))
    }
  if (length(col) > 1 && length(col) <= length(alpha)) # process each color separately
    {
      res <- character()
      for (i in 1:length(col)) {
        res <- c(res, as_rgb(col[i], alpha[i]))
      }
      return(res)
    }
  if (col %in% colors()) {
    return(rgb(t(col2rgb(col)) / 255, alpha = alpha))
  } else {
    col <- sub("#", "", col)
    R <- as.numeric(paste("0x", substr(col, 1, 2), sep = ""))
    G <- as.numeric(paste("0x", substr(col, 3, 4), sep = ""))
    B <- as.numeric(paste("0x", substr(col, 5, 6), sep = ""))
    return(rgb(R / 255, G / 255, B / 255, alpha = alpha, maxColorValue = 1))
  }
}


#' Add Legend to Right Margin.
#'
#' This function accepts all parameters applicable in and forwards them to function \code{\link{legend}}.
#' There will be only made some modifications to the X-coordinate ensuring that the legend is plotted in
#' the right margin of the graphic device. Make sure that you have reserved sufficient space in the right
#' margin, e.g. 'plot.VFP(....., mar=c(4,5,4,10))'.
#'
#' @param x			(character, numeric) either one of the character strings "center","bottomright", "bottom", "bottomleft",
#' 					"left", "topleft", "top", "topright", "right" or a numeric values specifying the X-coordinate in user
#' 					coordinates
#' @param y			(numeric) value specifying the Y-coordiante in user coordinates, only used in case 'x' is numeric
#' @param offset	(numeric) value in \[0, 0.5\] specifying the offset as fraction in regard to width of the right margin
#' @param ...		all parameters applicable in function \code{\link{legend}}
#'
#' @author Andre Schuetzenmeister \email{andre.schuetzenmeister@@roche.com}
#'
#' @aliases legend.rm
#' @meta id FUN204
#' @meta compliance_risk low
#' @meta implementation_complexity low
#'
#' @examples
#' \donttest{
#' library(VCA)
#' data(VCAdata1)
#' # perform VCA-anaylsis
#' lst <- anovaVCA(y ~ (device + lot) / day / run, VCAdata1, by = "sample")
#' # transform list of VCA-objects into required matrix
#' mat <- get_mat(lst) # automatically selects "total"
#' mat
#'
#' # fit all 9 models batch-wise
#' res <- fit_vfp(model.no = 1:9, Data = mat)
#'
#' plot(res, mar = c(5.1, 4.1, 4.1, 15), Crit = NULL)
#'
#' legend_rm(
#'   cex = 1.25, text.font = 10,
#'   legend = c(
#'     paste0("AIC:    ", signif(as.numeric(res$AIC["Model_6"]), 4)),
#'     paste0("Dev:    ", signif(as.numeric(res$Deviance["Model_6"]), 4)),
#'     paste0("RSS:    ", signif(as.numeric(res$RSS["Model_6"]), 4))
#'   )
#' )
#' }

#'
#'
#' @export
legend_rm <- function(x = c(
                        "center", "bottomright", "bottom", "bottomleft",
                        "left", "topleft", "top", "topright", "right"
                      ),
                      y = NULL, offset = .05, ...) {
  stopifnot(is.numeric(x) || is.character(x))
  if (is.character(x)) {
    x <- match.arg(x[1], choices = c(
      "center", "bottomright", "bottom", "bottomleft",
      "left", "topleft", "top", "topright", "right"
    ))
  } else {
    stopifnot(is.numeric(y))
  }

  par(xpd = TRUE)
  args <- list(...)

  USR <- par("usr")
  PLT <- par("plt")
  FIG <- par("fig")

  wrm <- FIG[2] - PLT[2] # width right margin
  hrm <- PLT[4] - PLT[3]

  if (is.character(x)) {
    X.orig <- x
    xjust <- 0.5 # defaults to center
    x <- PLT[2] + 0.5 * wrm
    yjust <- 0.5
    y <- PLT[3] + 0.5 * hrm

    if (grepl("left", X.orig)) {
      xjust <- 0
      x <- PLT[2] + offset * wrm
    }
    if (grepl("right", X.orig)) {
      xjust <- 1
      x <- PLT[2] + (1 - offset) * wrm
    }
    if (grepl("top", X.orig)) {
      yjust <- 1
      y <- PLT[3] + (1 - offset) * hrm
    }
    if (grepl("bottom", X.orig)) {
      yjust <- 0
      y <- PLT[3] + offset * hrm
    }
  }

  x <- grconvertX(x, from = "nic", to = "user")
  y <- grconvertY(y, from = "nic", to = "user")

  args$x <- x
  args$y <- y
  args$xjust <- xjust
  args$yjust <- yjust

  do.call(legend, args)
  par(xpd = FALSE)
}
