## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  fig.width = 8,
  fig.height = 6,
  fig.align = "center",
  collapse = TRUE,
  comment = "#>",
  warning = FALSE,
  message = FALSE
)

## ----prepare-data-------------------------------------------------------------
suppressPackageStartupMessages(library(VFP))

glucose <- Glucose
glucose$DF <- 1
glucose$Mean <- (glucose$V1 + glucose$V2) / 2
glucose$VC <- (glucose$V1 - glucose$V2)^2 / 4
glucose <- glucose[glucose$VC > 0, ]

head(glucose[, c("Mean", "VC", "DF")])

## ----initial-fit--------------------------------------------------------------
fit <- fit_vfp(glucose, model.no = 1:9, quiet = TRUE)
plot(fit, type = "cv")

## ----find-outliers------------------------------------------------------------
out <- find_outliers(fit, mult = "fdr")
out$outliers$res[, c("SampleID", "OCmean", "OCvar", "OCcv", "pValue", "Outlier")]

## ----plot-outliers------------------------------------------------------------
plot_outliers(out, type = "cv")

