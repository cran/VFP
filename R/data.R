#' Beta-2-microglobulin RIA Example Data
#'
#' Results in this file are all serum/CSF clinical specimen duplicates
#' during 1998 from a low throughput Beta-2-microglobulin RIA.
#' Example data from the Variance Function Program 12.0 from Sadler.
#'
#' @format data.frame with 554 observations and 2 variables.
#' @references www.aacb.asn.au/AACB/Resources/Variance-Function-Program
#'
#' @meta id DATA01
#' @meta compliance_risk low
#' @meta implementation_complexity low
"B2mIntra_98"

#' Glucose Example Data
#'
#' Intra-day precision of arterial glucose measurement on the Precision
#' PCx instrument (Abbott Laboratories, Abbott Park, Illinois, USA).
#' The data were kindly provided by Peter Watkinson, The John Radcliffe
#' Hospital, Oxford, UK. They provide an excellent example of a situation
#' where a simple variance function should be imposed in preference to
#' accepting the fit of one of the flexible functions.
#' Example data from the Variance Function Program 12.0 from Sadler.
#'
#' @format data.frame with 206 observations and 2 variables.
#' @references www.aacb.asn.au/AACB/Resources/Variance-Function-Program
#'
#' @meta id DATA02
#' @meta compliance_risk low
#' @meta implementation_complexity low
"Glucose"

#' Multi-Lot Reproducibility Results
#'
#' Results of an imprecision experiment. There are 10 observations and
#' four variables which can be used directly as input for function
#' fit_vfp. Different samples are indicated by rownames.
#'
#' @format data.frame with 10 observations and 4 variables.
#'
#' @meta id DATA03
#' @meta compliance_risk low
#' @meta implementation_complexity low
"MultiLotReproResults"

#' Real-World Precision Experiment Data
#'
#' Results of an imprecision experiment. There are 10 observations and
#' six variables which can be used directly as input for function
#' fit_vfp. Different samples are indicated by variable "No".
#'
#' @format data.frame with 10 observations and 6 variables.
#'
#' @meta id DATA04
#' @meta compliance_risk low
#' @meta implementation_complexity low
"RealData1"

#' Serum Reproducibility Experiment Data
#'
#' Multi-site precision experiment using 6 human serum-samples and 2
#' precision control samples, which were all measured at each site on
#' 12 days, with 2 runs per day and 2 replicates per run, i.e. there
#' are 8 (sample) x 3 (sites/labs) x 12 (days) x 2 (runs) x
#' 2 (replicates) = 1152 observations overall.
#'
#' @format data.frame with 1152 observations and 5 variables.
#'
#' @meta id DATA05
#' @meta compliance_risk low
#' @meta implementation_complexity low
"ReproData"

#' T4 RIA Example Data
#'
#' Clinical specimen T4 RIA duplicates produced during 1999 by a staff
#' member. Example data from the Variance Function Program 12.0 from
#' Sadler.
#'
#' @format data.frame with 8553 observations and 2 variables.
#' @references www.aacb.asn.au/AACB/Resources/Variance-Function-Program
#'
#' @meta id DATA06
#' @meta compliance_risk low
#' @meta implementation_complexity low
"T4S9_99"
