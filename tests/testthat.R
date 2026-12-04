library(testthat)
library(VFP)

options(testthat.output_file = "testresults.xml")

test_check("VFP", reporter = "junit")
