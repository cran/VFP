# VFP 1.5

- Restored all exports of version 1.4.4 that were unintentionally dropped,
  among them the legacy aliases `fit.vfp()`, `fit.EP17()`, `predictMean()`,
  `deriveCx()`, `precisionPlot()`, `addGrid()`, `getMat.VCA()`, `Signif()` and
  `legend.rm()` as well as `get_model()`, `get_mon()`, `fit_ep17()`,
  `predict_model_ep17()`, `signif2()`, `add_grid()`, `as_rgb()`,
  `condition_handler()` and the `powfun*()` helpers. Reverse dependencies
  'VCA' and 'ivdtools' failed without them.
- Model selection now uses Gamma-likelihood based AIC replacing that of package
  'gnm'; this may affect which model is selected as best in some cases.
- Added utility functions `get_deviance()` and `resid_dev()`.
- Added function `find_outliers()` for iterative outlier detection based on
  deviance residual ranking and likelihood ratio tests with FDR/Bonferroni
  multiplicity adjustment.
- Added function `plot_outliers()` for visualization of outlier detection results.
- In function `plot.VFP()` the residual sum of squares was replaced by the
  deviance of the selected model in the legend.
- Fixed `formatC` coercion warning in `precision_plot()` legend label
  (format = "s" replaced by format = "d" for percentage display).
- Test suite ported from RUnit to testthat (89% coverage).
- Restored the package vignette and added a vignette on outlier detection.

# VFP 1.4.4

- Bug fixed that multiple fitted models with identical AIC lead to multiple
  formulas and fit statistics added to the plot.
- Function `get_model()` added implementing the selection of the best model in
  case of identical AIC for multiple models, sequence of complexity can be
  adjusted in function `fit_vfp()` using parameter 'cpx'.
- In function `predict_mean()` algorithm to determine intersection refined.
- In `predict_mean()` when specified Y-value for which X-value shall be
  determined does not intersect with variance function NA is returned instead of
  MIN or MAX X-Value to better reflect non-convergence of the algorithm.
- Bug fixed in `signif2()` returning x if this is among -Inf, NA, NaN, Inf.
- Residuals method added for objects of class 'VFP'.

# VFP 1.4.3

- Code was refactored to comply with tidyverse style guide.
- Any function names including '.' were renamed; to be backward compatible old
  function names were made available in `.onLoad`.

# VFP 1.4.2

- Fixing bug that model 6 as the best fitting model cannot be automatically
  selected issuing an error.
- Default-setting for 'model.no' changed to 1:9 not taking model 10 into
  account as it does not fit into the class of generalized non-linear models and
  should not be compared to other models 1-9, it is still available.

# VFP 1.4.1

- PDF-vignette 'How_to_work_with_package_VFP.pdf' was deleted as CRAN-checks on
  linux OS generated warnings complaining about file size.

# VFP 1.4

- Corrected model 2 formula.
- Specifying 'xlim' in function `plot.VFP()` lead to an error when calling it
  from within another function, this was corrected by adding 'xlim' as function
  argument.
- In function `precision_plot()`, the label at the mean of the respective normal
  distribution was not correct in case of more than two specified probabilities,
  this was corrected.
- Degrees of freedom for non-linear models corrected.
- Function `fit_vfp()` was adapted to cases where a valid set of parameters in
  the re-parameterized space was found but the final gnm-fit in the original
  parameter-space did not converge. In these cases the final set of parameters is
  returned but no variance-covariance matrix is available. Thus, there will not
  be any confidence-intervals downstream.
- Adaption in the calculation of confidence intervals. These are now always
  calculated on the vc scale and then eventually transformed to the sd or cv
  scale.

# VFP 1.3

- Issue was fixed if input data contained variables with default names but user
  specified different variables, this had no effect because the variables with
  default names were used for the fitting.
- Condition handler was updated indicating an error if no result is returned by
  package gnm.
- Multiple issues were reported for model three which did not return a valid
  result, start value procedure for this model was improved.

# VFP 1.2

- A package-vignette was integrated.
- Function `precision_plot()` was added visualizing the relationship between C5
  and C95 concentrations, (im)precision and one or two cutoffs.

# VFP 1.1

- Fixed issue with 'alpha' not having any effect when being set different from
  the default in function `plot.VFP()`.
- Added function `derive_cx()` for derivation of sample-concentration at which a
  pre-defined proportion of repeated measurements would fall above the cutoff,
  e.g. C5 or C95.

# VFP 1.0

- Initial version put on CRAN.
