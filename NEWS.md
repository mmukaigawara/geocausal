# geocausal 0.4.3

* Updated the causal mediation and optimal allocation analyses

# geocausal 0.4.2

* Added unit-level propensity-score estimation, stochastic policy evaluation,
  and sequential policy learning for complete time-by-unit data, with first- and
  second-order linearized inverse-probability weights
* Added print and summary methods for unit-level policy analyses, propensity
  overlap and balance plots, and automated tests
* Improved the computational efficiency of `smooth_ppp()` (parallel computation via `future`, a new `ngroups` option) and modified the duplicated-points warning settings
* Overhauled the documentation: details, examples, references, and cross-references throughout, plus a package-level help page

# geocausal 0.4.1

* Incorporated `get_sens()` for sensitivity analysis of causal contrasts 

# geocausal 0.4.0

* Updated the package throughout to accommodate projection of location information
* Incorporated functions to perform diagnostic tests of the propensity score model

# geocausal 0.3.4

* Updated plot functions

# geoacusal 0.3.3

* Updated plot functions and restructured the package
* Updated the `get_var_bound()` function

# geocausal 0.3.1

* Incorporated functions for heterogeneity analyses
* Incorporated changes pertaining to updates in the `spatstat` package

# geocausal 0.3.0

* Updated the estimation procedure
* Introduced S3 methods throughout (changed the names of several key functions such as `plot()` and `summary()`)

# geocausal 0.2.1

* Modified the output of `get_dist_based_exp()` and `get_causal_cont()` by removing the plots of windows
* Removed imports from the `sp` package

# geocausal 0.2.0

* Updated the `get_base_dens()` function with an option to use in-sample dataset
* Updated the `get_estimates()` function to fix bugs
* Removed imports from the `raster` package (`get_dist_focus()` and `get_dist_line()`)

# geocausal 0.1.0

* Initial CRAN submission
