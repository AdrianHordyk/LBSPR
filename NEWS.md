# LBSPR 0.2.0

## Bug Fixes
- GTG model: selectivity in the survival recursion is now evaluated at the length class midpoints, consistent with M/K. Previously selectivity was evaluated one class (`LBSPRsim()`) or half a class (`LBSPRfit()`) below the midpoint, which biased SPR upward as bin width increased. The minimum legal length retention curve in `LBSPRsim()` had the same offset and is also fixed. Thanks to Henning Winker for reporting this (#21)
- GTG model: natural mortality is now included in the first length class when fitting
- `LBSPRfit()` now uses the `method` set in `Control` (default "BFGS"). Previously the default was ignored and all fits used Nelder-Mead. Estimates change only in the last decimal places. `method` is now documented as a `Control` option. Thanks to russorat for reporting this (#20)
- Age-structured model (`modtype="absel"`): `LBSPRsim()` and `LBSPRfit()` failed with "object 'SelLen2a' not found" since the minimum legal length update in May 2022. The model now runs and fills the `Select` slot. `LBSPRsim()` warns that `MLL` is ignored by this model
- Yield-per-recruit: the GTG model applied selectivity twice when calculating `YPR` and `Yield`. `YPR` is now the retained catch weight. The age-structured model now calculates `YPR` from weight-at-length (`Walpha`, `Wbeta`) instead of the fecundity exponent `FecB`. SPR estimates are unaffected
- `calcCurves()`, `plotCurves()` and the yield curves in `plotSim()` now use the same model settings as the simulation or fit. Previously they always used the GTG model with default settings, so the curves were wrong for the age-structured model (`modtype="absel"`). The settings are stored in a new `Control` slot in `LB_obj`
- `LBSPRfit()` now stores the length bins of the data (`BinMin`, `BinMax`, `BinWidth`) in the returned object, so curves from a fitted model use the same bins as the fit. Previously the curves used default bins and could differ from those of an equivalent `LBSPRsim()`
- `plotTarg()` always plotted the first year of length data, regardless of `yr`, and labelled a single year as 1. It now plots and labels the selected years. `SL50` and `SL95` can be a single value, or one value for each year
- `plotTarg()` has a new `Control` argument. Previously the target size composition was always from the GTG model with default settings
- `plotSim()` scaled the catch incorrectly relative to the unfished population. The fished catch was almost invisible when `BinMin` was greater than 0, and somewhat too high or low otherwise
- `calcCurves()` now uses the last year, with a message, if the object has estimates for more than one year. Previously the selectivity values of all years were mixed together
- `LBSPRfit()`: the length classes added below the smallest bin in the data were misaligned if the bins did not start at a multiple of the bin width. They now match `LBSPRsim()`. The effect on estimates is negligible
- `LBSPRfit()`: the number of growth-type-groups is now increased for narrow length bins, as it already was in `LBSPRsim()`
- `LBSPRfit()` with `modtype="absel"`: the largest length class was ignored when fitting, and `pen=FALSE` had no effect
- Variance of SL95: the delta-method calculation was missing the factor of 2 on the covariance term (found while answering #19)
- Variance of SPR: the delta-method calculation in `LBSPRfit()` perturbed SL95 from `L50` instead of `SL50`, did not hold the selectivity width fixed when perturbing SL50, omitted the factor of 2 on the covariance terms, and always used the GTG model even when `modtype="absel"`. The standard error of SPR now agrees with Monte Carlo draws from the estimated covariance matrix (previously about 8% too high for the example data), and the calculation is about three times faster
- Confidence intervals in `plotEsts()` and the Shiny app are now calculated on the log scale for F/M and the logit scale for SPR, instead of symmetric intervals truncated at 0 and 1
- `LBSPRfit()` now checks the optimizer's convergence code. A fit that did not converge gives a warning and `fitLog` code 5, which `plotSize()` and the Shiny app report. Code 1 (Hessian not positive definite) was labelled as "did not converge" in `plotSize()` and the Shiny app and is now labelled correctly. The `fitLog` codes are now documented in `LBSPRfit()` and `LB_obj` (#18)
- `new("LB_lengths", file=...)` now accepts a data frame, for example the output of `read.csv()`. Previously a data frame silently gave an empty object, and a matrix gave an error in R 4.2 or later. Year names from data frames and matrices are converted to numeric years in the same way as for files (#14, #15)
- Length data files with non-numeric values now give an error that suggests checking `header` and, for files with a semicolon separator and decimal comma, adding `sep=";", dec=","`. Previously the error only asked about the header
- `LB_lengths`, `LBSPRfit()`, `plotEsts()`, `plotMat()` and `plotSize()` no longer change the global `warn` option (they previously set it to 1)
- `plotSize()`, `plotMat()`, `plotSim()` and `plotCurves()` use `linewidth` instead of the deprecated `size` for lines. Requires ggplot2 3.4.0 or later

## Minor Changes
- Class checks use `inherits()`, `is.numeric()` and `is.character()` instead of comparing `class()` to a string, which fails for objects with more than one class
- Corrected the description of the `maxFM` control option. It sets the range of the yield and SPR curves and does not limit the estimates of F/M
- Added a testthat test suite

# LBSPR 0.1.9

## Minor Changes
- add check if `fDisc` is missing when minimum legal length is used

# LBSPR 0.1.8

## Bug Fixes
- fix plotting for the minimum legal length in LBSPRsim

# LBSPR 0.1.7

## Minor Changes
- LBSPR Shiny App: Made colors the same on both maturity plots
- fix minor issue with table showing metadata for loaded dataset
- fix minor UI error in Examine Results tab before data is loaded and model has been fit

# LBSPR 0.1.6 

## Bug Fixes
- fixed minor bugs in Shiny app
- fix issue with `plotSize` introduced with latest version of `ggplot2`
- fix typo in vignette causing a warning on CRAN

# LBSPR 0.1.5
Minor patch to comply with new R standard of `class(matrix(1:4,2,2))` = `matrix` and `array`

# LBSPR 0.1.4

## Minor Changes
- Reduce font size for warnings of high F/M etc in `plotSize`, add
argument to control font size, and set `inc.text=FALSE` as default.

# LBSPR 0.1.3 
## Minor Changes
- fix bug in Shiny app reading in data
- modify SPR circle plot used in the Shiny app.

## Bug Fixes

- fix issue in cpp code that was being flagged by CRAN checks
- fix missing variable M-at-length in LBSPRfit function (thanks to Yves Reecht for picking this up)

# LBSPR 0.1.2
## Minor Changes
- add option to specify scales for axes in plotSize
- modify plotTarg function and add features


# LBSPR 0.1.1

## Minor Changes
- 'absel' fitting routine has been coded in cpp with major improvement in speed
- Shiny applications have now been added to the package. Launch the applications using the `Shiny` function: e.g., `Shiny("LBSPR")` or `Shiny("Sim")`
- the relative spawning stock biomass (SSB) is now calculated and reported in the simulation model
- modified the plotSim function so that it now produces several plots including SSB/SSB0 to yield and spr plot 
- split functions in functions.r into separate r files
- updated the vignette

## Bug Fixes
- added packages required by the Shiny applications as dependencies
- fixed minor bug in standard error calculation
- fixed bug in plotEsts when F/M estimates are high

# LBSPR 0.1.0 
The LBSPR package has now been released on CRAN!

See http://adrianhordyk.github.io/LBSPR for information and examples that describe the package.

