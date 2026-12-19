# semtabler 0.1.0

First release. A new implementation inspired by the archived 'semTable'
package (Johnson & Kite); no code is reused from it.

## Parameter tables: `semtable()`

* Side-by-side tables for one or more lavaan or Mplus models, with the groups
  of multi-group models (and the classes of mixture models) as column
  blocks. lavaan and Mplus models can appear in the same table.
* Parameters grouped by type, with loadings nested under their factors. 
  Exportable item info includes: loadings, regressions, thresholds,
  item-response probabilities, means, intercepts, latent variances and
  covariances, variances and covariances of exogenous observed variables,
  residual variances and covariances, indirect effects and other defined
  parameters. R-squared is shown on request (`rsquare = TRUE`).
* Exogenous observed variables are labeled "Means", "Variances" and "Covariances"
  sections; with lavaan's `fixed.x = TRUE` their sample statistics are left
  out, as in lavaan's `summary()`.
* Indirect effects: lavaan defined parameters (`:=`) that multiply labeled
  regression paths along a chain get their own section, with each path
  written out (X -> M -> Y) and a confidence interval (percentile bootstrap
  for `se = "bootstrap"`, `boot_ci` for another type; delta method
  otherwise). Mplus `MODEL INDIRECT` output fills the same section with the
  intervals Mplus printed.
* Handles standardized solutions (`standardized = "std.all"`, `"std.lv"`,
  `"std.nox"`), for lavaan and Mplus (STDYX, STD, STDY).
* Model fit reported in block below the parameters, with indices selected to 
  fit the model(`fit = "auto"`); scaled and robust statistics are used automatically.
* Table notes automatically written for the model: the estimator, with standard errors
  named when they differ from its default (robust, Huber-White,
  cluster-robust, bootstrap with the number of draws); significance stars
  only when a star appears; saturated models (df = 0); and the models' estimation 
  warnings (`include_warnings = TRUE`).
* An `efaList` from `lavaan::efa(nfactors = 1:3)` is shown as one model per
  factor count ("1 factor", "2 factors", ...). EFA blocks and ESEM in
  `sem()` work like any other model.
* `sem_params()` and `sem_fit_measures()` return the tidy parameter and fit
  tables behind `semtable()`.

## Fit comparisons: `compare_fit()`

* Fit-comparison tables with chi-square difference tests from
  `lavaan::lavTestLRT()` (scaled where the models are) and changes in CFI and
  RMSEA, for example for measurement invariance testing.
* Mplus difference tests: ML, Satorra-Bentler scaled (MLR, MLM) from the
  scaling correction factors, and DIFFTEST (WLSMV). Class-enumeration tables
  for mixture models (LL, AIC, BIC, aBIC, entropy, VLMR, LMR, BLRT, smallest
  class).
* Difference tests are skipped, with a note, when they would be invalid. 
  For instance, models with different observed variables, models fitted to 
  different data, models mixing scaled and unscaled statistics, and models 
  fitted with `test = "none"`.
* The note names the difference-test method readably, e.g.
  "(Satorra 2000)", and lavaan warnings appear and reference the model.

## Mplus via MplusAutomation

* `mplus.model` and `mplus.model.list` objects from
  `MplusAutomation::readModels()`, and `mplusObject` results from
  `mplusModeler()`, are accepted wherever lavaan models are. MplusAutomation
  is not a dependency.
* CFA and SEM (single and multi-group), categorical indicators (WLSMV), and
  mixture and latent class models.
* Mplus confidence intervals (`OUTPUT: CINTERVAL`, also bootstrap) are used
  when present; values Mplus prints as 999 are left blank; R-squared rows use
  the full variable names.
* Mplus warnings and errors go in the table note, shortened to their first
  sentence and the variable or parameter named in the warning.
* Tested against real `readModels()` output from the Mplus User's Guide and
  the MplusAutomation guide; vignette `vignette("mplus")`.

## Monte Carlo studies

* `sim_semtable()` summarizes Mplus Monte Carlo output: population value,
  average estimate, relative bias, SD, average SE, SE/SD, MSE, 95% coverage
  and proportion significant, with mean fit and completed replications per
  condition. Presently offers layouts: conditions as rows (`"models"`), 
  models as rows (`"conditions"`), and one statistic on a c
  onditions-by-models grid (`"grid"`).
* Improper solutions from TECH9 are counted per model and condition, and
  `exclude_improper = TRUE` recomputes every statistic without them from the
  saved results files.
* Population values: `population = "auto"` reads the `MODEL POPULATION`
  command of the generating input (such as `gen.inp`) in each condition's
  folder and recomputes bias, MSE and coverage; values Mplus filled in with
  default starting values are marked with a dagger and explained in the
  table note.
* `sim_conditions()` reads design factors from condition folder names
  (`r80_s00_n1000_low_aligned`); `sim_semtable()` can label, sort, and group
  conditions by them (`condition_factors`, `sort_by`, `group_by`).
* `sim_params()`, `sim_problems()` and `sim_long()` return the tidy
  per-parameter results, the TECH9 classification and a long tibble for
  plotting.

## Output

* HTML, LaTeX (booktabs; `longtable` for long tables), Markdown, plain text,
  Word (flextable and officer) and CSV, with `as_html()`, `as_latex()`,
  `as_markdown()` and `save_semtable()`; tables print themselves in
  R Markdown and Quarto documents.
* Wide tables are set in a smaller font, turned to a landscape page, or
  split into parts by column block (`split_semtable()`) to fit the page in
  LaTeX and Word.

## Compatibility

* Reads lavaan objects only through its exported functions. Tested with
  lavaan 0.6 and 0.7 (including the development version), on macOS, Windows
  and Linux.
