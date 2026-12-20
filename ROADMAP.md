# semtabler roadmap

Status key: `[ ]` to do · `[~]` in progress · `[x]` done.
Priority: **P1** next release, **P2** soon after, **P3** when there is demand.

## Verification gaps (P1)

- [x] **Run the test suite against lavaan 0.7.x.** Development and checks so
  far used lavaan 0.6-17. The GitHub Actions workflow already has a job that
  installs `yrosseel/lavaan`; push the repo and confirm it passes.
  - [x] Confirm `parameterEstimates()` and `standardizedSolution()` column
        names are unchanged in 0.7.
  - [x] Confirm fit-index lookup with the renamed `gfi_lisrel` /
        `agfi_lisrel` and underscored names.
  - [x] Confirm `lavTestLRT()` output columns (`Chisq diff`, `Df diff`,
        `Pr(>Chisq)`) and the new `check_nested` warnings in 0.7-4.
  - Passed on GitHub Actions against the development version of lavaan
    (December 2026).
- [x] Re-run the macOS check once GitHub has a free Apple Silicon runner.
- [x] **Render `inst/examples/semtabler-quarto.qmd` with Quarto** to HTML,
      PDF and Word. All three render correctly (December 2026).
  - [x] Check that `data-quarto-disable-processing="true"` keeps Quarto from
        restyling the HTML table.
  - [x] Check `tbl-cap` / `@tbl-` cross-references with the LaTeX output.
- [x] **Test the MplusAutomation adapter on real `readModels()` output**
      (see "MplusAutomation" below).
- [x] Applied check: fit every model in the lavaan book (book.lavaan.org) and
      run `semtable()` and `compare_fit()` on each, in every output format;
      record what breaks.
      Run December 17, 2026 on lavaan 0.7-4 (lavaan_book_check.R; chapters
      2, 7, 8, 10, 11, 12, 14, 15; 158 table calls). Every table built
      rendered in all six formats. Checked by eye and printing well: EFA and
      ESEM (15.2-15.9), defined parameters (2.4), order constraints (2.5.3),
      correlation structures (12.4-12.5.9), PML (14.7), Theta (14.5.2),
      alignment (15.9.5), growth (10.2.1), RI-CLPM (2.8.4). Multilevel
      (2.7.2, 10.7) stops as intended; `compare_fit()` runs on 2.7.2.
      lavaan's equivalence, different-data and equal-df warnings are correct
      and name the models.
- [x] **Fixes from the lavaan-book check (P1).** Done in 0.1.0,
      December 19, 2026. Re-run of lavaan_book_check.R on lavaan 0.7-4
      passed: every table call is ok; what remains is correct lavaan
      warnings (equivalent models, not nested, equal df, robust fit measures
      unavailable with restricted thresholds) and the expected multilevel
      message.
  - [x] 14.6.1: `semtable()` with `se = "none"`, `test = "none"`: blank SEs,
        no fit block, and a note.
  - [x] 14.6.1: `compare_fit()` with `test = "none"`: rows without fit
        statistics, a note, and no difference test.
  - [x] 10.2.1: R-squared requested from lavaan only when shown.
  - [x] 15.7: an `efaList` is expanded into one model per factor count.
  - [x] Different data (7.9, 12.1.6, 12.3.5, 12.4): difference test skipped
        with a note.
  - [x] Scaled and unscaled models mixed (10.3.3, 14.5.3): a table note
        instead of a console warning.
  - [x] `compare_fit()` note names the method readably, e.g.
        "(Satorra 2000)".
  - [x] Check script fixed (2.7.3, 2.8.4 long, 7.4 DWLS, 8.5.12) and re-run.

## Model types not yet supported

### Multilevel models (P2)

- [ ] lavaan: `cluster =` models with `level:` blocks. `sem_params()`
      currently stops with "Multilevel models are not yet supported".
  - [ ] Treat within/between levels as column blocks (like groups), or as
        row sections; decide on layout.
  - [ ] Fit block: `srmr_within`, `srmr_between`.
  - [ ] Multi-group + multilevel (group x level blocks).
- [ ] Mplus: `TYPE = TWOLEVEL` (`BetweenWithin` column in
      `readModels()` output). Same layout decision as lavaan.

### `lavaan.mi` (multiply imputed data) (P2)

- [ ] Accept `lavaan.mi` objects from the lavaan.mi package.
  - [ ] Pooled estimates via `lavaan.mi::parameterEstimates.mi()` (or
        `summary()`), pooled fit via `fitMeasures()` methods.
  - [ ] Pooled difference tests (`lavTestLRT.mi()`, D2/D3) in
        `compare_fit()`.
  - [ ] Note in the table which pooling rule was used.

### psychonetrics latent variable models (P2)

- [ ] Accept `psychonetrics::lvm()` models in `semtable()` and
      `compare_fit()`; they currently stop as an unknown model type.
  - [ ] Read estimates, SEs and p-values from the fitted model
        (psychonetrics' `parameters()` table, from memory: check its
        columns on a real object) and map its matrices (lambda, beta,
        sigma_zeta, sigma_epsilon, nu) to semtabler's parameter types.
  - [ ] Fit block from psychonetrics' fit measures (`fit()`), and
        multi-group models as column blocks.
  - [ ] Difference tests for nested lvm models (psychonetrics'
        `compare()`), and a note when a model was not run with
        `runmodel()`.

### blavaan (Bayesian SEM) (P3)

- [ ] Accept `blavaan` objects.
  - [ ] Posterior mean/median, posterior SD, and credible intervals
        instead of est/SE/p; no significance stars by default.
  - [ ] Fit block: PPP, DIC/WAIC/LOOIC, BRMSEA/BCFI if requested.
  - [ ] `compare_fit()` with `blavCompare()` (LOO/WAIC differences, Bayes
        factor).
- [ ] Mplus `ESTIMATOR = BAYES` output (posterior SD, one-tailed p, credible
      intervals) in the same way.

### Exploratory factor analysis (P3)

- [ ] EFA results come from several R packages, not only lavaan, so they
      need a more flexible adapter than the lavaan and Mplus readers.
  - [ ] Sources to read: lavaan `efa()` and `efa()` blocks in `sem()`,
        `psych::fa()`, `stats::factanal()`, and Mplus `TYPE = EFA`.
  - [ ] A common intermediate form: rotated loadings, factor correlations,
        communalities and uniquenesses, the rotation, and fit.
  - [ ] Table layout: items as rows, factors as columns; options to blank
        small loadings and sort items by factor; models with different
        numbers of factors side by side.

### Other

- [ ] Groups as row blocks instead of column blocks, for models with many
      groups (P3).
- [ ] Optional markers for parameters held equal across groups (P3).
- [ ] `gt` and `tinytable` adapters (`as_gt()`, `as_tinytable()`) once they
      can be installed and tested (P3).
- [x] Indirect effects (`:=` in lavaan, `MODEL INDIRECT` in Mplus) as their
      own section with bootstrap CIs (P2).
  - [x] lavaan: own section, paths written out, percentile bootstrap CIs
        (0.1.0).
  - [x] Mplus `MODEL INDIRECT`: specific effects with the CIs Mplus
        printed; tested on UG ex3.16, ex5.12 (0.1.0).
- [ ] Defined parameters (lavaan `:=`) that are not indirect effects (totals,
      differences, ratios): where they go, row labels, which CI (P2).
- [ ] Explore when to print -0.00 (estimates too? true minus sign?
      dependence on `digits`) (P3).
- [x] Name standard errors that differ from the estimator's default in the
      estimator note. Done in 0.1.0: lavaan `se =` robust (sandwich),
      Huber-White, and bootstrap with the number of draws; Mplus `BOOTSTRAP`.
- [x] Note saturated models (df = 0) when fit statistics are shown, in
      `semtable()` and `compare_fit()`; the fit block stays. Done in
      0.1.0.
- [x] Name the models in lavaan's difference-test warnings. Done in
      0.1.0: `compare_fit()` passes the names to `lavTestLRT()` as
      `model.names` (older lavaan) or `model_names` (newer, e.g. 0.7-4),
      with a fallback when neither exists. Checks pass on all six GitHub
      Actions jobs: macOS, Windows, and Linux (December 2026).
- [x] Leave R-squared out of `semtable()` by default. Done in 0.1.0:
      turn it on with `rsquare = TRUE` or by naming `"rsquare"` in
      `params`; `params = "all"` still includes it. It appears last, before
      the fit block.
- [ ] Equivalent models in `compare_fit()` (P3): when lavaan reports two
      models as equivalent (same moment structures), drop the meaningless
      difference test for that pair and say so in the table note instead of
      a console warning. Seen in the lavaan-book check: 2.8.4 long, 7.7.7,
      7.11.4.

## Monte Carlo simulation tables (P1)

- [x] `sim_semtable()`: conditions as row blocks, models as column blocks.
- [x] `sim_params()`: population, average, bias, relative bias, SD, average
      SE, SE/SD, MSE, coverage, % significant.
- [ ] **Review the default statistics** (currently population, average,
      relative bias, SD, SE avg., SE/SD, MSE, 95% coverage, % sig.). Decide
      which belong in the default, whether relative bias should print as a
      percentage, and whether to flag cells outside common thresholds
      (e.g. |rel. bias| > .10, coverage outside .925-.975). *Owner: Drew.*
- [x] Other layouts: models as rows / conditions as columns; one statistic
      per table with a conditions x models grid; long-format output for
      plotting. Done in 0.1.0: `layout = "conditions"`, `layout = "grid"`,
      `sim_long()`.
- [x] Wide tables: nine statistics x four models is 37 columns. Add
      automatic landscape/splitting for LaTeX and Word, or a default that
      fits a portrait page. Done in 0.1.0: automatic landscape, then
      splitting by model, in LaTeX and Word; `split_semtable()`.
- [x] Report improper solutions per model and condition (e.g. replications
      with a non-positive-definite PSI matrix, from the TECH9 messages), and
      optionally summaries that exclude them.
- [x] Parse condition factors from folder names (e.g. `r80_s00_n1000_low_aligned`
      -> r, s, n, loading, keying) so conditions can be sorted and grouped.
      Done in 0.1.0: `sim_conditions()`; `sim_semtable(condition_factors = TRUE)`
      uses the factors as labels.
- [x] Sort and group conditions by their factors (`sort_by`, `group_by`
      headings).
      Done in 0.1.0: `sort_by`, `group_by`, `word_factors`; group headings in
      all three layouts.
- [ ] Monte Carlo output with groups, mixtures (UG 12.3) and TWOLEVEL.
- [x] Population definitions: take population values from the true generating
      values (the `*` values in the analysis MODEL, the generating model such
      as `gen.inp`, or values given by hand) instead of the starting values
      Mplus prints. Fixes intercepts printed as 0.015 or -0.041 with relative
      biases near -1 that aren't real, and the 3-decimal rounding that shifts
      recomputed coverage and MSE by up to .007.
      Done in 0.1.0: values Mplus filled in are marked with a dagger and
      explained in the note; `pop_defined` column.
- [x] Supply population values: a `population =` argument read from
      `MODEL POPULATION` in the generating input (such as `gen.inp`), with
      bias, MSE and coverage recomputed from the `.res` files.
      Done in 0.1.0: `population = "auto"` finds the input with
      `MODEL POPULATION` in each condition's folder, so each condition gets
      its own values; a file name is looked up in each folder, and a full
      path, function or nested list also work. Values are matched by name;
      unmatched rows keep the Mplus value (dagger for Mplus defaults). New
      `pop_source` column; the note names the source and any condition with
      no generating input. Live check on one_s60_n1000_high_balanced and
      low_balanced passed (December 2026): m4 g loadings Pop. 0.324 and
      0.257, relative bias near 0, coverage .93-.96.
      Not supported, by decision: population values typed by hand.
- [ ] **Population name map (P2).** Factors that the analysis model names
      differently from the generating model get no population match, so
      their loadings, covariances and factor variances keep the Mplus value.
  - [ ] Where it bites now: m1 and m2 call the trait factors t1/t2 and m5
        calls them pos/neg, while gen.inp calls the trait factor g. m1 and
        m2 starting values equal the g population values, so their rows are
        right by luck; m5's are not.
  - [ ] Proposed argument: `population_map`, per model, renaming analysis
        factors to generating factors before matching, e.g.
        `population_map = list(m1 = c(T1 = "G", T2 = "G"),
        m2 = c(T1 = "G", T2 = "G"), m5 = c(POS = "G", NEG = "-G"))`. Each
        mapped factor's loading on an indicator takes the generating
        factor's loading on that indicator.
  - [ ] Sign flips: a leading `-` (`"-G"`) reverses the sign of the mapped
        loadings, for m5's neg factor, whose loadings are positive where g's
        are negative. Covariances with a flipped factor change sign too.
  - [ ] Decide what covariances between two factors mapped to the same
        generating factor get (t1 WITH t2, pos WITH neg): a correlation of 1
        (or -1 with a flip), or no match with the dagger.
  - [ ] Accept the same forms as `population =` (a function of condition and
        model, or a nested list), and say in the note which factors were
        mapped.
- [x] Tested against real `readModels()` Monte Carlo output (UG 12.1, 12.2;
      12.4 is TWOLEVEL and correctly refused).
- [x] Add two Balanced Scales conditions as a local (not committed) check:
      checked on one_s60_n1000_high_balanced and one_s60_n1000_low_balanced
      (cmb_sim_keyed_highquality), using model objects built from the
      `.out` text.
      Confirmed with live `readModels()` output (December 2026).
- [x] Repeat that check with live `MplusAutomation::readModels()` output on
      the maintainer's computer (`readModels(..., recursive = TRUE)` on the two
      condition folders, then `sim_semtable()` with and without
      `exclude_improper = TRUE`).
      Passed: improper 919/505 (high) and 922/483 (low); `exclude_improper`
      used 81/495 and 78/517 replications.

## MplusAutomation (P1)

- [x] Accept `mplus.model` and `mplus.model.list` objects from
      `MplusAutomation::readModels()` in `semtable()` and `compare_fit()`.
- [x] CFA/SEM, single and multi-group.
- [x] Categorical indicators (WLSMV): thresholds; `DIFFTEST` results in
      `compare_fit()`.
- [x] Mixture / LCA: classes as column blocks, item-response probabilities,
      class proportions, class-enumeration table (LL, AIC, BIC, aBIC,
      entropy, VLMR/LMR/BLRT, smallest class).
- [x] MLR/MLM scaled difference tests from Mplus scaling-correction factors.
- [x] Tested against real `readModels()` output of User's Guide examples
      5.1, 5.2, 5.11, 5.14, 5.16, 5.17, 7.4, 7.6, 7.9 and 9.1a
      (`fixtures/mplus_real.rds`). The MLR/MLM scaled difference is checked
      against lavaan.
- [ ] Add real output from the maintainer's own (non-simulation) models.
  - [x] MplusAutomation guide examples added as real-output tests:
        `cfa_example` (one-factor CFA, negative residual variance) and `cont4`
        (two-group MIMIC model).
- [x] **Standardized Mplus solutions (P1).** `standardized =` should give the
      Mplus standardized solution the way it does for lavaan (STDYX for
      `std.all`, STDY for `std.nox`, STD for `std.lv`). Test on real
      `readModels()` output run with `OUTPUT: STANDARDIZED`, single- and
      multi-group, checking SEs, p-values and R-squared against Mplus.
      Done in 0.1.0: STDYX/STDY/STD tested on cont4 (two groups) and STD on
      cfa_example; Mplus CIs (CINTERVAL) used; 999 values left blank; full
      names in R-squared rows.
- [x] **Mplus warnings in the table note (P1).** Carry `readModels()` warnings
      such as "THE RESIDUAL COVARIANCE MATRIX (THETA) IS NOT POSITIVE
      DEFINITE" into the note; skip input-instruction notices (shortened
      variable names, MEANSTRUCTURE default).
      Done in 0.1.0: `include_warnings = TRUE` in `semtable()` and
      `compare_fit()`; lavaan non-convergence and negative variances noted
      too.
- [x] **Models run from the R console (P1).** Accept `mplusObject` results
      from `mplusModeler()` (class `mplusObject`, `list`), not only
      `readModels()` output read from saved `.out` files; the fitted results
      are expected in `$results`. Needed in `semtable()`, `compare_fit()` and
      `sim_semtable()`. Done in 0.1.0: checked on a real `mplusObject`.
- [x] Label observed-variable variances in mixtures ("Variances") apart
      from residual variances.
      Done in 0.1.0: exogenous observed variables get Means, Variances
      and Covariances sections (types `variances`, `covariances`) in lavaan
      and Mplus; `fixed.x = TRUE` sample statistics left out.
- [ ] Mplus R-squared for categorical outcomes (extra residual-variance
      column).
- [ ] Mixture models with covariates or `KNOWNCLASS` (class x group blocks).
- [ ] Multilevel (`TWOLEVEL`) and Bayesian output (see above).
