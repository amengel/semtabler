# semtabler

[![R-CMD-check](https://github.com/amengel/semtabler/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/amengel/semtabler/actions/workflows/R-CMD-check.yaml)

Publication-ready tables for structural equation models fitted with
[lavaan](https://lavaan.ugent.be), or estimated in Mplus and read with
[MplusAutomation](https://github.com/michaelhallquist/MplusAutomation).

semtabler puts several models, and the groups of multi-group models, side by
side. A second function builds fit-comparison tables with (scaled) chi-square difference
tests, for example for measurement invariance testing. Tables render to **HTML,
LaTeX, Markdown and Word**, and print themselves in **R Markdown and Quarto**.

I was inspired by the functionality in the archived
[semTable](https://github.com/pauljohn32/semTable) package by Paul E. Johnson
and Benjamin Kite. But semtabler is a full, new implementation, building out original code.

## Installation

```r
# install.packages("remotes")
remotes::install_github("amengel/semtabler")
```

Word output uses the suggested packages 'flextable' and 'officer' (or falls
back to Pandoc).

## Example

```r
library(lavaan)
library(semtabler)

HS <- "visual  =~ x1 + x2 + x3
       textual =~ x4 + x5 + x6
       speed   =~ x7 + x8 + x9"

configural <- cfa(HS, data = HolzingerSwineford1939, group = "school")
metric <- cfa(HS, data = HolzingerSwineford1939, group = "school",
              group.equal = "loadings")
scalar <- cfa(HS, data = HolzingerSwineford1939, group = "school",
              group.equal = c("loadings", "intercepts"))

# Parameters
tab <- semtable(Configural = configural, Metric = metric,
                params = c("loadings", "latent_covariances"))
tab

# Fit comparison with difference tests
compare_fit(Configural = configural, Metric = metric, Scalar = scalar)

# Files: the extension picks the format
save_semtable(tab, "table1.html")
save_semtable(tab, "table1.tex")
save_semtable(tab, "table1.md")
save_semtable(tab, "table1.docx")
```

## Mplus models

semtabler can read output with `MplusAutomation::readModels()` and pass results the
same way. A model run from the R console with `mplusModeler(..., run = 1L)`
also works by passing the returned `mplusObject`. MplusAutomation is only needed
to read the files. semtabler does not depend on it.

```r
library(MplusAutomation)

cfa_mg <- readModels("ex5.16.out")                    # one model
semtable(cfa_mg, params = c("loadings", "thresholds"))

lca <- readModels("lca_runs/")                         # a folder of models
compare_fit(lca)                                       # class-enumeration table
semtable(lca[["lca3.out"]], params = "probabilities")  # one solution
```

Column blocks show groups and latent classes. Mixture tables show
model-estimated class sizes and proportions; the class-enumeration table
reports log-likelihood, parameters, AIC, BIC, adjusted BIC, entropy, the
smallest class, and VLMR/LMR/bootstrap LRT p values. Nested Mplus models get
difference tests: plain for ML, Satorra-Bentler scaled for MLR/MLM (from the
scaling correction factors Mplus prints), and Mplus `DIFFTEST` results for
WLSMV. lavaan and Mplus models can share one table. See
`vignette("mplus", package = "semtabler")` for worked examples.

## Monte Carlo simulations

`sim_semtable()` summarizes Mplus Monte Carlo output. It counts improper
solutions (from Mplus `TECH9`) per model and condition and can
recompute everything without them from the saved results files using `exclude_improper = TRUE`.

```r
sims <- MplusAutomation::readModels("sims", recursive = TRUE)  # folder per condition
sim_semtable(sims, params = c("loadings", "latent_covariances"),
          stats = c("population", "average", "rel_bias", "coverage", "power"))
sim_semtable(sims, layout = "conditions")                   # models as rows
sim_semtable(sims, layout = "grid", stats = "rel_bias")     # one statistic per table
sim_long(sims)                                           # tibble for ggplot2
sim_semtable(sims, condition_factors = TRUE)            # r80_n1000_low -> "r = .80, n = 1000, low"
```

## What it supports

| | |
|---|---|
| Models | lavaan `cfa()`, `sem()`, `lavaan()`; Mplus via `MplusAutomation::readModels()` or `mplusModeler()`|
| Groups | multi-group models as column blocks; `groups =` to subset |
| Mixtures (Mplus) | classes as column blocks; item-response probabilities; class-enumeration table |
| Simulations (Mplus) | Monte Carlo summaries: bias, SE accuracy, coverage, power, mean fit |
| Categorical data | thresholds; WLSMV/ULSMV with scaled chi-square and robust CFI/TLI/RMSEA |
| Robust ML | MLR, MLM, etc.: scaled/robust fit chosen automatically |
| Estimates | unstandardized, `std.all`, `std.lv`, `std.nox` (with SEs); est, SE, z, p, CI |
| Warnings | estimation warnings in the table note (Mplus warnings and errors; lavaan non-convergence and negative variances); `include_warnings = FALSE` turns them off |
| Mediation | indirect effects (lavaan `:=` products of paths, Mplus `MODEL INDIRECT`) as their own section, paths written out, bootstrap CIs |
| Output | console, HTML, LaTeX (booktabs, longtable), Markdown, Word, CSV |
| Documents | R Markdown and Quarto (HTML, PDF, Word) render tables automatically |

Not yet supported: multilevel models, `lavaan.mi` and `blavaan` objects, and
Mplus Bayesian or TWOLEVEL output. See [ROADMAP.md](ROADMAP.md).

## Design notes

* lavaan objects use lavaan's exported functions
  (`parameterEstimates()`, `standardizedSolution()`, `fitMeasures()`,
  `lavInspect()`, `lavNames()`, `lavTestLRT()`), to maintain flexibility.
* Fit-index names are matched with dots or underscores.
* `sem_params()` and `sem_fit_measures()` offer direct access to the tidy data behind the
  tables.
