# Test fixtures

`mplus_imitation.rds` holds five objects with the same structure as
`MplusAutomation::readModels()` returns (class `mplus.model`;
`$summaries`, `$parameters$unstandardized`, `$parameters$probability.scale`,
`$class_counts$modelEstimated`). They were built from the text of Mplus
output files, not by MplusAutomation itself, because MplusAutomation could
not be installed where the package was developed:

* `ex5_1`  - Mplus User's Guide example 5.1 (CFA, continuous, ML)
* `ex5_16` - User's Guide example 5.16 (two-group CFA, categorical, WLSMV)
* `lca2`, `lca3`, `lca4` - 2-, 3- and 4-class LCA examples shipped with
  MplusAutomation (`examples/lca_cfa_example/templateExample`)

Real `readModels()` objects should replace or supplement these: run
`data-raw/make_mplus_fixtures.R` on a machine with Mplus output files and
MplusAutomation installed. Tests in `test-mplus-real.R` use those files when
present and skip otherwise.

## Real fixtures

`mplus_real.rds` and `mplus_real_mc.rds` were made with
`data-raw/make_mplus_fixtures.R` and MplusAutomation from the Mplus User's
Guide output files (regular: 3.16, 5.1, 5.2, 5.11, 5.12, 5.14, 5.16, 5.17,
7.4, 7.6, 7.9, 9.1a; Monte Carlo: 12.1, 12.2, 12.4). `test-mplus-real.R` uses them.

`mplusautomation_examples.rds` holds two `readModels()` objects from the
examples in the MplusAutomation guide, read on the maintainer's computer:
`cfares` (one-factor CFA of `iris`, `cfa_example.out`; a negative residual
variance with Mplus's THETA warning) and `cfares2` (`cont4.out`, a two-group
MIMIC model with a group-specific intercept). `test-mplus-real.R` uses them.

`mplusautomation_examples_std.rds` holds the same two examples rerun:
`cfares2` (`cont4.out`) with `OUTPUT: STANDARDIZED` (STDYX, STDY and STD
solutions) and `cfares` (`cfa_example.out`) with `OUTPUT: CINTERVAL`.

`mplusautomation_examples_std2.rds`: `cfares` is `cfa_example` rerun with
`OUTPUT: CINTERVAL, STD;` (STD solution and its intervals only), and
`cfa_out` is the same model run from the R console with `mplusModeler()`,
an `mplusObject` whose `$results` holds the `readModels()` output and whose
`$rdata` is `iris`.
