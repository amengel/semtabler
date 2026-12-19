# Build real MplusAutomation fixtures for semtabler's tests.
#
# Run on a computer with R, MplusAutomation and Mplus output files. It only
# reads existing .out files with MplusAutomation::readModels(); it does not
# run Mplus and does not change any files it reads.
#
# Usage (Terminal, from any folder):
#   Rscript make_mplus_fixtures.R <usersguide-outputs> [<own-outputs>] [<simulation-folder>]
#
# Example:
#   Rscript make_mplus_fixtures.R \
#     "/Applications/Mplus/Examples/usersguide/outputs" \
#     "/path/to/regular/mplus/outputs" \
#     "/path/to/simulation/folder"
#
# Writes two files to the current folder:
#   mplus_real.rds        regular (non-simulation) models
#   mplus_real_mc.rds     Monte Carlo models (User's Guide ch. 12 plus up to
#                         two conditions from the simulation folder)
# Send both back (or copy them to tests/testthat/fixtures/ in the package).

if (!requireNamespace("MplusAutomation", quietly = TRUE)) {
  stop("Install MplusAutomation first: install.packages('MplusAutomation')")
}
library(MplusAutomation)

args <- commandArgs(trailingOnly = TRUE)
ug_dir  <- if (length(args) >= 1 && nzchar(args[1])) args[1] else "/Applications/Mplus/Examples/usersguide/outputs"
own_dir <- if (length(args) >= 2 && nzchar(args[2])) args[2] else NULL
sim_dir <- if (length(args) >= 3 && nzchar(args[3])) args[3] else NULL

what <- c("summaries", "parameters", "class_counts", "errors", "warnings", "input", "tech9",
          "indirect")
read_one <- function(p) {
  tryCatch(readModels(p, what = what, quiet = TRUE),
           error = function(e) {
             # older MplusAutomation versions may not know every section name
             tryCatch(readModels(p, what = setdiff(what, "indirect"), quiet = TRUE),
                      error = function(e2) {
                        message("Skipped ", p, ": ", conditionMessage(e2)); NULL
                      })
           })
}

## Regular models: User's Guide examples for each supported model type
ug_regular <- c(
  "ex5.1.out",   # CFA, continuous, ML
  "ex5.2.out",   # CFA, categorical, WLSMV
  "ex5.11.out",  # SEM, continuous
  "ex5.14.out",  # multiple-group CFA with covariates
  "ex5.16.out",  # multiple-group CFA, categorical
  "ex5.17.out",  # multiple-group CFA, categorical (theta)
  "ex7.4.out",   # LCA, binary indicators
  "ex7.6.out",   # LCA, categorical indicators
  "ex7.9.out",   # LCA with continuous indicators
  "ex9.1a.out",  # two-level (checks the 'not yet supported' message)
  "ex3.16.out",  # path analysis, MODEL INDIRECT, bootstrap CIs
  "ex5.12.out"   # SEM, MODEL INDIRECT between factors
)
paths <- file.path(ug_dir, ug_regular)
paths <- paths[file.exists(paths)]
if (!is.null(own_dir)) {
  paths <- c(paths, list.files(own_dir, pattern = "\\.out$", full.names = TRUE))
}
regular <- lapply(paths, read_one)
names(regular) <- sub("\\.out$", "", basename(paths))
regular <- Filter(Negate(is.null), regular)
saveRDS(regular, "mplus_real.rds", version = 2)
message("Saved ", length(regular), " regular models to ", normalizePath("mplus_real.rds"))

## Monte Carlo models
ug_mc <- file.path(ug_dir, c("ex12.1.out", "ex12.2.out", "ex12.4.out"))
ug_mc <- ug_mc[file.exists(ug_mc)]
mc <- list()
if (length(ug_mc)) {
  mc$usersguide <- setNames(lapply(ug_mc, read_one), sub("\\.out$", "", basename(ug_mc)))
}
if (!is.null(sim_dir)) {
  # Two conditions only, preferring ones already available offline.
  conds <- list.dirs(sim_dir, recursive = FALSE)
  readable <- Filter(function(d) {
    f <- list.files(d, pattern = "\\.out$", full.names = TRUE)
    length(f) && isTRUE(tryCatch(length(readLines(f[1], n = 1)) == 1, error = function(e) FALSE))
  }, conds)
  for (d in head(readable, 2)) {
    f <- list.files(d, pattern = "^m[0-9]+\\.out$", full.names = TRUE)
    mc[[basename(d)]] <- setNames(lapply(f, read_one), sub("\\.out$", "", basename(f)))
  }
}
saveRDS(mc, "mplus_real_mc.rds", version = 2)
message("Saved ", sum(lengths(mc)), " Monte Carlo models to ", normalizePath("mplus_real_mc.rds"))
