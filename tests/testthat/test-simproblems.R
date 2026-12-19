# Synthetic Monte Carlo study: one factor, three loadings (one fixed) and a
# latent variance; 40 replications, some with improper solutions. Written to
# temporary .out/.res files laid out as Mplus writes them.
make_mc_study <- function(dir) {
  set.seed(1693)
  nrep <- 40
  pop <- c(0.8, 0.6, 1.0)                        # F BY Y2, F BY Y3, Var(F)
  est <- sapply(pop, function(p) p + stats::rnorm(nrep, sd = 0.05))
  se <- matrix(0.05 + stats::runif(nrep * 3, -0.005, 0.005), nrep)
  bad <- c(3, 11, 25)                            # improper replications
  est[bad, 3] <- -0.2                            # negative latent variance
  nonconv <- 30                                  # dropped by Mplus
  keep <- setdiff(seq_len(nrep), nonconv)
  fit <- cbind(stats::rnorm(nrep, 2, 1), stats::rnorm(nrep, 0.99, 0.005))  # chi-square, CFI
  res <- cbind(seq_len(nrep), est, se, fit)[keep, ]
  res_file <- file.path(dir, "m1.res")
  utils::write.table(format(res, digits = 10), res_file, row.names = FALSE,
                     col.names = FALSE, quote = FALSE)
  out_file <- file.path(dir, "m1.out")
  writeLines(c("RESULTS SAVING INFORMATION", "", "  Order of data", "",
               "    Replication number", "    Parameter estimates",
               "     (saved in order shown in Technical 1 output)", "    Standard errors",
               "     (saved in order shown in Technical 1 output)",
               "    Chi-square : Value", "    CFI", "", "  Save file", "    m1.res"), out_file)
  e <- est[keep, ]; s <- se[keep, ]
  printed <- function(j) c(population = pop[j], average = round(mean(e[, j]), 4),
                           population_sd = round(stats::sd(e[, j]), 4),
                           average_se = round(mean(s[, j]), 4))
  rows <- rbind(printed(1), printed(2), printed(3))
  pt <- data.frame(paramHeader = c("F.BY", "F.BY", "F.BY", "Variances"),
                   param = c("Y1", "Y2", "Y3", "F"),
                   population = c(1, rows[, "population"]),
                   average = c(1, rows[, "average"]),
                   population_sd = c(0, rows[, "population_sd"]),
                   average_se = c(0, rows[, "average_se"]),
                   mse = 0, cover_95 = 0.95, pct_sig_coef = 1, stringsAsFactors = FALSE)
  msg <- function(i) {
    if (i == nonconv) return("NO CONVERGENCE. NUMBER OF ITERATIONS EXCEEDED.")
    if (i %in% bad) return(paste("THE MODEL ESTIMATION TERMINATED NORMALLY WARNING: THE LATENT",
                                 "VARIABLE COVARIANCE MATRIX (PSI) IS NOT POSITIVE DEFINITE."))
    if (i == 7) return(paste("THE MODEL ESTIMATION TERMINATED NORMALLY THE STANDARD ERRORS OF THE",
                             "MODEL PARAMETER ESTIMATES MAY NOT BE TRUSTWORTHY"))
    "THE MODEL ESTIMATION TERMINATED NORMALLY"
  }
  t9 <- lapply(seq_len(nrep), function(i) list(rep = i, file = paste0("rep", i, ".dat"), error = msg(i)))
  names(t9) <- paste0("rep", seq_len(nrep))
  m <- list(summaries = data.frame(Estimator = "ML", Parameters = 3,
                                   ChiSqM_NumComputations = length(keep),
                                   ChiSqM_Mean = round(mean(fit[keep, 1]), 3),
                                   ChiSqM_SD = round(stats::sd(fit[keep, 1]), 3),
                                   CFI_Mean = round(mean(fit[keep, 2]), 3),
                                   CFI_SD = round(stats::sd(fit[keep, 2]), 3),
                                   Filename = out_file, stringsAsFactors = FALSE),
            parameters = list(unstandardized = pt),
            tech9 = structure(t9, class = c("mplus.tech9", "list")),
            input = list(savedata = list(results = "m1.res")))
  class(m) <- c("mplus.model", "list")
  list(model = m, est = est, se = se, fit = fit, keep = keep, bad = bad, nonconv = nonconv)
}

test_that("sim_problems classifies TECH9 messages", {
  st <- make_mc_study(withr::local_tempdir())
  pr <- sim_problems(st$model)
  expect_equal(pr$rep[pr$psi], st$bad)
  expect_equal(pr$rep[pr$nonconverged], st$nonconv)
  expect_false(pr$completed[pr$rep == st$nonconv])
  expect_equal(pr$rep[pr$improper], st$bad)
  sm <- attr(pr, "summary")
  expect_equal(sm$completed, 39)
  expect_equal(sm$improper, 3)
  # treating untrustworthy SEs as improper too
  pr2 <- sim_problems(st$model, improper = c("psi", "theta", "se_untrustworthy"))
  expect_equal(sort(pr2$rep[pr2$improper]), sort(c(st$bad, 7)))
})

test_that("sim_params recomputes from the results file", {
  st <- make_mc_study(withr::local_tempdir())
  all <- sim_params(st$model, exclude = integer())
  v <- all[all$param_type == "latent_variances", ]
  e <- st$est[st$keep, 3]
  expect_equal(v$average, mean(e))
  expect_equal(v$sd, stats::sd(e))
  ex <- sim_params(st$model, exclude = st$bad)
  kept <- setdiff(st$keep, st$bad)
  v2 <- ex[ex$param_type == "latent_variances", ]
  expect_equal(v2$average, mean(st$est[kept, 3]))
  expect_equal(v2$coverage, mean(abs(st$est[kept, 3] - 1) <= 1.96 * st$se[kept, 3]))
  expect_equal(v2$power, mean(abs(st$est[kept, 3] / st$se[kept, 3]) > 1.96))
  expect_equal(attr(ex, "n"), 36)
  # the fixed loading is untouched
  expect_true(ex$fixed[ex$param_type == "loadings" & ex$rhs == "Y1"])
})

test_that("sim_semtable shows improper counts and can exclude them", {
  st <- make_mc_study(withr::local_tempdir())
  sims <- list(cond = list(m1 = st$model))
  tab <- sim_semtable(sims, params = "latent_variances", stats = c("population", "average"),
                   fit = c("reps", "chisq", "cfi"))
  df <- as.data.frame(tab)
  expect_equal(df[trimws(df[[1]]) == "Improper solutions", 2], "3 (7.7%)")
  expect_equal(df[trimws(df[[1]]) == "Replications", 2], "39")
  tab2 <- sim_semtable(sims, params = "latent_variances", stats = c("population", "average"),
                    fit = c("reps", "chisq", "cfi"), exclude_improper = TRUE)
  df2 <- as.data.frame(tab2)
  kept <- setdiff(st$keep, st$bad)
  expect_equal(df2[trimws(df2[[1]]) == "F", 3], formatC(mean(st$est[kept, 3]), format = "f", digits = 3))
  expect_equal(df2[trimws(df2[[1]]) == "Replications used", 2], "36")
  cfi <- st$fit[kept, 2]
  expect_equal(df2[trimws(df2[[1]]) == "Mean CFI (SD)", 2],
               paste0(formatC(mean(cfi), format = "f", digits = 3), " (",
                      formatC(stats::sd(cfi) * sqrt((length(cfi) - 1) / length(cfi)),
                              format = "f", digits = 3), ")"))       # Mplus: SD with n
  expect_true(any(grepl("excluded", tab2$notes)))
  # a model with nothing to exclude keeps the values Mplus printed
  plain <- sim_semtable(sims, params = "latent_variances", stats = c("average", "sd"),
                        fit = c("chisq", "cfi"), improper = "theta")
  excl <- sim_semtable(sims, params = "latent_variances", stats = c("average", "sd"),
                       fit = c("chisq", "cfi"), improper = "theta", exclude_improper = TRUE)
  expect_equal(as.data.frame(excl)[-1, 2:3][1:2, ], as.data.frame(plain)[-1, 2:3][1:2, ])
  expect_equal(as.data.frame(excl)[trimws(as.data.frame(excl)[[1]]) == "Mean CFI (SD)", 2],
               as.data.frame(plain)[trimws(as.data.frame(plain)[[1]]) == "Mean CFI (SD)", 2])
})

test_that("missing pieces give clear errors", {
  st <- make_mc_study(withr::local_tempdir())
  no9 <- st$model; no9$tech9 <- NULL
  expect_error(sim_problems(no9), "TECH9")
  expect_error(sim_semtable(list(c = list(m = no9)), exclude_improper = TRUE), "no TECH9")
  # counts are simply omitted when TECH9 is absent
  df <- as.data.frame(sim_semtable(list(c = list(m = no9)), params = "loadings", stats = "average"))
  expect_false(any(trimws(df[[1]]) == "Improper solutions"))
  nores <- st$model; nores$input$savedata$results <- "missing.res"
  expect_error(sim_params(nores, exclude = 3), "Cannot find the results file")
  # results file given explicitly
  ok <- sim_params(nores, exclude = 3, res_file = file.path(dirname(st$model$summaries$Filename), "m1.res"))
  expect_equal(attr(ok, "n"), 38)
})

test_that("TECH9 entries are read whatever their fields are called", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  psi <- "THE LATENT VARIABLE COVARIANCE MATRIX (PSI) IS NOT POSITIVE DEFINITE."
  ok <- "THE MODEL ESTIMATION TERMINATED NORMALLY"
  with_t9 <- function(t9) { class(t9) <- c("mplus.tech9", "list"); mc$tech9 <- t9; mc }
  styles <- list(
    message = lapply(1:4, function(i) list(rep = paste0("rep", i, ".dat"), message = if (i %% 2) psi else ok)),
    text    = lapply(1:4, function(i) c(paste0("Errors for replication with data file rep", i, ".dat:"),
                                        if (i %% 2) psi else ok)),
    named   = setNames(lapply(1:4, function(i) list(errors = if (i %% 2) psi else ok)), paste0("rep", 1:4)))
  for (st in styles) {
    p <- sim_problems(with_t9(st))
    expect_equal(p$rep, 1:4)
    expect_equal(which(p$improper), c(1L, 3L))
  }
})

test_that("TECH9 is read from the .out file when readModels() kept no text", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  psi <- c("     WARNING:  THE LATENT VARIABLE COVARIANCE MATRIX (PSI) IS NOT POSITIVE",
           "     DEFINITE.  THIS COULD INDICATE A NEGATIVE VARIANCE/RESIDUAL VARIANCE")
  out <- withr::local_tempfile(fileext = ".out")
  writeLines(c("MODEL RESULTS", "", "TECHNICAL 9 OUTPUT", "", "",
               "Errors for replication with data file rep1.dat:", "", "",
               "THE MODEL ESTIMATION TERMINATED NORMALLY", "", psi, "",
               "Errors for replication with data file rep2.dat:", "", "",
               "THE MODEL ESTIMATION TERMINATED NORMALLY", "",
               "Errors for replication with data file rep3.dat:", "", "",
               "THE MODEL ESTIMATION TERMINATED NORMALLY", "", psi, "",
               "     Beginning Time:  10:00:00"), out)
  # what MplusAutomation returns for this layout: an empty message, then NULL
  mc$tech9 <- structure(list(rep1 = list(rep = 1L, file = "rep1.dat", error = ""), `NA` = NULL),
                        class = c("mplus.tech9", "list"))
  attr(mc, "filename") <- out
  p <- sim_problems(mc)
  expect_equal(p$rep, 1:3)
  expect_equal(which(p$improper), c(1L, 3L))
  # an explicit path works too, and internal-MC "REPLICATION n:" headings
  out2 <- withr::local_tempfile(fileext = ".out")
  writeLines(c("TECHNICAL 9 OUTPUT", "", "  REPLICATION 4:", psi, "  REPLICATION 7:",
               "     THE STANDARD ERRORS OF THE MODEL PARAMETER ESTIMATES MAY NOT BE",
               "     TRUSTWORTHY"), out2)
  attr(mc, "filename") <- NULL
  q <- sim_problems(mc, improper = c("psi", "se_untrustworthy"), out_file = out2)
  expect_equal(q$rep, c(4L, 7L))
  expect_true(all(q$improper))
})

test_that("the .out file wins over truncated readModels() TECH9 text", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  psi <- "     WARNING:  THE LATENT VARIABLE COVARIANCE MATRIX (PSI) IS NOT POSITIVE"
  out <- withr::local_tempfile(fileext = ".out")
  writeLines(c("TECHNICAL 9 OUTPUT", "",
               "Errors for replication with data file rep1.dat:", "",
               "     THIS ANALYSIS MAY HAVE MULTIPLE SOLUTIONS.", "",
               "THE MODEL ESTIMATION TERMINATED NORMALLY", "", psi, "",
               "Errors for replication with data file rep2.dat:", "", psi), out)
  # readModels() kept only the first line of the first replication
  mc$tech9 <- structure(list(rep1 = list(rep = 1L, file = "rep1.dat",
                                         error = "THIS ANALYSIS MAY HAVE MULTIPLE SOLUTIONS.")),
                        class = c("mplus.tech9", "list"))
  attr(mc, "filename") <- out
  p <- sim_problems(mc)
  expect_equal(p$rep, 1:2)
  expect_true(all(p$improper))
})

test_that("results files are found from the stored path and SAVEDATA text", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  attr(mc, "filename") <- "/data/sims/cond_a/m1.out"
  mc$summaries$Filename <- "m1.out"                 # readModels() keeps the name only
  mc$input$savedata <- "  RESULTS = m1_results.res;"
  f <- semtabler:::locate_mc_files(mc)
  expect_equal(f$out, "/data/sims/cond_a/m1.out")
  expect_equal(f$res, "/data/sims/cond_a/m1_results.res")
  mc$input$savedata <- list(results = "m1.res")
  expect_equal(semtabler:::locate_mc_files(mc)$res, "/data/sims/cond_a/m1.res")
  mc$input$savedata <- NULL
  expect_equal(semtabler:::locate_mc_files(mc)$res, "/data/sims/cond_a/m1.res")
})

## ---- population values from a generating input ---------------------------------

write_gen_inp <- function(dir, file = "gen.inp") {
  writeLines(c("TITLE: generate;", "MONTECARLO:", "  NAMES = y1-y3;", "  NREPS = 40;",
               "MODEL POPULATION:", "  f BY y1@1 y2*0.75 y3*0.6;  ! true values",
               "  f*1;", "  [y1-y3@0];",
               "MODEL:", "  f BY y1@1 y2*0.8 y3*0.6;", "OUTPUT: TECH9;"),
             file.path(dir, file))
  file.path(dir, file)
}

test_that("MODEL POPULATION values are read from a generating input", {
  dir <- withr::local_tempdir()
  f <- write_gen_inp(dir)
  body <- semtabler:::read_model_population(f)
  expect_false(any(grepl("MODEL:|TECH9|0\\.8", body)))       # stops at the next command
  v <- semtabler:::mplus_model_values(body)
  expect_equal(v$value[v$key == "F.BY|Y2"], 0.75)
  expect_equal(v$value[v$key == "VARIANCES|F"], 1)
  expect_equal(v$value[v$key == "INTERCEPTS|Y3"], 0)
  # overall part only when class- or group-specific sections follow
  v2 <- semtabler:::mplus_model_values(c("f BY y1*.5;", "%c#1%", "f BY y1*.9;"), overall_only = TRUE)
  expect_equal(v2$value[v2$key == "F.BY|Y1"], 0.5)
  # a later statement overrides an earlier one
  v3 <- semtabler:::mplus_model_values(c("y1*.5;", "y1*.7;"))
  expect_equal(v3$value[v3$key == "VARIANCES|Y1"], 0.7)
})

test_that("sim_params() takes population values from the generating input and recomputes", {
  st <- make_mc_study(withr::local_tempdir())
  dir <- dirname(st$model$summaries$Filename)
  write_gen_inp(dir)
  st$model$input$model <- c("f BY y1@1 y2*0.8 y3*0.6;", "f*1;")
  p0 <- sim_params(st$model)
  p1 <- sim_params(st$model, population = "auto")
  expect_equal(basename(attr(p1, "population_file")), "gen.inp")
  y2 <- which(p1$rhs == "Y2" & p1$param_type == "loadings")
  expect_equal(p0$population[y2], 0.8)
  expect_equal(p1$population[y2], 0.75)
  expect_equal(p1$pop_source[y2], "population file")
  # recomputed against the new value from the results file
  e <- st$est[st$keep, 1]; s <- st$se[st$keep, 1]
  expect_equal(p1$coverage[y2], mean(abs(e - 0.75) <= 1.96 * s))
  expect_equal(p1$mse[y2], mean((e - 0.75)^2))
  expect_equal(p1$bias[y2], mean(e) - 0.75)
  # unchanged value, same coverage either way
  y3 <- which(p1$rhs == "Y3" & p1$param_type == "loadings")
  e3 <- st$est[st$keep, 2]; s3 <- st$se[st$keep, 2]
  expect_equal(p1$coverage[y3], mean(abs(e3 - 0.6) <= 1.96 * s3))
  # a file name is looked up in the model's folder; a missing one is an error
  expect_equal(sim_params(st$model, population = "gen.inp")$population[y2], 0.75)
  expect_error(sim_params(st$model, population = "nope.inp"), "Cannot find the population input")
  # with exclude, both apply
  p2 <- sim_params(st$model, exclude = st$bad, population = "auto")
  k <- !(st$keep %in% st$bad)
  expect_equal(p2$coverage[y2], mean(abs(e[k] - 0.75) <= 1.96 * s[k]))
})

test_that("auto finds one generating input, and asks when there are several", {
  st <- make_mc_study(withr::local_tempdir())
  dir <- dirname(st$model$summaries$Filename)
  expect_null(semtabler:::find_population_inp(dir))
  expect_equal(sim_params(st$model, population = "auto")$population,
               sim_params(st$model)$population)
  write_gen_inp(dir); write_gen_inp(dir, "gen2.inp")
  expect_error(sim_params(st$model, population = "auto"), "Several input files")
  expect_equal(sim_params(st$model, population = "gen2.inp")$population[2], 0.75)
})

test_that("without the results file, bias and MSE use the printed SD and coverage is blank", {
  st <- make_mc_study(withr::local_tempdir())
  dir <- dirname(st$model$summaries$Filename)
  write_gen_inp(dir)
  m <- st$model; m$input$savedata$results <- "missing.res"
  expect_warning(p <- sim_params(m, population = "auto"), "coverage is left blank")
  y2 <- which(p$rhs == "Y2" & p$param_type == "loadings")
  n <- length(st$keep)
  pt <- m$parameters$unstandardized
  expect_true(is.na(p$coverage[y2]))
  expect_equal(p$mse[y2], pt$population_sd[2]^2 * (n - 1) / n + (pt$average[2] - 0.75)^2)
  expect_false(is.na(p$coverage[which(p$rhs == "Y3" & p$param_type == "loadings")]))
})

test_that("sim_semtable() notes the population source, per condition", {
  a <- make_mc_study(withr::local_tempdir())
  b <- make_mc_study(withr::local_tempdir())
  write_gen_inp(dirname(a$model$summaries$Filename))
  sims <- list(cond_a = list(m1 = a$model), cond_b = list(m1 = b$model))
  tab <- sim_semtable(sims["cond_a"], params = "loadings", population = "auto",
                      stats = c("population", "coverage"), fit = NULL, show_improper = FALSE)
  expect_true(any(grepl("Pop. = population value from MODEL POPULATION in gen.inp", tab$notes)))
  expect_true(any(grepl("recomputed from the saved results files with these population values", tab$notes)))
  expect_false(any(grepl("as printed by Mplus", tab$notes)))
  # cond_b has no generating input: a warning, and the note names it
  expect_warning(tab2 <- sim_semtable(sims, params = "loadings", population = "auto",
                                      stats = c("population", "coverage"), fit = NULL,
                                      show_improper = FALSE),
                 "No input file with MODEL POPULATION found for 1 condition")
  expect_true(any(grepl("for cond_b, which has no generating input, the value Mplus printed", tab2$notes)))
  long <- sim_long(sims["cond_a"], params = "loadings", stats = "population", population = "auto")
  expect_true(all(long$pop_source == "population file"))
})
