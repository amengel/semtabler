# Runs only when real readModels() fixtures exist (see fixtures/README.md).
real <- test_path("fixtures", "mplus_real.rds")

test_that("real readModels() output renders", {
  skip_if_not(file.exists(real), "No real MplusAutomation fixtures yet")
  models <- readRDS(real)
  for (nm in names(models)) {
    m <- models[[nm]]
    res <- tryCatch(semtable(m), error = function(e) e)
    if (inherits(res, "error") &&
        grepl("not yet supported|no parameter estimates", conditionMessage(res))) next
    expect_s3_class(res, "semtabler")
    expect_gt(length(res$body), 1)
  }
})

real_mc <- test_path("fixtures", "mplus_real_mc.rds")

test_that("real Monte Carlo readModels() output renders", {
  skip_if_not(file.exists(real_mc), "No real Monte Carlo fixtures yet")
  sims <- readRDS(real_mc)
  sims <- lapply(sims, function(cnd) Filter(function(m) !is.null(m) &&
    !"BetweenWithin" %in% names(m$parameters$unstandardized), cnd))
  tab <- sim_semtable(sims)
  expect_s3_class(tab, "semtabler_sim")
  expect_gt(length(tab$body), 3)
  p <- sim_params(sims[[1]][[1]])
  expect_true(all(c("population", "average", "coverage") %in% names(p)))
})

test_that("real readModels() values match the Mplus output", {
  skip_if_not(file.exists(real), "No real MplusAutomation fixtures yet")
  r <- readRDS(real)
  p <- sem_params(r$ex5.1)
  expect_equal(p$est[p$param_type == "loadings" & p$rhs == "Y2"], 1.126)
  p14 <- sem_params(r$ex5.14)
  x1 <- p14[p14$param_type == "regressions" & p14$lhs == "F1" & p14$rhs == "X1", ]
  expect_equal(x1$est, c(0.501, 0.440))
  expect_equal(unique(x1$group_label), c("MALE", "FEMALE"))
  th <- sem_params(r$ex5.16)
  expect_equal(th$est[th$param_type == "thresholds" & th$lhs == "U3"], c(-0.230, 0.430))
  expect_error(semtable(r$ex9.1a), "TWOLEVEL")
  t79 <- semtable(r$ex7.9)
  expect_true("Means" %in% vapply(t79$body, `[[`, "", "label"))
  expect_equal(sem_fit_measures(r$ex7.9, "entropy")$value, r$ex7.9$summaries$Entropy)
})

test_that("real Monte Carlo output matches sim_params", {
  skip_if_not(file.exists(real_mc), "No real Monte Carlo fixtures yet")
  mc <- readRDS(real_mc)$usersguide
  p <- sim_params(mc$ex12.1)
  pt <- mc$ex12.1$parameters$unstandardized
  y2 <- p[p$param_type == "loadings" & p$rhs == "Y2", ]
  expect_equal(y2$average, pt$average[pt$paramHeader == "F.BY" & pt$param == "Y2"])
  expect_error(sim_semtable(list(c = list(m = mc$ex12.4))), "TWOLEVEL")
})

test_that("real LCA item-response probabilities keep every category", {
  skip_if_not(file.exists(real), "No real MplusAutomation fixtures yet")
  r <- readRDS(real)
  p <- sem_params(r$ex7.6)
  u1 <- p[p$param_type == "probabilities" & p$lhs == "U1" & p$group == 1, ]
  expect_equal(u1$rhs, paste("Category", 1:3))
  expect_equal(u1$est, c(0.649, 0.110, 0.241))
  df <- as.data.frame(semtable(r$ex7.6, params = "probabilities", fit = NULL))
  expect_equal(sum(trimws(df[[1]]) == "Category 1"), 4)   # one per item U1-U4
})

## MplusAutomation's own examples, read with readModels() on the maintainer's
## computer: a one-factor CFA of iris (with a negative residual variance) and
## cont4, a two-group MIMIC model.
mae <- readRDS(test_path("fixtures", "mplusautomation_examples.rds"))

test_that("single-group CFA with a Heywood case (MplusAutomation cfa_example)", {
  df <- as.data.frame(semtable(mae$cfares))
  row <- function(lab, nth = 1) df[which(trimws(df[[1]]) == lab)[nth], ]
  expect_equal(row("SEPAL_LENG")[[2]], "1.00+")                 # fixed marker loading
  expect_equal(unname(unlist(row("SEPAL_WIDT")[2:3])), c("-0.35***", "0.04"))
  expect_equal(unname(unlist(row("PETAL_LENG", 3)[2:3])), c("-0.34***", "0.08"))  # residual variance
  expect_equal(row("N")[[2]], "150")
  expect_equal(trimws(row("RMSEA [90% CI]")[[2]]), "0.438 [0.346, 0.537]")
  p <- sem_params(mae$cfares)
  expect_true(p$est[p$param_type == "residual_variances" & p$lhs == "PETAL_LENG"] < 0)
})

test_that("two-group MIMIC model with a group-specific intercept (MplusAutomation cont4)", {
  tab <- semtable(mae$cfares2)
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("GROUPA", "GROUPB"))
  df <- as.data.frame(tab)
  rows <- which(trimws(df[[1]]) == "Y8")
  # loading held equal, intercept free in group B
  expect_equal(df[rows[1], 2], df[rows[1], 4])
  expect_equal(unname(unlist(df[rows[2], c(2, 4)])), c("2.01***", "1.82***"))
  expect_equal(unname(unlist(df[trimws(df[[1]]) == "N", c(2, 4)])), c("4154", "1044"))
  expect_true(any(grepl("87.29\\*\\*\\* \\(27\\)", unlist(df))))
  # latent mean fixed in group A, free in group B
  fm <- which(trimws(df[[1]]) == "F")
  fmean <- df[fm[3], ]
  expect_equal(unname(unlist(fmean[c(2, 4, 5)])), c("0.00+", "0.11", "0.12"))
})

test_that("models with different variables combine in one table", {
  tab <- semtable(list("Model 1" = mae$cfares, "Model 2" = mae$cfares2))
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("Model 1", "Model 2"))
  df <- as.data.frame(tab)
  lab <- trimws(df[[1]])
  expect_true(all(c("SEPAL_LENG", "Y6", "X1") %in% lab))
  expect_equal(ncol(df), 1 + 2 + 4)
})

## The same two examples rerun on the maintainer's computer: cont4 with
## OUTPUT: STANDARDIZED (STDYX, STDY and STD solutions) and cfa_example with
## OUTPUT: CINTERVAL.
maestd <- readRDS(test_path("fixtures", "mplusautomation_examples_std.rds"))

test_that("Mplus standardized solutions map to std.all, std.nox and std.lv (cont4)", {
  cell <- function(tab, lab, nth, col) {
    df <- as.data.frame(tab)
    df[which(trimws(df[[1]]) == lab)[nth], col]
  }
  all <- semtable(maestd$cfares2, standardized = "std.all", fit = NULL)
  nox <- semtable(maestd$cfares2, standardized = "std.nox", fit = NULL)
  lv  <- semtable(maestd$cfares2, standardized = "std.lv", fit = NULL)
  # STDYX loading and regression (group A), with STDYX SEs
  expect_equal(cell(all, "Y6", 1, 2), "0.86***")
  expect_equal(cell(all, "Y6", 1, 3), "0.01")
  expect_equal(cell(all, "X1", 1, 2), "0.37***")
  # STDY leaves the covariates unstandardized: X1 0.34, not 0.37
  expect_equal(cell(nox, "X1", 1, 2), "0.34***")
  expect_equal(cell(nox, "Y6", 1, 2), "0.86***")
  # STD: intercept of Y6 on the observed scale
  expect_equal(cell(lv, "Y6", 2, 2), "2.20***")
  # group B latent mean, standardized
  expect_equal(cell(all, "F", 3, 4), "0.12")
  expect_true(any(grepl("Standardized estimates (std.all)", all$notes, fixed = TRUE)))
  p <- sem_params(maestd$cfares2, standardized = "std.all")
  expect_equal(p$est[p$param_type == "regressions" & p$rhs == "X1"], c(0.366, 0.270))
  expect_error(semtable(maestd$cfares, standardized = "std.all"), "STANDARDIZED")
})

test_that("confidence intervals printed by Mplus (CINTERVAL) are used", {
  p <- sem_params(maestd$cfares)
  w <- p$param_type == "loadings" & p$rhs == "SEPAL_WIDT"
  expect_equal(c(p$ci_lower[w], p$ci_upper[w]), c(-0.435, -0.264))
  p90 <- sem_params(maestd$cfares, level = 0.90)
  expect_equal(p90$ci_lower[p90$param_type == "loadings" & p90$rhs == "SEPAL_WIDT"], -0.422)
  tab <- semtable(maestd$cfares, columns = c("est", "ci"), fit = NULL)
  expect_true("95% CI as printed by Mplus." %in% tab$notes)
  # without CINTERVAL output: Wald interval, said so
  tab2 <- semtable(maestd$cfares2, columns = c("est", "ci"), fit = NULL)
  expect_true(any(grepl("Wald interval from the Mplus estimate and SE", tab2$notes)))
  # another level than .90/.95/.99: Wald
  p80 <- sem_params(maestd$cfares, level = 0.80)
  expect_equal(p80$ci_lower[w], p80$est[w] - qnorm(0.9) * p80$se[w])
})

## cfa_example rerun with OUTPUT: CINTERVAL, STD (STD solution only), and the
## same model run from the console with mplusModeler(), an "mplusObject".
maestd2 <- readRDS(test_path("fixtures", "mplusautomation_examples_std2.rds"))

test_that("single-group STD solution, with Mplus CIs and undefined values blank", {
  tab <- semtable(maestd2$cfares, standardized = "std.lv", columns = c("est", "se", "ci"), fit = NULL)
  df <- as.data.frame(tab)
  row <- function(lab, nth = 1) df[which(trimws(df[[1]]) == lab)[nth], ]
  expect_equal(unname(unlist(row("SEPAL_LENG")[2:4])), c("0.67***", "0.06", "[0.56, 0.78]"))
  expect_equal(row("F", 2)[[2]], "1.00+")                    # latent variance fixed at 1
  # PETAL_LENG's standardized residual variance is undefined (Mplus prints 999)
  expect_equal(unname(unlist(row("PETAL_LENG", 3)[2:4])), c("", "", ""))
  expect_error(semtable(maestd2$cfares, standardized = "std.all"), "stdyx")
})

test_that("R-squared rows use the full variable names, not Mplus's 8-character ones", {
  df <- as.data.frame(semtable(maestd2$cfares, fit = NULL, rsquare = TRUE))
  lab <- trimws(df[[1]])
  r2 <- lab[(which(lab == "R²") + 1):length(lab)]
  expect_equal(r2, c("SEPAL_LENG", "SEPAL_WIDT", "PETAL_LENG", "PETAL_WIDT"))
  expect_false(any(c("SEPAL_LE", "PETAL_WI") %in% lab))
})

test_that("models run from the console (mplusObject) are accepted", {
  obj <- maestd2$cfa_out
  expect_s3_class(obj, "mplusObject")
  a <- as.data.frame(semtable(obj))
  b <- as.data.frame(semtable(obj$results))
  expect_identical(a, b)
  expect_equal(nrow(sem_params(obj)), nrow(sem_params(obj$results)))
  expect_s3_class(compare_fit(A = obj, B = maestd2$cfares), "semtabler")
  expect_equal(ncol(as.data.frame(semtable(list(Console = obj, File = maestd2$cfares)))), 5L)
  obj$results <- NULL
  expect_error(semtable(obj), "no results")
})

test_that("Mplus 'Variances' of observed variables are variances, not residual variances", {
  ug <- readRDS(real)
  p <- sem_params(ug$ex7.9)            # latent profile model: class-specific means and variances
  expect_true(all(p$param_type[p$op == "~~" & p$lhs %in% c("Y1", "Y2", "Y3", "Y4")] == "variances"))
  df <- as.data.frame(semtable(ug$ex7.9, fit = NULL))
  expect_true("Variances" %in% trimws(df[[1]]))
  expect_false("Residual variances" %in% trimws(df[[1]]))
})

test_that("Mplus bootstrap standard errors are named in the note (UG ex3.16)", {
  ug <- readRDS(real)
  expect_true("Estimator: ML with bootstrap standard errors (1,000 draws)." %in%
                semtable(ug$ex3.16, fit = NULL)$notes)
  expect_true("Estimator: ML." %in% semtable(ug$ex5.1, fit = NULL)$notes)
})
