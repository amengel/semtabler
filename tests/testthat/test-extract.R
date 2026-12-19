test_that("sem_params classifies parameter types", {
  p <- sem_params(fit_ml)
  expect_s3_class(p, "tbl_df")
  expect_equal(sum(p$param_type == "loadings"), 9)
  expect_equal(sum(p$param_type == "latent_variances"), 3)
  expect_equal(sum(p$param_type == "latent_covariances"), 3)
  expect_equal(sum(p$param_type == "residual_variances"), 9)
  expect_equal(sum(p$param_type == "rsquare"), 9)
  # marker loadings are fixed and carry no SE
  mk <- p[p$param_type == "loadings" & p$rhs %in% c("x1", "x4", "x7"), ]
  expect_true(all(mk$fixed))
  expect_true(all(is.na(mk$se)))
})

test_that("sem_params handles regressions and residual covariances", {
  p <- sem_params(fit_sem)
  expect_equal(sum(p$param_type == "regressions"), 1)
  expect_true(any(p$param_type == "residual_covariances" & p$lhs == "y1" & p$rhs == "y3"))
})

test_that("multi-group models carry group labels", {
  p <- sem_params(fit_cfg)
  expect_setequal(unique(p$group_label), c("Pasteur", "Grant-White"))
  expect_equal(sum(p$param_type == "loadings"), 18)
  expect_true(any(p$param_type == "intercepts"))
  expect_true(any(p$param_type == "means"))
})

test_that("categorical models return thresholds", {
  p <- sem_params(fit_cat)
  th <- p[p$param_type == "thresholds", ]
  expect_equal(nrow(th), 9 * 2 * 2)   # 9 items x 2 thresholds x 2 groups
  expect_true(all(th$rhs %in% c("t1", "t2")))
})

test_that("standardized estimates match lavaan::standardizedSolution", {
  p <- sem_params(fit_ml, standardized = "std.all")
  ss <- lavaan::standardizedSolution(fit_ml)
  l1 <- p[p$param_type == "loadings", ]
  l2 <- ss[ss$op == "=~", ]
  expect_equal(l1$est, l2$est.std, tolerance = 1e-8)
  expect_equal(l1$se, l2$se, tolerance = 1e-8)
  expect_false(any(l1$fixed))
})

test_that("fit measures use robust variants when available", {
  f_ml <- sem_fit_measures(fit_ml)
  expect_false(attr(f_ml, "scaled"))
  expect_equal(f_ml$source[f_ml$index == "cfi"], "cfi")
  f_mlr <- sem_fit_measures(fit_mlr)
  expect_true(attr(f_mlr, "scaled"))
  expect_equal(f_mlr$source[f_mlr$index == "chisq"], "chisq.scaled")
  expect_match(f_mlr$source[f_mlr$index == "cfi"], "robust|scaled")
  f_cat <- sem_fit_measures(fit_cat)
  expect_equal(f_cat$value[f_cat$index == "chisq"],
               as.numeric(lavaan::fitMeasures(fit_cat, "chisq.scaled")))
  expect_equal(f_cat$df[f_cat$index == "chisq"],
               as.numeric(lavaan::fitMeasures(fit_cat, "df.scaled")))
  f_std <- sem_fit_measures(fit_mlr, robust = FALSE)
  expect_equal(f_std$source[f_std$index == "chisq"], "chisq")
})

test_that("fit index names are matched flexibly", {
  f <- sem_fit_measures(fit_ml, c("rmsea_ci_lower", "srmr_bentler", "gfi"))
  expect_false(anyNA(f$value))
  expect_warning(sem_fit_measures(fit_ml, "not_an_index"), "not available")
})

test_that("estimator names are reported in familiar form", {
  expect_equal(model_info(fit_cat)$estimator, "WLSMV")
  expect_equal(model_info(fit_mlr)$estimator, "MLR")
  expect_equal(model_info(fit_ml)$estimator, "ML")
})

test_that("non-lavaan input is rejected", {
  expect_error(sem_params(lm(mpg ~ wt, mtcars)), "fitted lavaan model")
  expect_error(semtable(1), "fitted lavaan model")
})

test_that("exogenous observed variables: means, variances and covariances", {
  d <- lavaan::HolzingerSwineford1939
  free <- lavaan::sem("x1 ~ x2 + x3", data = d, fixed.x = FALSE, meanstructure = TRUE)
  p <- sem_params(free)
  type_of <- function(lhs, op, rhs = "") p$param_type[p$lhs == lhs & p$op == op & (rhs == "" | p$rhs == rhs)]
  expect_equal(type_of("x2", "~1"), "means")
  expect_equal(type_of("x1", "~1"), "intercepts")
  expect_equal(type_of("x2", "~~", "x2"), "variances")
  expect_equal(type_of("x1", "~~", "x1"), "residual_variances")
  expect_equal(type_of("x2", "~~", "x3"), "covariances")
  expect_true(all(c("variances", "covariances") %in% param_types))
  df <- as.data.frame(semtable(free, fit = NULL))
  lab <- trimws(df[[1]])
  expect_true(all(c("Means", "Variances", "Covariances") %in% lab))
  expect_equal(lab[which(lab == "Covariances") + 1], "x2 ↔ x3")
  # fixed.x = TRUE: sample statistics, not estimates, so left out
  fixed <- lavaan::sem("x1 ~ x2 + x3", data = d, meanstructure = TRUE)
  pf <- sem_params(fixed)
  expect_false(any(pf$lhs %in% c("x2", "x3") & pf$op %in% c("~~", "~1")))
  expect_false(any(grepl("Fixed parameter", semtable(fixed)$notes)))
  # a variable that appears only in a covariance is exogenous too
  m <- lavaan::sem("visual =~ x1 + x2 + x3\nx6 ~~ x7", data = d)
  pm <- sem_params(m)
  expect_equal(pm$param_type[pm$lhs == "x6" & pm$rhs == "x7"], "covariances")
  expect_equal(pm$param_type[pm$lhs == "x1" & pm$op == "~~" & pm$rhs == "x1"], "residual_variances")
})
