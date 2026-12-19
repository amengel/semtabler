fx <- readRDS(test_path("fixtures", "mplus_imitation.rds"))

test_that("Mplus CFA parameters are mapped to semtabler types", {
  p <- sem_params(fx$ex5_1)
  expect_equal(sum(p$param_type == "loadings"), 6)
  expect_equal(sum(p$param_type == "latent_covariances"), 1)
  expect_equal(sum(p$param_type == "intercepts"), 6)
  expect_equal(sum(p$param_type == "latent_variances"), 2)
  expect_equal(sum(p$param_type == "residual_variances"), 6)
  y2 <- p[p$param_type == "loadings" & p$rhs == "Y2", ]
  expect_equal(y2$est, 1.126)          # as printed in ex5.1.out
  expect_equal(y2$se, 0.099)
  y1 <- p[p$param_type == "loadings" & p$rhs == "Y1", ]
  expect_true(y1$fixed)                # 1.000 0.000 999.000 999.000
  expect_true(is.na(y1$se) && is.na(y1$pvalue))
})

test_that("Mplus fit measures are read from $summaries", {
  f <- sem_fit_measures(fx$ex5_1, c("chisq", "cfi", "rmsea", "srmr", "bic", "nobs"))
  expect_equal(f$value[f$index == "chisq"], 3.896)
  expect_equal(f$df[f$index == "chisq"], 8)
  expect_equal(f$value[f$index == "bic"], 9931.295)
  expect_equal(f$ci_upper[f$index == "rmsea"], 0.027)
  expect_equal(f$value[f$index == "nobs"], 500)
  expect_false(attr(f, "scaled"))
  expect_true(attr(sem_fit_measures(fx$ex5_16, "chisq"), "scaled"))
})

test_that("multi-group categorical Mplus model gives group blocks and thresholds", {
  tab <- semtable(fx$ex5_16, params = c("loadings", "thresholds"))
  expect_equal(tab$header[[1]]$cells[[1]]$text, "MALE")
  expect_equal(tab$ncol, 1 + 2 * 2)
  df <- as.data.frame(tab)
  expect_true("Thresholds" %in% trimws(df[[1]]))
  nrow_n <- df[trimws(df[[1]]) == "N", ]
  expect_equal(unname(unlist(nrow_n[c(2, 4)])), c("1000", "1200"))
  expect_true(any(grepl("WLSMV", tab$notes)))
  expect_true(any(grepl("as printed by Mplus", tab$notes)))
})

test_that("Mplus mixtures give class blocks, probabilities and class sizes", {
  tab <- semtable(fx$lca3, params = c("thresholds", "probabilities"))
  labs <- vapply(tab$header[[1]]$cells, `[[`, "", "text")
  expect_equal(labs, paste("Class", 1:3))
  df <- as.data.frame(tab)
  expect_true("Item-response probabilities" %in% trimws(df[[1]]))
  n <- df[trimws(df[[1]]) == "N", ]
  expect_equal(n[[2]], "458.7 (.46)")
  expect_true("Entropy" %in% trimws(df[[1]]))
  expect_false("CFI" %in% trimws(df[[1]]))      # auto fit for mixtures
  # class logits (Categorical.Latent.Variables) are not shown as a block
  expect_false(any(grepl("Categorical", labs)))
})

test_that("class enumeration table orders by parameters and shows LRT p values", {
  cmp <- compare_fit(`4 classes` = fx$lca4, `2 classes` = fx$lca2, `3 classes` = fx$lca3)
  expect_equal(cmp$meta$models, c("2 classes", "3 classes", "4 classes"))
  df <- as.data.frame(cmp)
  expect_true(any(grepl("BLRT", names(df))))
  expect_true(any(grepl("Entropy", names(df))))
  expect_true(any(grepl("Smallest", names(df))))
  expect_false(any(grepl("CFI", names(df))))
  expect_equal(df[[grep("Smallest", names(df))]][2], "0.039")
  expect_true(any(grepl("k - 1 classes", cmp$notes)))
})

test_that("an mplus.model.list is spliced into separate models", {
  lst <- structure(list(a = fx$lca2, b = fx$lca3), class = c("mplus.model.list", "list"))
  cmp <- compare_fit(lst)
  expect_equal(cmp$meta$models, c("2-class LCA", "3-class LCA"))
})

test_that("Satorra-Bentler scaled difference matches lavaan", {
  HS <- "visual =~ x1 + x2 + x3
         textual =~ x4 + x5 + x6
         speed =~ x7 + x8 + x9"
  f1 <- lavaan::cfa(HS, data = hs, group = "school", estimator = "MLM")
  f0 <- lavaan::cfa(HS, data = hs, group = "school", estimator = "MLM",
                    group.equal = "loadings")
  as_mplus <- function(f) {
    fm <- lavaan::fitMeasures(f)
    m <- list(summaries = data.frame(Estimator = "MLM",
                                     ChiSqM_Value = fm[["chisq.scaled"]],
                                     ChiSqM_DF = fm[["df"]],
                                     ChiSqM_ScalingCorrection = fm[["chisq.scaling.factor"]]))
    class(m) <- "mplus.model"
    m
  }
  ours <- semtabler:::mplus_lrt(list(as_mplus(f1), as_mplus(f0)))
  ref <- lavaan::lavTestLRT(f1, f0, method = "satorra.bentler.2001")
  expect_equal(ours$chisq_diff[2], ref[["Chisq diff"]][2], tolerance = 1e-6)
  expect_equal(ours$p[2], ref[["Pr(>Chisq)"]][2], tolerance = 1e-6)
})

test_that("WLSMV comparisons without DIFFTEST say so", {
  a <- fx$ex5_16
  b <- fx$ex5_16
  b$summaries$ChiSqM_DF <- 45
  b$summaries$ChiSqM_Value <- 40
  cmp <- compare_fit(Free = a, Constrained = b)
  expect_true(any(grepl("DIFFTEST", cmp$notes)))
  b$summaries$ChiSqDiffTest_Value <- 6.2
  b$summaries$ChiSqDiffTest_DF <- 4
  b$summaries$ChiSqDiffTest_PValue <- 0.185
  cmp2 <- compare_fit(Free = a, Constrained = b)
  df <- as.data.frame(cmp2)
  expect_equal(df[2, grep("df$", names(df))[1]], "4")
})

test_that("unsupported Mplus output gives clear errors", {
  ml <- fx$ex5_1
  ml$parameters$unstandardized$BetweenWithin <- "Within"
  expect_error(semtable(ml), "TWOLEVEL")
  empty <- fx$ex5_1
  empty$parameters$unstandardized <- NULL
  expect_error(semtable(empty), "no parameter estimates")
  expect_error(semtable(fx$ex5_1, standardized = "std.all"), "STANDARDIZED")
})

test_that("lavaan and Mplus models can share one table", {
  tab <- semtable(lavaan = fit_ml, Mplus = fx$ex5_1, params = "loadings")
  expect_equal(tab$header[[1]]$cells[[2]]$text, "Mplus")
  expect_output(print(tab), "Y2")
})

test_that("unnamed Mplus models use their TITLE; probabilities carry no stars", {
  cmp <- compare_fit(fx$lca2, fx$lca3)
  expect_equal(cmp$meta$models, c("2-class LCA", "3-class LCA"))
  tab <- semtable(fx$lca2, params = "probabilities", fit = NULL)
  expect_false(any(grepl("\\*", as.data.frame(tab)[[2]])))
})

test_that("probability-only tables carry no significance note", {
  tab <- semtable(fx$lca3, params = "probabilities")
  expect_false(any(grepl("p < ", tab$notes, fixed = TRUE)))
})
