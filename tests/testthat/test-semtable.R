test_that("single model table has expected shape", {
  tab <- semtable(fit_ml)
  expect_s3_class(tab, "semtabler")
  expect_equal(tab$ncol, 3)
  expect_length(tab$header, 1)
  types <- vapply(tab$body, `[[`, "", "type")
  expect_equal(sum(types == "section"), 5)  # loadings, lv var, lv cov, resid var, fit
  expect_output(print(tab), "x1")
})

test_that("R-squared is off by default and turned on with rsquare = TRUE or params", {
  sec <- function(tab) vapply(Filter(function(r) r$type == "section", tab$body),
                              function(r) r$label, "")
  expect_false("{R2}" %in% sec(semtable(fit_ml)))
  on <- sec(semtable(fit_ml, rsquare = TRUE))
  expect_true("{R2}" %in% on)
  expect_equal(on[length(on) - 1L], "{R2}")              # last before the fit block
  expect_true("{R2}" %in% sec(semtable(fit_ml, params = c("loadings", "rsquare"))))
  expect_true("{R2}" %in% sec(semtable(fit_ml, params = "all")))
  expect_false("{R2}" %in% sec(semtable(fit_ml, params = "loadings")))
})

test_that("multiple models and groups create spanners", {
  tab <- semtable(Configural = fit_cfg, Metric = fit_met, params = "loadings")
  expect_length(tab$header, 3)
  expect_equal(tab$ncol, 1 + 2 * 2 * 2)
  expect_equal(tab$header[[1]]$cells[[1]]$text, "Configural")
  expect_equal(tab$header[[2]]$cells[[2]]$text, "Grant-White")
  # fit rows span both groups of a model
  fitrow <- Filter(function(r) r$type == "fit" && r$label == "CFI", tab$body)[[1]]
  expect_equal(vapply(fitrow$cells, `[[`, 1L, "span"), c(4L, 4L))
})

test_that("groups can be subset", {
  tab <- semtable(fit_cfg, groups = "Pasteur", params = "loadings")
  expect_equal(tab$ncol, 3)
  expect_error(semtable(fit_cfg, groups = "Nowhere"), "None of the requested groups")
})

test_that("cell contents respect options", {
  tab <- semtable(fit_ml, params = "loadings", columns = "est_se", fit = NULL,
                  labels = c(x2 = "Cubes"))
  df <- as.data.frame(tab)
  x2 <- df[trimws(df[[1]]) == "Cubes", 2]
  expect_match(x2, "^0\\.55\\*\\*\\* \\(0\\.10\\)$")
  x1 <- df[trimws(df[[1]]) == "x1", 2]
  expect_equal(x1, "1.00+")
  tab2 <- semtable(fit_ml, params = "loadings", fixed_mark = NULL, fit = NULL)
  expect_false(any(trimws(as.data.frame(tab2)[[1]]) == "x1"))
  tab3 <- semtable(fit_ml, params = "loadings", stars = NULL, fit = NULL)
  expect_false(any(grepl("\\*", as.data.frame(tab3)[[2]])))
})

test_that("models with different parameters line up by name", {
  tab <- semtable(fit_ml, fit_sem, params = c("loadings", "regressions"), fit = NULL)
  df <- as.data.frame(tab)
  expect_true(all(c("x1", "y1") %in% trimws(df[[1]])))
  row_y1 <- df[trimws(df[[1]]) == "y1", ]
  expect_equal(row_y1[[2]], "")      # fit_ml has no y1
  expect_false(row_y1[[4]] == "")
})

test_that("categorical tables show thresholds and robust note", {
  tab <- semtable(fit_cat, params = c("loadings", "thresholds"))
  types <- vapply(tab$body, `[[`, "", "label")
  expect_true("Thresholds" %in% types)
  expect_true(any(grepl("robust", tab$notes)))
  expect_true(any(grepl("WLSMV", tab$notes)))
})

test_that("argument checks give clear errors", {
  expect_error(semtable(fit_ml, model_names = c("a", "b")), "model_names")
  expect_error(semtable(fit_ml, params = "loads"), "Unknown parameter type")
  expect_error(semtable(fit_ml, stars = c(0.05)), "named numeric")
})

test_that("compare_fit orders models and matches lavTestLRT", {
  cmp <- compare_fit(Scalar = fit_sca, Configural = fit_cfg, Metric = fit_met)
  expect_equal(cmp$meta$models, c("Configural", "Metric", "Scalar"))
  lrt <- lavaan::lavTestLRT(fit_cfg, fit_met, fit_sca)
  df <- as.data.frame(cmp)
  dchi <- as.numeric(sub("\\*+$", "", df[[grep("Chi|χ", names(df))[2]]][2:3]))
  expect_equal(dchi, round(lrt[["Chisq diff"]][2:3], 2), tolerance = 0.006)
  dcfi <- as.numeric(df[[grep("CFI", names(df))[2]]][2])
  expect_equal(dcfi, round(lavaan::fitMeasures(fit_met, "cfi") - lavaan::fitMeasures(fit_cfg, "cfi"), 3),
               ignore_attr = TRUE, tolerance = 0.0011)
})

test_that("compare_fit handles categorical and non-nested cases", {
  cmp <- compare_fit(fit_cat, fit_cat2)
  expect_true(any(grepl("scaled difference", cmp$notes)))
  cmp2 <- compare_fit(fit_ml, fit_mlr, nested = FALSE)
  expect_equal(cmp2$ncol, 1 + 5 + 2)
})

test_that("the significance note appears only when a star is shown", {
  expect_true(any(grepl("p < .05", semtable(fit_ml)$notes, fixed = TRUE)))
  # stars switched off
  expect_false(any(grepl("p < ", semtable(fit_ml, stars = NULL)$notes, fixed = TRUE)))
  # only columns without stars
  expect_false(any(grepl("p < ", semtable(fit_ml, columns = c("se", "z"), fit = NULL)$notes,
                         fixed = TRUE)))
  # rows that never carry stars (R-squared)
  ns <- semtable(fit_ml, params = "rsquare", fit = NULL)
  expect_false(any(grepl("p < ", ns$notes, fixed = TRUE)))
  # compare_fit: stars from the chi-square tests
  expect_true(any(grepl("p < ", compare_fit(fit_cfg, fit_met)$notes, fixed = TRUE)))
  nf <- compare_fit(fit_cfg, fit_met, indices = c("cfi", "rmsea"), nested = FALSE)
  expect_false(any(grepl("p < ", nf$notes, fixed = TRUE)))
})

test_that("compare_fit names models for lavaan and skips tests across different variables", {
  d <- lavaan::HolzingerSwineford1939
  full <- lavaan::sem("x1 ~ x2 + x3", data = d)
  part <- lavaan::sem("x1 ~ x2", data = d)
  expect_silent(cf <- compare_fit(Full = full, Reduced = part))
  expect_true(any(grepl("different observed variables", cf$notes)))
  expect_false(any(grepl("Difference tests compare", cf$notes)))
  # nested models still get the test, with no warnings
  H <- "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6"
  c1 <- lavaan::cfa(H, data = d, group = "school")
  m1 <- lavaan::cfa(H, data = d, group = "school", group.equal = "loadings")
  expect_silent(cf2 <- compare_fit(Configural = c1, Metric = m1))
  expect_true(any(grepl("Difference tests compare", cf2$notes)))
  # lavaan's own messages carry the names given here, not deparsed models
  same <- lavaan::sem("x1 ~ x2 + x3", data = d, se = "robust.sem")
  w <- character()
  withCallingHandlers(compare_fit(A = full, B = same),
                      warning = function(cnd) { w <<- c(w, conditionMessage(cnd)); invokeRestart("muffleWarning") })
  expect_false(any(grepl("new\\(|lavaan::lavaan\\(", w)))
})

test_that("non-default standard errors are named in the estimator note", {
  d <- lavaan::HolzingerSwineford1939
  m <- "visual =~ x1 + x2 + x3 + x4"
  expect_true("Estimator: ML." %in% semtable(lavaan::cfa(m, data = d))$notes)
  expect_true("Estimator: ML with robust (sandwich) standard errors." %in%
                semtable(lavaan::cfa(m, data = d, se = "robust.sem"))$notes)
  expect_true("Estimator: ML with robust (Huber-White) standard errors." %in%
                semtable(lavaan::cfa(m, data = d, se = "robust.huber.white"))$notes)
  # MLR implies Huber-White SEs: no extra words
  expect_true("Estimator: MLR." %in% semtable(lavaan::cfa(m, data = d, estimator = "MLR"))$notes)
  b <- withr::with_seed(1693, suppressWarnings(lavaan::cfa(m, data = d, se = "bootstrap", bootstrap = 25)))
  bn <- suppressWarnings(semtable(b)$notes)             # few draws: percentile-CI warnings
  expect_true(any(grepl("^Estimator: ML with bootstrap standard errors \\(\\d+ draws\\)\\.$", bn)))
  two <- semtable(A = lavaan::cfa(m, data = d), B = lavaan::cfa(m, data = d, se = "robust.sem"))
  expect_true("Estimators: A = ML; B = ML with robust (sandwich) standard errors." %in% two$notes)
})

test_that("saturated models are flagged when fit is shown", {
  d <- lavaan::HolzingerSwineford1939
  sat <- lavaan::sem("x1 ~ x2 + x3", data = d)
  note <- "Saturated model: df = 0, so {chi2} and the fit indices are not informative."
  expect_true(note %in% semtable(sat)$notes)
  expect_false(note %in% semtable(sat, fit = NULL)$notes)
  expect_false(any(grepl("Saturated", semtable(lavaan::cfa("visual =~ x1 + x2 + x3 + x4", data = d))$notes)))
  two <- semtable(Full = lavaan::cfa("visual =~ x1 + x2 + x3 + x4", data = d), Path = sat)
  expect_true(any(grepl("^Saturated model \\(Path\\): df = 0", two$notes)))
  cf <- suppressWarnings(compare_fit(A = sat, B = lavaan::sem("x1 ~ x2 + x3", data = d, meanstructure = TRUE)))
  expect_true(any(grepl("^Saturated models \\(A, B\\)", cf$notes)))
})

test_that("lavaan difference tests carry the table's names whatever lavaan calls the argument", {
  d <- lavaan::HolzingerSwineford1939
  a <- lavaan::sem("x1 ~ x2 + x3", data = d)
  b <- lavaan::sem("x1 ~ x2", data = d)
  r1 <- suppressWarnings(lavaan_lrt(list(a, b), c("Full model", "Reduced"), "default"))
  # the route used when lavaan has neither model.names nor model_names
  r2 <- suppressWarnings(lavaan_lrt_symbols(list(a, b), c("Full model", "Reduced"), "default"))
  expect_setequal(rownames(r1), c("Full model", "Reduced"))
  expect_setequal(rownames(r2), c("Full model", "Reduced"))
  expect_equal(r1[["Chisq diff"]], r2[["Chisq diff"]])
})

## ---- fixes from the lavaan-book check ------------------------------------------

test_that("models fitted with se = 'none' and test = 'none' give tables", {
  f <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939,
                   se = "none", test = "none")
  tab <- semtable(f)
  types <- vapply(tab$body, `[[`, "", "type")
  expect_false(any(types == "fit"))                    # no fit block
  df <- as.data.frame(tab)
  expect_true(all(df[[3]] == ""))                      # SE column blank
  expect_true(any(grepl("No {chi2} or fit indices: fitted with test = \"none\"", tab$notes, fixed = TRUE)))
  expect_true(any(grepl("no standard errors", tab$notes)))
  cf <- compare_fit(f)
  expect_length(cf$body, 1L)
  expect_true(all(vapply(cf$body[[1]]$cells, `[[`, "", "text") == ""))
  expect_true(any(grepl("fitted with test = \"none\"", cf$notes, fixed = TRUE)))
  # mixed with an ordinary model: rows blank only for that model, no test
  g <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  cf2 <- compare_fit(None = f, ML = g)
  expect_null(cf2$meta$lrt)
  expect_true(any(grepl("No {chi2} or fit indices for None", cf2$notes, fixed = TRUE)))
})

test_that("no R-squared warning for a model without dependent variables", {
  b <- lavaan::sem("t1 ~~ t2 + t3", data = lavaan::Demo.growth)
  expect_no_warning(semtable(b))
  expect_no_warning(semtable(b, rsquare = TRUE))
})

test_that("an efaList is expanded into one model per factor count", {
  e <- lavaan::efa(data = lavaan::HolzingerSwineford1939[, paste0("x", 1:9)], nfactors = 1:3)
  tab <- semtable(e, params = "loadings", fit = NULL)
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("1 factor", "2 factors", "3 factors"))
  cf <- compare_fit(EFA = e)
  expect_setequal(cf$meta$models, c("EFA: 1 factor", "EFA: 2 factors", "EFA: 3 factors"))
  expect_false(is.null(cf$meta$lrt))
})

test_that("compare_fit() skips difference tests for different data or mixed scaling", {
  HS <- lavaan::HolzingerSwineford1939
  a <- lavaan::sem("x1 ~ x2 + x3", data = HS)
  z <- lavaan::sem("x1 ~ x2 + x3", data = as.data.frame(scale(HS[, c("x1", "x2", "x3")])))
  cf <- compare_fit(Raw = a, Z = z)
  expect_null(cf$meta$lrt)
  expect_true(any(grepl("fitted to different data", cf$notes)))
  m <- "visual =~ x1 + x2 + x3"
  ml <- lavaan::cfa(m, data = HS); mlm <- lavaan::cfa(m, data = HS, estimator = "MLM")
  expect_no_warning(cf2 <- compare_fit(ML = ml, MLM = mlm))
  expect_null(cf2$meta$lrt)
  expect_true(any(grepl("mix scaled and unscaled", cf2$notes)))
  expect_false(any(grepl("is the scaled difference test", cf2$notes)))
  # nested models on the same data still get the test
  f1 <- lavaan::cfa("visual =~ x1 + b2*x2 + b3*x3", data = HS)
  f0 <- lavaan::cfa("visual =~ x1 + b*x2 + b*x3", data = HS)
  expect_false(is.null(compare_fit(f0, f1)$meta$lrt))
})

test_that("difference-test methods get readable names in the note", {
  expect_equal(semtabler:::lrt_method_label("satorra.2000"), "Satorra 2000")
  expect_equal(semtabler:::lrt_method_label("satorra.bentler.2001"), "Satorra-Bentler 2001")
  expect_equal(semtabler:::lrt_method_label("satorra.bentler.2010"), "Satorra-Bentler 2010")
  HS <- lavaan::HolzingerSwineford1939
  f1 <- lavaan::cfa("visual =~ x1 + b2*x2 + b3*x3", data = HS, estimator = "MLM")
  f0 <- lavaan::cfa("visual =~ x1 + b*x2 + b*x3", data = HS, estimator = "MLM")
  cf <- compare_fit(f0, f1, method = "satorra.2000")
  expect_true(any(grepl("(Satorra 2000)", cf$notes, fixed = TRUE)))
  expect_false(any(grepl("satorra.2000", cf$notes, fixed = TRUE)))
})
