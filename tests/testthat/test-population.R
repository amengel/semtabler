test_that("the MODEL command's * and @ values define population values", {
  keys <- semtabler:::mplus_defined_params(c(
    "  t1 BY y1*0.3244 y2*-0.4156;", "  m BY y1-y3*0.5632 (lm);", "  t1@1 t2@1;",
    "  t1 WITH t2*0.9500;", "  y4;", "  [y1*0 y2];", "  [u1$1*0.5];", "  f ON x1* .3 x2;",
    "  y5-y6*.5;", "  i s | y1@0 y2@1;  ! a comment with BY in it"))
  expect_true(all(c("T1.BY|Y1", "T1.BY|Y2", "M.BY|Y1", "M.BY|Y2", "M.BY|Y3",
                    "VARIANCES|T1", "T1.WITH|T2", "T2.WITH|T1", "INTERCEPTS|Y1",
                    "MEANS|Y1", "THRESHOLDS|U1$1", "F.ON|X1",
                    "RESIDUAL.VARIANCES|Y5", "RESIDUAL.VARIANCES|Y6",
                    "I.||Y1", "S.||Y2") %in% keys))
  expect_false(any(c("INTERCEPTS|Y2", "F.ON|X2", "RESIDUAL.VARIANCES|Y4") %in% keys))
  expect_null(semtabler:::mplus_defined_params(NULL))
  expect_equal(semtabler:::expand_mplus_range("y2-y4"), c("Y2", "Y3", "Y4"))
})

test_that("population values Mplus filled in are marked and explained", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  p <- sim_params(mc)
  expect_true(all(p$pop_defined[p$param_type == "loadings"]))
  expect_false(any(p$pop_defined[p$param_type == "intercepts"]))
  tab <- sim_semtable(list(c = list(A = mc)), params = c("loadings", "intercepts"),
                      stats = c("population", "average", "rel_bias", "coverage"), fit = NULL)
  df <- as.data.frame(tab)
  y1 <- which(trimws(df[[1]]) == "Y1")
  expect_match(df[y1, 2], "†$")
  expect_false(grepl("†", df[which(trimws(df[[1]]) == "Y2")[1], 2]))   # loading: defined
  expect_true(any(grepl("Pop. = population value given in the analysis model", tab$notes)))
  expect_true(any(grepl("so Rel. bias and 95% cov. are not interpretable", tab$notes)))
  # the mark moves to the first population-based statistic shown
  t2 <- sim_semtable(list(c = list(A = mc)), params = "intercepts",
                     stats = c("average", "coverage"), fit = NULL)
  expect_match(as.data.frame(t2)[3, 3], "†$")
  # no population-based statistic, no mark and no note
  t3 <- sim_semtable(list(c = list(A = mc)), params = "intercepts", stats = c("average", "sd"), fit = NULL)
  expect_false(any(grepl("†", unlist(as.data.frame(t3)))))
  expect_false(any(grepl("default starting value", t3$notes)))
  # without the input there is nothing to mark
  mc$input$model <- NULL
  expect_true(all(is.na(sim_params(mc)$pop_defined)))
  expect_true("pop_defined" %in% names(sim_long(list(c = list(A = mc)))))
})
