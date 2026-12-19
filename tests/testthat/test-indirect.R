med_data <- function() {
  withr::with_seed(1693, {
    n <- 200
    X <- rnorm(n); M1 <- .5 * X + rnorm(n); M2 <- .4 * M1 + .2 * X + rnorm(n)
    Y <- .3 * M2 + .2 * M1 + .1 * X + rnorm(n)
    data.frame(X, M1, M2, Y, g = rep(c("A", "B"), n / 2))
  })
}
med_model <- "M1 ~ a1*X
M2 ~ a2*X + d*M1
Y ~ b1*M1 + b2*M2 + c*X
ind1 := a1*b1
ind2 := a2*b2
ind3 := a1*d*b2
total := c + a1*b1 + a2*b2 + a1*d*b2
diff := ind1 - ind2"

test_that("products of chained paths are indirect effects; other := stay defined", {
  fit <- lavaan::sem(med_model, data = med_data())
  p <- sem_params(fit)
  d <- p[p$op == ":=", ]
  expect_equal(d$param_type, c("indirect", "indirect", "indirect", "defined", "defined"))
  expect_equal(d$path[1:3], c("X\tM1\tY", "X\tM2\tY", "X\tM1\tM2\tY"))
  expect_true(all(is.na(d$path[4:5])))
  expect_true("indirect" %in% param_types)
})

test_that("`indirect` overrides detection", {
  fit <- lavaan::sem(med_model, data = med_data())
  p <- sem_params(fit, indirect = c("ind1", "total"))
  d <- p[p$op == ":=", ]
  expect_equal(d$param_type, c("indirect", "defined", "defined", "indirect", "defined"))
  expect_true(is.na(d$path[d$lhs == "total"]))
  expect_false(any(sem_params(fit, indirect = character())$param_type == "indirect"))
  expect_error(sem_params(fit, indirect = "nope"), "no defined")
})

test_that("semtable shows indirect effects with paths and a CI column", {
  fit <- lavaan::sem(med_model, data = med_data())
  tab <- semtable(fit, params = c("regressions", "indirect", "defined"), fit = NULL)
  df <- as.data.frame(tab)
  lab <- trimws(df[[1]])
  expect_true("Indirect effects" %in% lab)
  expect_true("Defined parameters" %in% lab)
  expect_equal(tab$ncol, 4L)                       # estimate, SE, CI
  arrows <- vapply(Filter(function(r) r$type == "data", tab$body), `[[`, "", "label")
  expect_true("X {to} M1 {to} M2 {to} Y" %in% arrows)
  i <- which(lab == "Indirect effects"); j <- which(lab == "Defined parameters")
  expect_true(all(grepl("^\\[", df[[4]][(i + 1):(j - 1)])))          # indirect rows: CI
  expect_true(all(df[[4]][-((i + 1):(j - 1))] == ""))                # others: blank
  expect_true(any(grepl("95% CI for indirect effects: delta method.", tab$notes, fixed = TRUE)))
  # the CI column is not added when columns are chosen
  expect_equal(semtable(fit, params = "indirect", columns = c("est", "se"), fit = NULL)$ncol, 3L)
  # an explicit "ci" fills every row and the note drops "for indirect effects"
  all_ci <- semtable(fit, params = c("regressions", "indirect"), columns = c("est", "ci"), fit = NULL)
  expect_true(any(grepl("^95% CI: delta method", all_ci$notes)))
  # labels and renderers
  rel <- semtable(fit, params = "indirect", fit = NULL, labels = c(X = "Treatment"))
  expect_match(as_html(rel), "Treatment &rarr; M1 &rarr; Y", fixed = TRUE)
  expect_match(as_latex(rel), "Treatment $\\rightarrow$ M1", fixed = TRUE)
})

test_that("bootstrap intervals are percentile by default and named in the note", {
  skip_on_cran()
  fit <- withr::with_seed(1693, lavaan::sem(med_model, data = med_data(),
                                            se = "bootstrap", bootstrap = 50))
  tab <- semtable(fit, params = "indirect", fit = NULL)
  expect_true(any(grepl("percentile bootstrap, 50 draws", tab$notes)))
  p <- sem_params(fit); pb <- suppressWarnings(sem_params(fit, boot_ci = "bca.simple"))  # few draws
  i <- p$lhs == "ind1"
  ref <- lavaan::parameterEstimates(fit, boot.ci.type = "perc")
  expect_equal(p$ci_lower[i], ref$ci.lower[ref$lhs == "ind1"])
  expect_false(isTRUE(all.equal(p$ci_lower[i], pb$ci_lower[i])))
  bca <- suppressWarnings(semtable(fit, params = "indirect", fit = NULL, boot_ci = "bca.simple"))
  expect_true(any(grepl("bias-corrected bootstrap", bca$notes)))
  st <- semtable(fit, params = "indirect", fit = NULL, standardized = "std.all")
  expect_true(any(grepl("delta method", st$notes)))
})

test_that("group-specific indirect effects sit under their own group", {
  mg <- "M1 ~ c(a1, a2)*X
  Y ~ c(b1, b2)*M1 + X
  indA := a1*b1
  indB := a2*b2"
  fit <- lavaan::sem(mg, data = med_data(), group = "g")
  p <- sem_params(fit)
  d <- p[p$op == ":=", ]
  expect_equal(d$group, c(1L, 2L))
  tab <- semtable(fit, params = "indirect", fit = NULL)
  df <- as.data.frame(tab)
  row <- df[trimws(df[[1]]) == "X → M1 → Y" | grepl("M1", df[[1]]), ]
  expect_equal(nrow(row), 1L)
  expect_true(nzchar(row[[2]]) && nzchar(row[[5]]))
})

test_that("CI bounds just below zero keep their sign", {
  expect_equal(semtabler:::fmt_num(c(-0.0026, 0.004, -0.5), 2, keep_sign = TRUE),
               c("-0.00", "0.00", "-0.50"))
  expect_equal(semtabler:::fmt_num(-0.0026, 2), "0.00")
  row <- data.frame(param_type = "indirect", est = 0.04, se = 0.02, z = 2, pvalue = 0.06,
                    ci_lower = -0.0026, ci_upper = 0.087, std_all = NA, fixed = FALSE)
  expect_equal(semtabler:::format_cells(row, "ci", 2, NULL, "+"), "[-0.00, 0.09]")
})

real <- readRDS(test_path("fixtures", "mplus_real.rds"))

test_that("Mplus MODEL INDIRECT: specific effects with bootstrap CIs (UG ex3.16)", {
  p <- sem_params(real$ex3.16)
  ind <- p[p$param_type == "indirect", ]
  expect_equal(ind$path, c("X1\tY1\tY3", "X1\tY2\tY3"))
  expect_equal(ind$est, c(0.503, 2.188))
  expect_equal(ind$se, c(0.030, 0.065))
  expect_equal(ind$ci_lower, c(0.445, 2.054))          # Lower 2.5% as printed
  expect_equal(ind$ci_upper, c(0.558, 2.310))
  p90 <- sem_params(real$ex3.16, level = 0.90)
  expect_equal(p90$ci_lower[p90$param_type == "indirect"], c(0.452, 2.075))
  tab <- semtable(real$ex3.16, params = "indirect", fit = NULL)
  lab <- vapply(Filter(function(r) r$type == "data", tab$body), `[[`, "", "label")
  expect_equal(lab, c("X1 {to} Y1 {to} Y3", "X1 {to} Y2 {to} Y3"))
  expect_true(any(grepl("percentile bootstrap, 1,000 draws, as printed by Mplus", tab$notes)))
  # the total indirect effect ("Sum of indirect") is not shown
  expect_equal(nrow(ind), 2L)
})

test_that("Mplus single-path indirect effect takes its mediator from the IND statement (UG ex5.12)", {
  p <- sem_params(real$ex5.12)
  ind <- p[p$param_type == "indirect", ]
  expect_equal(nrow(ind), 1L)
  expect_equal(ind$path, "F1\tF3\tF4")
  expect_equal(ind$est, 0.266)
  expect_equal(ind$ci_lower, 0.266 - qnorm(0.975) * 0.043)
  tab <- semtable(real$ex5.12, params = "indirect", fit = NULL)
  expect_true(any(grepl("95% CI for indirect effects: delta method.", tab$notes, fixed = TRUE)))
  # without the IND statement the row falls back to "F1 to F4"
  m <- real$ex5.12
  m$input$model.indirect <- NULL
  q <- sem_params(m)
  expect_equal(q$lhs[q$param_type == "indirect"], "F1 to F4")
  expect_true(is.na(q$path[q$param_type == "indirect"]))
})

test_that("Mplus models without MODEL INDIRECT are unchanged", {
  p <- sem_params(real$ex5.11)
  expect_false(any(p$param_type == "indirect"))
  expect_true("path" %in% names(p))
})
