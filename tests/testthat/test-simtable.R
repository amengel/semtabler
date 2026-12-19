mc <- readRDS(test_path("fixtures", "mplus_montecarlo.rds"))$ex12_1

# a second model and condition derived from UG example 12.1
shifted <- function(m, by) {
  m$parameters$unstandardized$average <- m$parameters$unstandardized$average + by
  m$summaries$CFI_Mean <- m$summaries$CFI_Mean - by
  m
}
sims <- list(n500 = list(A = mc, B = shifted(mc, 0.05)),
             n250 = list(A = shifted(mc, 0.01), B = shifted(mc, 0.10)))

test_that("sim_params computes performance measures", {
  p <- sim_params(mc)
  y2 <- p[p$param_type == "loadings" & p$rhs == "Y2", ]
  expect_equal(y2$population, 1)
  expect_equal(y2$average, 1.0028)                  # as printed in ex12.1.out
  expect_equal(y2$rel_bias, 0.0028, tolerance = 1e-10)
  expect_equal(y2$se_sd, 0.0622 / 0.0663)
  expect_equal(y2$coverage, 0.94)
  y1 <- p[p$param_type == "loadings" & p$rhs == "Y1", ]
  expect_true(y1$fixed)
  int <- p[p$param_type == "intercepts" & p$lhs == "Y1", ]
  expect_true(is.na(int$rel_bias))                  # population 0
  expect_equal(sum(p$param_type == "regressions"), 2)
})

test_that("sim_semtable puts conditions in rows and models in columns", {
  tab <- sim_semtable(sims, params = c("loadings", "regressions"),
                   stats = c("population", "average", "coverage"))
  expect_s3_class(tab, "semtabler_sim")
  expect_equal(tab$ncol, 1 + 3 * 2)
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("A", "B"))
  sections <- vapply(Filter(function(r) r$type == "section", tab$body), `[[`, "", "label")
  expect_equal(sections, c("n500", "n250"))
  df <- as.data.frame(tab)
  y2 <- df[trimws(df[[1]]) == "Y2", ]
  expect_equal(y2[1, 3], "1.003")
  expect_equal(y2[1, 6], "1.053")                    # model B = shifted by .05
  expect_false(any(trimws(df[[1]]) == "Y1"))         # fixed loading omitted
  expect_true("Model fit" %in% trimws(df[[1]]))
  reps <- df[trimws(df[[1]]) == "Replications", ]
  expect_equal(reps[1, 2], "500")
})

test_that("selection, relabeling and options work", {
  tab <- sim_semtable(sims, models = "B", conditions = "n250",
                   condition_labels = c(n250 = "N = 250"), model_labels = c(B = "Misspecified"),
                   params = "loadings", stats = "rel_bias", fit = NULL, fixed = TRUE)
  expect_equal(tab$ncol, 2)
  expect_equal(tab$body[[1]]$label, "N = 250")
  df <- as.data.frame(tab)
  expect_true(any(trimws(df[[1]]) == "Y1"))          # fixed shown
  expect_error(sim_semtable(sims, models = "Z"), "Unknown model")
  expect_error(sim_semtable(sims, stats = "nope"))
})

test_that("mplus.model.list from a recursive read is split by folder", {
  lst <- structure(list(`sims/c1/m1.out` = mc, `sims/c1/m2.out` = mc,
                        `sims/c2/m1.out` = mc), class = c("mplus.model.list", "list"))
  tab <- sim_semtable(lst, params = "loadings", stats = "average", fit = NULL)
  expect_equal(tab$meta$conditions, c("c1", "c2"))
  expect_equal(tab$meta$models, c("m1", "m2"))
})

test_that("Monte Carlo output is routed to sim_semtable and vice versa", {
  expect_error(semtable(mc), "sim_semtable")
  fx <- readRDS(test_path("fixtures", "mplus_imitation.rds"))
  expect_error(sim_semtable(list(c1 = list(a = fx$ex5_1))), "not Monte Carlo")
})

test_that("simulation tables render in every format", {
  tab <- sim_semtable(sims, params = "loadings", stats = c("average", "coverage"))
  expect_match(as_html(tab), "colspan=\"2\"", fixed = TRUE)
  expect_match(as_latex(tab), "\\cmidrule", fixed = TRUE)
  expect_match(as_markdown(tab), "Avg.", fixed = TRUE)
})

test_that("conditions and models come from file paths, not mangled list names", {
  mc <- readRDS(test_path("fixtures", "mplus_real_mc.rds"))$usersguide$ex12.1
  base <- "X.Users.me.Dropbox.Balanced.Scales.Output.one_s60_n1000_high_balanced"
  a <- mc; b <- mc
  attr(a, "filename") <- NULL; attr(b, "filename") <- NULL
  a$summaries$Filename <- NULL; b$summaries$Filename <- NULL
  lst <- structure(list(a, b), names = paste0(base, c(".m1", ".m2")),
                   class = c("mplus.model.list", "list"))
  s <- semtabler:::sim_structure(lst)
  expect_equal(names(s), "one_s60_n1000_high_balanced")
  expect_equal(names(s[[1]]), c("m1", "m2"))
  # the filename attribute wins when present
  attr(lst[[1]], "filename") <- "/x/cond_a/gen.out"
  attr(lst[[2]], "filename") <- "/x/cond_a/m1.out"
  s2 <- semtabler:::sim_structure(lst)
  expect_equal(names(s2), "cond_a")
  expect_equal(names(s2[[1]]), c("gen", "m1"))
})
