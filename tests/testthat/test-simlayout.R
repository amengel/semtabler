mc <- readRDS(test_path("fixtures", "mplus_montecarlo.rds"))$ex12_1
shift <- function(m, by) {
  m$parameters$unstandardized$average <- m$parameters$unstandardized$average + by
  m
}
sims <- list(n500 = list(A = mc, B = shift(mc, 0.05), C = shift(mc, 0.02)),
             n250 = list(A = shift(mc, 0.01), B = shift(mc, 0.10), C = shift(mc, 0.03)))

test_that("layout = 'conditions' puts models in rows and conditions in columns", {
  tab <- sim_semtable(sims, layout = "conditions", params = "loadings",
                   stats = c("average", "coverage"), fit = NULL)
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("n500", "n250"))
  sections <- vapply(Filter(function(r) r$type == "section", tab$body), `[[`, "", "label")
  expect_equal(sections, c("A", "B", "C"))
  df <- as.data.frame(tab)
  # model B, Y2: average in n500 = 1.0028 + .05, in n250 = 1.0028 + .10
  b <- which(trimws(df[[1]]) == "B")
  y2 <- which(trimws(df[[1]]) == "Y2")
  row <- df[y2[y2 > b][1], ]
  expect_equal(unname(unlist(row[c(2, 4)])), c("1.053", "1.103"))
  expect_equal(tab$meta$layout, "conditions")
})

test_that("layout = 'grid' shows one statistic: parameter blocks, condition rows, model columns", {
  expect_error(sim_semtable(sims, layout = "grid"), "one statistic")
  tab <- sim_semtable(sims, layout = "grid", stats = "average", params = "loadings",
                   fit = c("reps", "cfi"))
  expect_equal(vapply(tab$header[[1]]$cells, `[[`, "", "text"), c("A", "B", "C"))
  df <- as.data.frame(tab)
  y2 <- which(trimws(df[[1]]) == "Y2")
  rows <- df[y2 + 1:2, ]
  expect_equal(trimws(rows[[1]]), c("n500", "n250"))
  expect_equal(rows[[3]], c("1.053", "1.103"))
  expect_true("Model fit" %in% trimws(df[[1]]))
  expect_true(any(grepl("^Cells show", tab$notes)))
})

test_that("sim_long returns one row per condition, model, parameter and statistic", {
  l <- sim_long(sims, params = "loadings", stats = c("average", "coverage"))
  expect_s3_class(l, "tbl_df")
  expect_equal(levels(l$model), c("A", "B", "C"))
  expect_equal(levels(l$condition), c("n500", "n250"))
  nfree <- sum(sim_params(mc)$param_type == "loadings" & !sim_params(mc)$fixed)
  expect_equal(nrow(l), 2 * 3 * nfree * 2)
  v <- l$value[l$condition == "n250" & l$model == "B" & l$rhs == "Y2" & l$stat == "average"]
  expect_equal(v, 1.0028 + 0.10)
  f <- sim_long(sims, what = "fit", fit = c("reps", "cfi"))
  expect_true(all(c("condition", "model", "index", "mean", "sd") %in% names(f)))
  expect_equal(nrow(f), 2 * 3 * 2)
})

test_that("wide tables are split by column block", {
  tab <- sim_semtable(sims, params = "loadings", fit = NULL)     # 9 statistics x 3 models
  parts <- split_semtable(tab, max_width = 6.5, font_pt = 10)
  expect_gt(length(parts), 1)
  expect_equal(sum(vapply(parts, function(p) p$ncol - 1L, integer(1))), tab$ncol - 1L)
  expect_true(all((vapply(parts, function(p) p$ncol - 1L, integer(1)) %% 9) == 0))
  expect_match(parts[[2]]$title %||% "", "continued|^$")
  expect_length(parts[[1]]$notes, 0)
  expect_identical(parts[[length(parts)]]$notes, tab$notes)
  fixed <- split_semtable(tab, blocks_per_part = 1)
  expect_length(fixed, 3)
  # rows empty in a part are dropped (only model B has a column here)
  sparse <- sim_semtable(list(c = list(A = mc, B = mc)), params = "loadings", stats = "average", fit = NULL)
  sparse$body[[3]]$cells[[1]]$text <- ""
  p1 <- split_semtable(sparse, blocks_per_part = 1)[[1]]
  expect_lt(length(p1$body), length(sparse$body))
})

test_that("as_latex chooses portrait, landscape or parts", {
  narrow <- sim_semtable(sims, params = "loadings", stats = "average", fit = NULL, models = "A")
  l1 <- as_latex(narrow)
  expect_false(attr(l1, "landscape"))
  expect_false(grepl("landscape", l1, fixed = TRUE))
  wide <- sim_semtable(sims, params = "loadings", fit = NULL)
  l2 <- as_latex(wide)
  expect_true(attr(l2, "landscape"))
  expect_match(l2, "\\begin{landscape}", fixed = TRUE)
  expect_gt(attr(l2, "parts"), 1)
  expect_equal(lengths(regmatches(l2, gregexpr("\\begin{tabular}", l2, fixed = TRUE))), attr(l2, "parts"))
  l3 <- as_latex(wide, landscape = FALSE, split = FALSE)
  expect_false(grepl("landscape", l3, fixed = TRUE))
  expect_equal(lengths(regmatches(l3, gregexpr("\\begin{tabular}", l3, fixed = TRUE))), 1)
  l4 <- as_latex(wide, split = 1)
  expect_equal(attr(l4, "parts"), 3)
  # an explicit size keeps the old single-table behavior
  l5 <- as_latex(wide, size = "\\small")
  expect_false(grepl("landscape", l5, fixed = TRUE))
})

test_that("Word output puts wide tables on landscape pages in parts", {
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  wide <- sim_semtable(sims, params = "loadings", fit = NULL)
  plan <- semtabler:::word_plan(wide)
  expect_true(plan$landscape)
  expect_gt(length(plan$tables), 1)
  f <- withr::local_tempfile(fileext = ".docx")
  save_semtable(wide, f)
  xml <- {
    d <- withr::local_tempdir()
    utils::unzip(f, exdir = d)
    paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE), collapse = "")
  }
  expect_match(xml, 'w:orient="landscape"', fixed = TRUE)
  expect_equal(lengths(regmatches(xml, gregexpr("<w:tbl[ >]", xml))), length(plan$tables))
})
