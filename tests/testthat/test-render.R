tab <- semtable(Configural = fit_cfg, Metric = fit_met,
                params = c("loadings", "latent_covariances"),
                labels = c(x1 = "x_1 & more"), title = "A title")

test_that("HTML has spans, symbols and escaping", {
  h <- as_html(tab)
  expect_match(h, "<table", fixed = TRUE)
  expect_match(h, 'colspan="4"', fixed = TRUE)
  expect_match(h, "&chi;<sup>2</sup>", fixed = TRUE)
  expect_match(h, "x_1 &amp; more", fixed = TRUE)
})

test_that("LaTeX is escaped and uses booktabs", {
  l <- as_latex(tab, label = "tab:inv")
  expect_match(l, "\\toprule", fixed = TRUE)
  expect_match(l, "\\cmidrule(lr){2-5}", fixed = TRUE)
  expect_match(l, "x\\_1 \\& more", fixed = TRUE)
  expect_match(l, "$\\chi^2$", fixed = TRUE)
  expect_match(l, "\\label{tab:inv}", fixed = TRUE)
  lt <- as_latex(tab, longtable = TRUE)
  expect_match(lt, "\\begin{longtable}", fixed = TRUE)
  expect_match(lt, "\\endhead", fixed = TRUE)
  expect_false(grepl("\\begin{table}", lt, fixed = TRUE))
})

test_that("Markdown is a valid pipe table with escaped stars", {
  m <- as_markdown(tab)
  lines <- strsplit(m, "\n")[[1]]
  pipe <- lines[grepl("^\\|", lines)]
  ncols <- vapply(gregexpr("(?<!\\\\)\\|", pipe, perl = TRUE), length, 1L)
  expect_true(all(ncols == ncols[1]))
  expect_match(m, "\\*\\*\\*", fixed = TRUE)
  expect_match(m, "Table: A title", fixed = TRUE)
})

test_that("tokens render per format", {
  expect_equal(semtabler:::mk("{chi2}", "latex"), "$\\chi^2$")
  expect_equal(semtabler:::mk("{Delta}df", "html"), "&Delta;df")
  expect_equal(semtabler:::mk("{R2}", "markdown"), paste0("R", intToUtf8(0xb2)))
  expect_equal(Encoding(semtabler:::mk("{chi2}", "markdown")), "UTF-8")
})

test_that("save_semtable writes every format", {
  dir <- withr::local_tempdir()
  for (ext in c("html", "tex", "md", "csv", "txt")) {
    f <- file.path(dir, paste0("t.", ext))
    save_semtable(tab, f)
    expect_true(file.exists(f))
    expect_gt(file.size(f), 100)
  }
  tex <- readLines(file.path(dir, "t.tex"))
  expect_true(any(grepl("begin{table}", tex, fixed = TRUE)))
  save_semtable(tab, file.path(dir, "s.tex"), standalone = TRUE)
  expect_true(any(grepl("documentclass", readLines(file.path(dir, "s.tex")), fixed = TRUE)))
  expect_error(save_semtable(tab, file.path(dir, "t.xyz")), "infer format")
})

test_that("Word output via flextable", {
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  ft <- flextable::as_flextable(tab)
  expect_s3_class(ft, "flextable")
  f <- withr::local_tempfile(fileext = ".docx")
  save_semtable(tab, f)
  expect_gt(file.size(f), 1000)
})

test_that("knit_print picks the right format", {
  skip_if_not_installed("knitr")
  withr::local_options(knitr.in.progress = TRUE)
  out <- withr::with_options(list(), {
    knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
    on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = NULL), add = TRUE)
    knitr::knit_print(tab)
  })
  expect_match(out, "{=html}", fixed = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = NULL), add = TRUE)
  out2 <- knitr::knit_print(tab)
  expect_match(out2, "\\toprule", fixed = TRUE)
  expect_match(out2, "```{=latex}", fixed = TRUE)     # raw block, not parsed as Markdown
  knitr::opts_knit$set(rmarkdown.pandoc.to = "gfm")
  out3 <- knitr::knit_print(tab)
  expect_match(out3, "| :--", fixed = TRUE)
})

test_that("LaTeX resize wraps the tabular", {
  l <- as_latex(tab, resize = TRUE)
  expect_match(l, "\\resizebox{\\linewidth}{!}{%", fixed = TRUE)
})
