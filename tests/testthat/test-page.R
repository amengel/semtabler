mi_fits <- function() {
  HS <- "visual =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed =~ x7 + x8 + x9"
  d <- lavaan::HolzingerSwineford1939
  list(c = lavaan::cfa(HS, data = d, group = "school"),
       m = lavaan::cfa(HS, data = d, group = "school", group.equal = "loadings"),
       s = lavaan::cfa(HS, data = d, group = "school", group.equal = c("loadings", "intercepts")))
}

test_that("a short, wide fit comparison stays portrait in a smaller font with a shrink guard", {
  f <- mi_fits()
  cf <- compare_fit(Configural = f$c, Metric = f$m, Scalar = f$s)
  tex <- as_latex(cf)
  expect_false(attr(tex, "landscape"))
  expect_equal(attr(tex, "parts"), 1L)
  expect_true(attr(tex, "font") < 10)
  expect_match(tex, "\\ifdim\\wd0>\\linewidth\\resizebox{\\linewidth}{!}{\\usebox0}", fixed = TRUE)
  # a table that fits is left at full size
  t1 <- semtable(Configural = f$c, Metric = f$m, params = c("loadings", "latent_covariances"))
  expect_equal(attr(as_latex(t1), "font"), 10)
  # a manual size or resize keeps the old single-table output, without the guard
  expect_false(grepl("usebox0", as_latex(cf, size = "\\small"), fixed = TRUE))
})

test_that("width estimate is close to LaTeX's measured width", {
  f <- mi_fits()
  cf <- compare_fit(Configural = f$c, Metric = f$m, Scalar = f$s)
  # measured with pdflatex (article, booktabs): 503.97pt = 6.97in at 10pt
  expect_lt(abs(semtabler:::table_width_in(cf, 10) - 6.97), 0.25)
})

test_that("Word tables fit the page, keep fitted column widths and rule the note", {
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  f <- mi_fits()
  cf <- compare_fit(Configural = f$c, Metric = f$m, Scalar = f$s)
  plan <- semtabler:::word_plan(cf)
  expect_false(plan$landscape)
  expect_lte(semtabler:::ft_width(plan$tables[[1]]), 6.25)
  knit <- semtabler:::word_plan(cf, landscape = FALSE)
  expect_lte(semtabler:::ft_width(knit$tables[[1]]), 6.25)

  file <- withr::local_tempfile(fileext = ".docx")
  save_semtable(cf, file)
  d <- withr::local_tempdir()
  utils::unzip(file, exdir = d)
  xml <- paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE), collapse = "")
  cols <- as.numeric(regmatches(xml, gregexpr('(?<=<w:gridCol w:w=")[0-9]+', xml, perl = TRUE))[[1]])
  expect_false(all(cols == 1080))                  # not flextable's default 0.75in
  expect_lte(sum(cols) / 1440, 6.25 + 0.01)
  expect_match(xml, 'w:type="fixed"', fixed = TRUE)
  # last row (the note) has a bottom rule
  rows <- regmatches(xml, gregexpr("<w:tr[ >].*?</w:tr>", xml, perl = TRUE))[[1]]
  last <- rows[length(rows)]
  expect_match(last, "Note.", fixed = TRUE)
  expect_match(last, "<w:bottom w:val=\"single\"", fixed = TRUE)
})
