#' @export
format.semtabler <- function(x, ...) as_text(x, ...)

#' @export
print.semtabler <- function(x, ...) {
  cat(as_text(x), "\n", sep = "")
  invisible(x)
}

#' @export
print.semtabler_html <- function(x, ...) { cat(x, "\n", sep = ""); invisible(x) }
#' @export
print.semtabler_latex <- function(x, ...) { cat(x, "\n", sep = ""); invisible(x) }
#' @export
print.semtabler_markdown <- function(x, ...) { cat(x, "\n", sep = ""); invisible(x) }

#' Save a semtabler table to a file
#'
#' The format is taken from the file extension unless given:
#'
#' * `.html` / `.htm`: a complete HTML page (or just the `<table>` with
#'   `fragment = TRUE`).
#' * `.tex`: a LaTeX `table` float, or a compilable document with
#'   `standalone = TRUE`. Needs `\usepackage{booktabs}` in your preamble
#'   (and `longtable` with `longtable = TRUE`, `pdflscape` when a wide table
#'   is turned sideways).
#' * `.md`: a pipe table (renders in Pandoc, Quarto, GitHub).
#' * `.docx`: a Word document, via 'flextable' and 'officer' when installed,
#'   otherwise via Pandoc. A table too wide for a portrait page goes on a
#'   landscape page; one still too wide is split into parts by column block
#'   (`landscape`, `split` as in [as_latex()]).
#' * `.csv` / `.txt`: plain text.
#'
#' @param x A `semtabler` object.
#' @param file Output path.
#' @param format One of `"html"`, `"latex"`, `"markdown"`, `"docx"`, `"csv"`,
#'   `"txt"`; `NULL` to infer from `file`.
#' @param standalone LaTeX: wrap in a minimal compilable document.
#' @param fragment HTML: write only the `<table>` element.
#' @param ... Passed to the renderer (e.g. `label`, `size` for LaTeX).
#' @return `file`, invisibly.
#' @examples
#' library(lavaan)
#' fit <- cfa("visual =~ x1 + x2 + x3", data = HolzingerSwineford1939)
#' f <- tempfile(fileext = ".html")
#' save_semtable(semtable(fit), f)
#' @export
save_semtable <- function(x, file, format = NULL, standalone = FALSE,
                          fragment = FALSE, ...) {
  stopifnot(inherits(x, "semtabler"))
  if (is.null(format)) {
    ext <- tolower(tools::file_ext(file))
    format <- switch(ext, html = , htm = "html", tex = "latex", md = , markdown = "markdown",
                     docx = "docx", csv = "csv", txt = "txt",
                     stop("Cannot infer format from extension '", ext,
                          "'; supply `format`.", call. = FALSE))
  }
  format <- match.arg(format, c("html", "latex", "markdown", "docx", "csv", "txt"))
  switch(format,
    html = {
      tab <- as_html(x, ...)
      txt <- if (fragment) tab else paste0(
        "<!DOCTYPE html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n<title>",
        if (is.null(x$title)) "SEM table" else mk(x$title, "html"),
        "</title>\n</head>\n<body style=\"font-family:'Times New Roman',serif;\">\n",
        tab, "\n</body>\n</html>")
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    },
    latex = {
      tab <- as_latex(x, ...)
      txt <- if (standalone) paste0(
        "\\documentclass{article}\n\\usepackage[utf8]{inputenc}\n\\usepackage[T1]{fontenc}\n\\usepackage{lmodern}\n\\usepackage{graphicx}\n",
        "\\usepackage{booktabs}\n\\usepackage{longtable}\n\\usepackage{pdflscape}\n\\usepackage[margin=1in]{geometry}\n",
        "\\begin{document}\n", tab, "\n\\end{document}") else tab
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    },
    markdown = writeLines(enc2utf8(as_markdown(x, ...)), file, useBytes = TRUE),
    txt = writeLines(enc2utf8(as_text(x)), file, useBytes = TRUE),
    csv = utils::write.csv(as.data.frame(x), file, row.names = FALSE, fileEncoding = "UTF-8"),
    docx = save_docx(x, file, ...)
  )
  invisible(file)
}

save_docx <- function(x, file, landscape = "auto", split = "auto", ...) {
  if (requireNamespace("flextable", quietly = TRUE) &&
      requireNamespace("officer", quietly = TRUE)) {
    plan <- word_plan(x, landscape = landscape, split = split)
    sect <- officer::prop_section(
      page_size = officer::page_size(orient = if (plan$landscape) "landscape" else "portrait"),
      page_margins = officer::page_mar(top = 1, bottom = 1, left = 1, right = 1))
    tabs <- plan$tables
    names(tabs) <- rep("", length(tabs))
    args <- c(unname(tabs), list(path = file, pr_section = sect))
    do.call(flextable::save_as_docx, args)
  } else if (requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()) {
    md <- tempfile(fileext = ".md")
    on.exit(unlink(md), add = TRUE)
    writeLines(enc2utf8(as_markdown(x)), md, useBytes = TRUE)
    rmarkdown::pandoc_convert(md, to = "docx", output = normalizePath(file, mustWork = FALSE))
  } else {
    stop("Word output needs either 'flextable' + 'officer', or 'rmarkdown' with Pandoc.",
         call. = FALSE)
  }
  invisible(file)
}

# Word: orientation, font and parts. Font steps 11 -> 9 pt before splitting;
# a part still too wide is shrunk to fit (never below 7 pt).
word_plan <- function(x, landscape = "auto", split = "auto", max_portrait = 6.25,
                      max_landscape = 9, ...) {
  sizes <- c(11, 10, 9)
  measure <- function(p, f) {
    ft <- as_flextable.semtabler(p, font_size = f, ...)
    list(ft = ft, width = ft_width(ft))
  }
  # measured flextables, not the LaTeX-based estimate: portrait first, then
  # landscape, at 11, 10 and 9 pt
  if (!isTRUE(landscape) && !is.numeric(split)) {
    for (f in sizes) {
      m <- measure(x, f)
      if (m$width <= max_portrait) {
        return(list(landscape = FALSE, font = f, parts = list(x), tables = list(m$ft)))
      }
    }
  }
  # a near miss stays portrait, shrunk to fit (not below 8 pt)
  if (!isTRUE(landscape) && !is.numeric(split)) {
    m <- measure(x, sizes[length(sizes)])
    if (m$width <= max_portrait * sizes[length(sizes)] / 8) {
      ft <- shrink_flextable(m$ft, m$width, max_portrait, base = sizes[length(sizes)])
      return(list(landscape = FALSE, font = sizes[length(sizes)], parts = list(x),
                  tables = list(ft)))
    }
  }
  if (!isFALSE(landscape) && !is.numeric(split)) {
    for (f in sizes) {
      m <- measure(x, f)
      if (m$width <= max_landscape) {
        return(list(landscape = TRUE, font = f, parts = list(x), tables = list(m$ft)))
      }
    }
  }
  # still too wide: split by column block (or as asked), then shrink each part
  plan <- plan_page(x, paper = "letter", margin = 1, sizes = sizes,
                    landscape = !isFALSE(landscape), split = !isFALSE(split))
  if (isTRUE(landscape)) plan$landscape <- TRUE
  if (is.numeric(split)) plan$parts <- split_semtable(x, blocks_per_part = split)
  max_w <- if (plan$landscape) max_landscape else max_portrait
  plan$tables <- lapply(plan$parts, function(p) {
    m <- measure(p, plan$font)
    if (m$width > max_w) shrink_flextable(m$ft, m$width, max_w, base = plan$font) else m$ft
  })
  plan
}

# Scale font size down so the table fits the page width (min 7 pt).
ft_width <- function(ft) sum(ft$body$colwidths)

shrink_flextable <- function(ft, width, max_w, base = 11, min_size = 7) {
  # step down in half points until the table fits (column widths do not
  # shrink in proportion to the font)
  size <- max(min_size, floor(base * max_w / width * 2) / 2)
  repeat {
    ft <- flextable::fontsize(ft, size = size, part = "all")
    ft <- fit_columns(ft)
    if (ft_width(ft) <= max_w || size <= min_size) return(ft)
    size <- size - 0.5
  }
}

## ---- knitr / R Markdown / Quarto ------------------------------------------

#' Print a semtabler table in R Markdown or Quarto
#'
#' Called automatically when a table is the value of a code chunk. HTML
#' output gets an HTML table, PDF output a booktabs LaTeX table, Word
#' output a flextable (if installed), and anything else a Markdown pipe
#' table that Pandoc converts.
#'
#' @param x A `semtabler` object.
#' @param options Chunk options (from knitr).
#' @param ... Ignored.
#' @exportS3Method knitr::knit_print
knit_print.semtabler <- function(x, options = NULL, ...) {
  to <- knitr::pandoc_to()
  if (is.null(to)) to <- ""
  if (grepl("^(gfm|commonmark|markdown)", to)) {
    return(knitr::asis_output(paste0("\n", as_markdown(x), "\n")))
  }
  if (knitr::is_latex_output() || to %in% c("latex", "beamer")) {
    long <- length(x$body) + length(x$header) > 40L
    meta <- NULL
    if (requireNamespace("rmarkdown", quietly = TRUE)) {
      meta <- list(rmarkdown::latex_dependency("booktabs"))
      if (long) meta <- c(meta, list(rmarkdown::latex_dependency("longtable")))
    }
    # Let Quarto/knitr captions win if supplied via chunk options
    float <- is.null(options$tbl.cap) && is.null(options$`tbl-cap`)
    lab <- options$label
    lab <- if (!is.null(lab) && !grepl("^unnamed-chunk", lab)) paste0("tab:", lab) else NULL
    tex <- as_latex(x, float = float, label = lab, longtable = long)
    if (requireNamespace("rmarkdown", quietly = TRUE)) {
      if (isTRUE(attr(tex, "landscape"))) {
        meta <- c(meta, list(rmarkdown::latex_dependency("pdflscape")))
      }
      if (isTRUE(attr(tex, "graphicx"))) {
        meta <- c(meta, list(rmarkdown::latex_dependency("graphicx")))
      }
    }
    # a raw LaTeX block: pandoc passes it through untouched. Bare LaTeX is
    # parsed as Markdown, and lines outside an environment (the size guard's
    # \sbox0{% ... }%) would print their braces and percent signs.
    return(knitr::asis_output(paste0("\n```{=latex}\n", tex, "\n```\n"), meta = meta))
  }
  if (knitr::is_html_output() || to %in% c("html", "html4", "html5", "revealjs", "slidy")) {
    return(knitr::asis_output(paste0("\n```{=html}\n", as_html(x), "\n```\n")))
  }
  if (to %in% c("docx", "pptx") && requireNamespace("flextable", quietly = TRUE)) {
    # a knitted Word page cannot be turned sideways from a chunk: fit portrait
    plan <- word_plan(x, landscape = FALSE)
    outs <- lapply(plan$tables, function(ft) knitr::knit_print(ft, options = options, ...))
    if (length(outs) == 1L) return(outs[[1]])
    return(knitr::asis_output(paste(vapply(outs, as.character, character(1)), collapse = "\n\n")))
  }
  if (to %in% c("docx", "pptx")) {
    missing_pkgs <- c("flextable", "officer")[!vapply(c("flextable", "officer"),
                                                     requireNamespace, logical(1), quietly = TRUE)]
    if (length(missing_pkgs)) {
      message("semtabler: install ", paste(missing_pkgs, collapse = " and "),
              " for formatted Word tables (rules, notes, spanning headers); ",
              "using a plain Markdown table instead.")
    }
  }
  knitr::asis_output(paste0("\n", as_markdown(x), "\n"))
}
