## Renderers. Each takes a `semtabler` spec and returns a character string
## (or a flextable). See semtable.R for the spec structure:
##   header: list of rows; row$cells = list(list(text, span)), row$rule,
##           row$italic, row$stub
##   body:   list of rows; row$type in section/subhead/data/fit,
##           row$label, row$indent, row$cells (data/fit only)

header_stub <- function(row, is_last) {
  if (!is.null(row$stub)) row$stub else ""
}

## ---- HTML ---------------------------------------------------------------

#' Render a semtabler table
#'
#' Convert a table made by [semtable()] or [compare_fit()] to HTML, LaTeX
#' or Markdown text. Word output goes through [save_semtable()] or
#' `flextable::as_flextable()`.
#'
#' @param x A `semtabler` object.
#' @param font_size HTML: CSS font size.
#' @param float LaTeX: wrap in a floating `table` environment with
#'   caption? If `FALSE`, only the `tabular` and notes are returned (useful in
#'   Quarto, which adds its own caption).
#' @param label LaTeX: `\label{}` for cross-references.
#' @param placement LaTeX float placement.
#' @param longtable LaTeX: use the `longtable` environment so a long table
#'   breaks across pages with its header repeated; `"auto"` (default) does so
#'   for tables of more than 40 rows (needs
#'   `\\usepackage{longtable}`). Ignores `float` and `placement`.
#' @param resize LaTeX: shrink the table to the text width with
#'   `\\resizebox` (needs `\\usepackage{graphicx}`). Not used with
#'   `longtable`.
#' @param landscape LaTeX: `"auto"` (default) first sets a table that is too
#'   wide in a smaller font (`\\small`, then `\\footnotesize`), and turns one
#'   still too wide for a portrait page sideways with the `landscape` environment (needs
#'   `\\usepackage{pdflscape}`); `TRUE` always, `FALSE` never.
#' @param split LaTeX: `"auto"` (default) splits a table still too wide in
#'   landscape at the smallest font into parts by column block (see
#'   [split_semtable()]); a number fixes the column blocks per part; `FALSE`
#'   never splits.
#' @param paper,margin LaTeX: paper size (`"letter"` or `"a4"`) and margin in
#'   inches used to judge whether a table fits.
#' @param size LaTeX font-size command applied inside the table, e.g.
#'   `"\\small"`; `NULL` for none.
#' @param ... Ignored.
#' @return A character string of class `semtabler_html`, `semtabler_latex`
#'   or `semtabler_markdown`.
#' @name render
#' @examples
#' library(lavaan)
#' fit <- cfa("visual =~ x1 + x2 + x3", data = HolzingerSwineford1939)
#' tab <- semtable(fit)
#' cat(as_latex(tab))
#' cat(as_markdown(tab))
NULL

#' @rdname render
#' @export
as_html <- function(x, font_size = "0.95em", ...) {
  stopifnot(inherits(x, "semtabler"))
  ncol <- x$ncol
  ind <- function(n) sprintf("padding-left:%sem;", 0.4 + 1.2 * n)
  td <- "padding:2px 8px;"
  h <- c(sprintf(paste0('<table class="semtabler" data-quarto-disable-processing="true" ',
                        'style="border-collapse:collapse;border-top:2px solid #000;',
                        'border-bottom:2px solid #000;font-size:%s;margin:1em auto;">'),
                 font_size))
  if (!is.null(x$title)) {
    h <- c(h, sprintf('<caption style="caption-side:top;text-align:left;padding-bottom:6px;">%s</caption>',
                      mk(x$title, "html")))
  }
  h <- c(h, "<thead>")
  nh <- length(x$header)
  for (r in seq_len(nh)) {
    row <- x$header[[r]]
    last <- r == nh
    style_last <- if (last) "border-bottom:1px solid #000;" else ""
    cells <- vapply(row$cells, function(cl) {
      rule <- if (isTRUE(row$rule) && nzchar(cl$text)) "border-bottom:1px solid #000;" else ""
      txt <- mk(cl$text, "html")
      if (isTRUE(row$italic)) txt <- paste0("<i>", txt, "</i>")
      sprintf('<th colspan="%d" style="%stext-align:center;font-weight:normal;%s%s">%s</th>',
              cl$span, td, rule, style_last, txt)
    }, character(1))
    stub <- sprintf('<th style="%stext-align:left;font-weight:normal;%s">%s</th>',
                    td, style_last, mk(header_stub(row, last), "html"))
    h <- c(h, paste0("<tr>", stub, paste(cells, collapse = ""), "</tr>"))
  }
  h <- c(h, "</thead>", "<tbody>")
  first_section <- TRUE
  for (row in x$body) {
    lab <- mk(row$label, "html")
    if (row$type == "section") {
      top <- if (first_section) "" else "padding-top:8px;"
      first_section <- FALSE
      h <- c(h, sprintf('<tr><td colspan="%d" style="%s%s%s"><i>%s</i></td></tr>',
                        ncol, td, ind(0), top, lab))
    } else if (row$type == "subhead") {
      h <- c(h, sprintf('<tr><td colspan="%d" style="%s%s">%s</td></tr>',
                        ncol, td, ind(row$indent), lab))
    } else {
      cells <- vapply(row$cells, function(cl)
        sprintf('<td colspan="%d" style="%stext-align:center;">%s</td>', cl$span, td,
                mk(cl$text, "html")), character(1))
      h <- c(h, sprintf('<tr><td style="%s%s">%s</td>%s</tr>', td, ind(row$indent), lab,
                        paste(cells, collapse = "")))
    }
  }
  h <- c(h, "</tbody>")
  if (length(x$notes)) {
    h <- c(h, sprintf(paste0('<tfoot><tr><td colspan="%d" style="%sfont-size:0.85em;',
                             'text-align:left;border-top:1px solid #000;"><i>Note.</i> %s</td></tr></tfoot>'),
                      ncol, td, paste(mk(x$notes, "html"), collapse = " ")))
  }
  h <- c(h, "</table>")
  structure(paste(h, collapse = "\n"), class = c("semtabler_html", "character"))
}

## ---- LaTeX --------------------------------------------------------------

#' @rdname render
#' @export
as_latex <- function(x, float = TRUE, label = NULL, placement = "htbp",
                     size = NULL, longtable = "auto", resize = FALSE,
                     landscape = "auto", split = "auto", paper = c("letter", "a4"),
                     margin = 1, ...) {
  stopifnot(inherits(x, "semtabler"))
  paper <- match.arg(paper)
  if (identical(longtable, "auto")) longtable <- length(x$body) + length(x$header) > 40L
  manual <- !is.null(size) || isTRUE(resize)
  if (manual || (isFALSE(landscape) && isFALSE(split))) {
    out <- latex_one(x, float, label, placement, size, longtable, resize)
    if (isTRUE(landscape)) out <- paste0("\\begin{landscape}\n", out, "\n\\end{landscape}")
    return(structure(out, class = c("semtabler_latex", "character"), landscape = isTRUE(landscape)))
  }
  plan <- plan_page(x, paper = paper, margin = margin, sizes = c(10, 9, 8),
                    landscape = !isFALSE(landscape), split = !isFALSE(split))
  if (isTRUE(landscape)) plan$landscape <- TRUE
  if (is.numeric(split)) plan$parts <- split_semtable(x, blocks_per_part = split)
  fsize <- switch(as.character(plan$font), "10" = NULL, "9" = "\\small", "\\footnotesize")
  pieces <- vapply(seq_along(plan$parts), function(i) {
    latex_one(plan$parts[[i]], float, if (i == 1L) label else NULL, placement, fsize,
              longtable, FALSE, fit = TRUE)
  }, character(1))
  out <- paste(pieces, collapse = "\n\n")
  if (plan$landscape) out <- paste0("\\begin{landscape}\n", out, "\n\\end{landscape}")
  structure(out, class = c("semtabler_latex", "character"), landscape = plan$landscape,
            parts = length(plan$parts), graphicx = !longtable, font = plan$font)
}

latex_one <- function(x, float = TRUE, label = NULL, placement = "htbp",
                      size = NULL, longtable = FALSE, resize = FALSE, fit = FALSE) {
  fit <- fit && !longtable && !resize
  ncol <- x$ncol
  ind <- function(n) if (n > 0) sprintf("\\hspace{%sem}", n) else ""
  l <- character()
  if (longtable) {
    if (!is.null(size)) l <- c(l, "{", size)
    l <- c(l, sprintf("\\begin{longtable}{%s}", paste(x$align, collapse = "")))
    if (!is.null(x$title)) {
      l <- c(l, sprintf("\\caption{%s}%s \\\\", mk(x$title, "latex"),
                        if (!is.null(label)) sprintf("\\label{%s}", label) else ""))
    }
    l <- c(l, "\\toprule")
  } else if (float) {
    l <- c(l, sprintf("\\begin{table}[%s]", placement), "\\centering")
    if (!is.null(size)) l <- c(l, size)
    if (!is.null(x$title)) l <- c(l, sprintf("\\caption{%s}", mk(x$title, "latex")))
    if (!is.null(label)) l <- c(l, sprintf("\\label{%s}", label))
  } else if (!is.null(size)) {
    l <- c(l, "{", size)
  }
  if (!longtable) {
    if (resize) l <- c(l, "\\resizebox{\\linewidth}{!}{%")
    # shrink-only guard: scale down only if the table is wider than the line
    if (fit) l <- c(l, "\\sbox0{%")
    l <- c(l, sprintf("\\begin{tabular}{%s}", paste(x$align, collapse = "")), "\\toprule")
  }
  nh <- length(x$header)
  for (r in seq_len(nh)) {
    row <- x$header[[r]]
    col <- 2L
    rules <- character()
    cells <- character()
    for (cl in row$cells) {
      txt <- mk(cl$text, "latex")
      if (isTRUE(row$italic) && nzchar(txt)) txt <- paste0("\\textit{", txt, "}")
      cells <- c(cells, if (cl$span > 1L) sprintf("\\multicolumn{%d}{c}{%s}", cl$span, txt) else txt)
      if (isTRUE(row$rule) && nzchar(cl$text)) {
        rules <- c(rules, sprintf("\\cmidrule(lr){%d-%d}", col, col + cl$span - 1L))
      }
      col <- col + cl$span
    }
    l <- c(l, paste0(paste(c(mk(header_stub(row, r == nh), "latex"), cells), collapse = " & "), " \\\\"))
    if (length(rules)) l <- c(l, paste(rules, collapse = " "))
  }
  l <- c(l, "\\midrule")
  if (longtable) l <- c(l, "\\endhead", "\\bottomrule", "\\endfoot")
  first_section <- TRUE
  for (row in x$body) {
    lab <- mk(row$label, "latex")
    if (row$type == "section") {
      if (!first_section) l <- c(l, "\\addlinespace")
      first_section <- FALSE
      l <- c(l, sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", ncol, lab))
    } else if (row$type == "subhead") {
      l <- c(l, sprintf("\\multicolumn{%d}{l}{%s%s} \\\\", ncol, ind(row$indent), lab))
    } else {
      cells <- vapply(row$cells, function(cl) {
        txt <- mk(cl$text, "latex")
        if (cl$span > 1L) sprintf("\\multicolumn{%d}{c}{%s}", cl$span, txt) else txt
      }, character(1))
      l <- c(l, paste0(paste(c(paste0(ind(row$indent), lab), cells), collapse = " & "), " \\\\"))
    }
  }
  l <- c(l, if (longtable) "\\end{longtable}" else c("\\bottomrule", "\\end{tabular}", if (resize) "}"))
  if (fit) {
    l <- c(l, "}%", "\\ifdim\\wd0>\\linewidth\\resizebox{\\linewidth}{!}{\\usebox0}\\else\\usebox0\\fi")
  }
  if (length(x$notes)) {
    l <- c(l, "\\par\\smallskip", "\\begin{minipage}{0.95\\linewidth}\\footnotesize",
           paste0("\\textit{Note.} ", paste(mk(x$notes, "latex"), collapse = " ")),
           "\\end{minipage}")
  }
  if (float && !longtable) l <- c(l, "\\end{table}") else if (!is.null(size)) l <- c(l, "}")
  paste(l, collapse = "\n")
}

## ---- Markdown -----------------------------------------------------------

#' @rdname render
#' @export
as_markdown <- function(x, ...) {
  stopifnot(inherits(x, "semtabler"))
  ncol <- x$ncol
  nbsp <- strrep(intToUtf8(0xa0), 3)
  expand <- function(cells, fun = identity) {
    out <- character()
    for (cl in cells) out <- c(out, fun(mk(cl$text, "markdown")), rep("", cl$span - 1L))
    out
  }
  line <- function(v) paste0("| ", paste(v, collapse = " | "), " |")
  hdr <- x$header
  nh <- length(hdr)
  top <- hdr[[1]]
  italic_fun <- function(row) if (isTRUE(row$italic)) function(s) if (nzchar(s)) paste0("*", s, "*") else s else identity
  bold <- function(s) if (nzchar(s)) paste0("**", s, "**") else s
  out <- line(c(mk(header_stub(top, nh == 1L), "markdown"),
                expand(top$cells, if (nh > 1L) bold else italic_fun(top))))
  out <- c(out, line(c(":--", rep(":-:", ncol - 1L))))
  if (nh > 1L) {
    for (r in 2:nh) {
      row <- hdr[[r]]
      out <- c(out, line(c(mk(header_stub(row, r == nh), "markdown"),
                           expand(row$cells, if (isTRUE(row$italic)) italic_fun(row) else bold))))
    }
  }
  for (row in x$body) {
    lab <- mk(row$label, "markdown")
    pad <- strrep(nbsp, row$indent)
    if (row$type == "section") {
      out <- c(out, line(c(paste0("*", lab, "*"), rep("", ncol - 1L))))
    } else if (row$type == "subhead") {
      out <- c(out, line(c(paste0(pad, lab), rep("", ncol - 1L))))
    } else {
      out <- c(out, line(c(paste0(pad, lab), expand(row$cells))))
    }
  }
  res <- out
  if (!is.null(x$title)) res <- c(res, "", paste0("Table: ", mk(x$title, "markdown")))
  if (length(x$notes)) res <- c(res, "", paste0("*Note.* ", paste(mk(x$notes, "markdown"), collapse = " ")))
  structure(paste(res, collapse = "\n"), class = c("semtabler_markdown", "character"))
}

## ---- plain text (console) -------------------------------------------------

as_text <- function(x, width = getOption("width", 80)) {
  ncol <- x$ncol
  # gather all cell texts to size columns
  grid_rows <- list()
  disp <- function(s) mk(s, "text")
  nchar_d <- function(s) nchar(s, type = "width")
  lab_w <- max(nchar_d(c(vapply(x$body, function(r) paste0(strrep("  ", r$indent), disp(r$label)), character(1)),
                         vapply(x$header, function(r) disp(header_stub(r, FALSE)), character(1)))), 1L)
  colw <- rep(1L, ncol - 1L)
  span_rows <- c(lapply(x$header, `[[`, "cells"),
                 lapply(Filter(function(r) !is.null(r$cells), x$body), `[[`, "cells"))
  for (cells in span_rows) {          # single-span cells first
    j <- 1L
    for (cl in cells) {
      if (cl$span == 1L) colw[j] <- max(colw[j], nchar_d(disp(cl$text)))
      j <- j + cl$span
    }
  }
  for (cells in span_rows) {          # widen for spanning cells
    j <- 1L
    for (cl in cells) {
      if (cl$span > 1L) {
        idx <- j:(j + cl$span - 1L)
        need <- nchar_d(disp(cl$text)) - (sum(colw[idx]) + 2L * (cl$span - 1L))
        if (need > 0) colw[idx[length(idx)]] <- colw[idx[length(idx)]] + need
      }
      j <- j + cl$span
    }
  }
  center <- function(s, w) {
    pad <- w - nchar_d(s)
    if (pad <= 0) return(s)
    paste0(strrep(" ", floor(pad / 2)), s, strrep(" ", ceiling(pad / 2)))
  }
  render_cells <- function(cells) {
    j <- 1L
    out <- character()
    for (cl in cells) {
      idx <- j:(j + cl$span - 1L)
      w <- sum(colw[idx]) + 2L * (cl$span - 1L)
      out <- c(out, center(disp(cl$text), w))
      j <- j + cl$span
    }
    paste(out, collapse = "  ")
  }
  total <- lab_w + 2L + sum(colw) + 2L * (length(colw) - 1L)
  rule <- function(ch) strrep(ch, total)
  lines <- character()
  if (!is.null(x$title)) lines <- c(lines, disp(x$title))
  lines <- c(lines, rule("="))
  for (r in seq_along(x$header)) {
    row <- x$header[[r]]
    stub <- formatC(disp(header_stub(row, FALSE)), width = -lab_w)
    lines <- c(lines, paste0(stub, "  ", render_cells(row$cells)))
  }
  lines <- c(lines, rule("-"))
  for (row in x$body) {
    lab <- paste0(strrep("  ", row$indent), disp(row$label))
    if (is.null(row$cells)) {
      lines <- c(lines, lab)
    } else {
      lab <- paste0(lab, strrep(" ", max(0L, lab_w - nchar_d(lab))))
      lines <- c(lines, paste0(lab, "  ", render_cells(row$cells)))
    }
  }
  lines <- c(lines, rule("="))
  if (length(x$notes)) {
    lines <- c(lines, strwrap(paste("Note.", paste(disp(x$notes), collapse = " ")), width = max(40L, min(total, width))))
  }
  paste(lines, collapse = "\n")
}

## ---- flextable (Word, PowerPoint) -----------------------------------------

#' Convert a semtabler table to a flextable
#'
#' Registered as a method for `flextable::as_flextable()`, so
#' `flextable::as_flextable(tab)` returns a styled flextable that can be
#' saved to Word with `flextable::save_as_docx()`, edited further, or placed
#' in an `officer` document. Requires the 'flextable' package.
#'
#' @param x A `semtabler` object.
#' @param font_family,font_size Font for the whole table.
#' @param ... Ignored.
#' @return A `flextable` object.
#' @exportS3Method flextable::as_flextable
as_flextable.semtabler <- function(x, font_family = "Times New Roman", font_size = 11, ...) {
  if (!requireNamespace("flextable", quietly = TRUE)) {
    stop("Package 'flextable' is needed for Word output: install.packages('flextable')",
         call. = FALSE)
  }
  ncol <- x$ncol
  keys <- paste0("c", seq_len(ncol))
  body_rows <- lapply(x$body, function(row) {
    v <- rep("", ncol)
    v[1] <- mk(row$label, "docx")
    if (!is.null(row$cells)) {
      j <- 2L
      for (cl in row$cells) { v[j] <- mk(cl$text, "docx"); j <- j + cl$span }
    }
    v
  })
  df <- as.data.frame(do.call(rbind, body_rows), stringsAsFactors = FALSE)
  names(df) <- keys
  ft <- flextable::flextable(df)
  ft <- flextable::delete_part(ft, part = "header")
  for (r in rev(seq_along(x$header))) {
    row <- x$header[[r]]
    vals <- c(mk(header_stub(row, r == length(x$header)), "docx"),
              vapply(row$cells, function(cl) mk(cl$text, "docx"), character(1)))
    widths <- c(1L, vapply(row$cells, function(cl) as.integer(cl$span), integer(1)))
    ft <- flextable::add_header_row(ft, values = vals, colwidths = widths, top = TRUE)
    if (isTRUE(row$italic)) ft <- flextable::italic(ft, i = 1, part = "header")
  }
  # merges and styles in the body
  for (i in seq_along(x$body)) {
    row <- x$body[[i]]
    if (row$type %in% c("section", "subhead")) {
      ft <- flextable::merge_h_range(ft, i = i, j1 = 1, j2 = ncol)
      if (row$type == "section") ft <- flextable::italic(ft, i = i, j = 1)
    } else {
      j <- 2L
      for (cl in row$cells) {
        if (cl$span > 1L) ft <- flextable::merge_h_range(ft, i = i, j1 = j, j2 = j + cl$span - 1L)
        j <- j + cl$span
      }
    }
    ft <- flextable::padding(ft, i = i, j = 1, padding.left = 4 + 12 * row$indent)
  }
  ft <- flextable::align(ft, j = seq_len(ncol)[-1], align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::border_remove(ft)
  thick <- officer::fp_border(width = 1.5)
  thin <- officer::fp_border(width = 0.75)
  ft <- flextable::hline_top(ft, border = thick, part = "header")
  ft <- flextable::hline_bottom(ft, border = thin, part = "header")
  # rules under spanners
  nh <- length(x$header)
  for (r in seq_len(nh)) {
    row <- x$header[[r]]
    if (!isTRUE(row$rule)) next
    j <- 2L
    for (cl in row$cells) {
      if (nzchar(cl$text)) ft <- flextable::hline(ft, i = r, j = j:(j + cl$span - 1L),
                                                  border = thin, part = "header")
      j <- j + cl$span
    }
  }
  ft <- flextable::hline_bottom(ft, border = thick, part = "body")
  if (length(x$notes)) {
    ft <- flextable::add_footer_lines(ft, values = paste("Note.", paste(mk(x$notes, "docx"), collapse = " ")))
    ft <- flextable::fontsize(ft, size = font_size - 1, part = "footer")
    # rules above (the body's bottom rule) and below the note
    ft <- flextable::hline_bottom(ft, border = thin, part = "footer")
  }
  if (!is.null(x$title)) ft <- flextable::set_caption(ft, caption = mk(x$title, "docx"))
  ft <- flextable::font(ft, fontname = font_family, part = "all")
  ft <- flextable::fontsize(ft, size = font_size, part = "header")
  ft <- flextable::fontsize(ft, size = font_size, part = "body")
  ft <- flextable::padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  ft <- flextable::line_spacing(ft, space = 1, part = "all")
  # size columns from the header and body; the note wraps under them
  ft <- fit_columns(ft)
  # fixed layout: Word keeps these widths instead of widening for the note
  ft <- flextable::set_table_properties(ft, layout = "fixed")
  ft
}

## Size columns from the header and body only (the note wraps under them) and
## give every part, the footer included, those widths.
fit_columns <- function(ft) {
  ft <- flextable::autofit(ft, add_w = 0.04, part = c("header", "body"))
  flextable::width(ft, width = unname(ft$body$colwidths))
}

## ---- data frame / CSV -----------------------------------------------------

#' Flatten a semtabler table to a data frame
#'
#' One row per table row, one column per table column. Column names join the
#' header rows (e.g. `"Model 1 | Pasteur | Estimate"`). Useful for CSV export
#' or for passing to another table package.
#'
#' @param x A `semtabler` object.
#' @param row.names,optional Ignored.
#' @param ... Ignored.
#' @export
as.data.frame.semtabler <- function(x, row.names = NULL, optional = FALSE, ...) {
  ncol <- x$ncol
  hdr <- matrix("", nrow = length(x$header), ncol = ncol - 1L)
  for (r in seq_along(x$header)) {
    j <- 1L
    for (cl in x$header[[r]]$cells) {
      hdr[r, j:(j + cl$span - 1L)] <- mk(cl$text, "text")
      j <- j + cl$span
    }
  }
  cn <- apply(hdr, 2, function(v) paste(v[nzchar(v)], collapse = " | "))
  cn <- make.unique(c(mk(header_stub(x$header[[length(x$header)]], TRUE), "text"), cn))
  if (cn[1] == "") cn[1] <- "term"
  rows <- lapply(x$body, function(row) {
    v <- rep("", ncol)
    v[1] <- paste0(strrep("  ", row$indent), mk(row$label, "text"))
    if (!is.null(row$cells)) {
      j <- 2L
      for (cl in row$cells) { v[j] <- mk(cl$text, "text"); j <- j + cl$span }
    }
    v
  })
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(df) <- cn
  df
}
