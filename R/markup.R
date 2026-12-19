## Small markup layer: table text may contain the tokens {chi2}, {Delta},
## {R2}, {cov}, {to} and {dag} (a dagger). Each output format escapes ordinary text and swaps the
## tokens for the right symbol.

utf8_ok <- function() isTRUE(l10n_info()[["UTF-8"]])

token_table <- function(format) {
  switch(format,
    html = c(chi2 = "&chi;<sup>2</sup>", Delta = "&Delta;",
             R2 = "<i>R</i><sup>2</sup>", cov = "&harr;", to = "&rarr;", dag = "<sup>&dagger;</sup>"),
    latex = c(chi2 = "$\\chi^2$", Delta = "$\\Delta$", R2 = "$R^2$",
              cov = "$\\leftrightarrow$", to = "$\\rightarrow$", dag = "$^{\\dagger}$"),
    unicode = c(chi2 = intToUtf8(c(0x3c7, 0xb2)), Delta = intToUtf8(0x394),
                R2 = paste0("R", intToUtf8(0xb2)), cov = intToUtf8(0x2194),
                to = intToUtf8(0x2192), dag = intToUtf8(0x2020)),
    ascii = c(chi2 = "Chi-sq", Delta = "Delta ", R2 = "R-squared", cov = "<->", to = "->", dag = "#"),
    stop("unknown format"))
}

escape_text <- function(x, format) {
  switch(format,
    html = {
      x <- gsub("&", "&amp;", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub("<", "&lt;", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub(">", "&gt;", x, fixed = TRUE, useBytes = TRUE)
      gsub("\"", "&quot;", x, fixed = TRUE, useBytes = TRUE)
    },
    latex = {
      x <- gsub("\\", "\001BS\002", x, fixed = TRUE, useBytes = TRUE)
      for (ch in c("&", "%", "$", "#", "_", "{", "}")) {
        x <- gsub(ch, paste0("\\", ch), x, fixed = TRUE, useBytes = TRUE)
      }
      x <- gsub("~", "\\textasciitilde{}", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub("^", "\\textasciicircum{}", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub("<", "\\textless{}", x, fixed = TRUE, useBytes = TRUE)
      x <- gsub(">", "\\textgreater{}", x, fixed = TRUE, useBytes = TRUE)
      gsub("\001BS\002", "\\textbackslash{}", x, fixed = TRUE, useBytes = TRUE)
    },
    markdown = {
      x <- gsub("\\", "\\\\", x, fixed = TRUE, useBytes = TRUE)
      for (ch in c("|", "*", "_", "`", "[", "]")) {
        x <- gsub(ch, paste0("\\", ch), x, fixed = TRUE, useBytes = TRUE)
      }
      x
    },
    x)
}

#' @noRd
mk <- function(x, format) {
  if (is.null(x) || length(x) == 0L) return(character())
  x <- enc2utf8(as.character(x))
  x[is.na(x)] <- ""
  tokfmt <- switch(format, html = "html", latex = "latex",
                   markdown = "unicode", docx = "unicode",
                   text = if (utf8_ok()) "unicode" else "ascii")
  toks <- token_table(tokfmt)
  # protect tokens from escaping
  for (nm in names(toks)) x <- gsub(paste0("{", nm, "}"), paste0("\003", nm, "\004"), x, fixed = TRUE, useBytes = TRUE)
  x <- escape_text(x, format)
  for (nm in names(toks)) x <- gsub(paste0("\003", nm, "\004"), enc2utf8(toks[[nm]]), x, fixed = TRUE, useBytes = TRUE)
  Encoding(x) <- "UTF-8"
  x
}
