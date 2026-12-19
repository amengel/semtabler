## ---- Estimation warnings for the table note --------------------------------
##
## Mplus: readModels() keeps each warning and error as a block of lines in
## $warnings and $errors. Notices about the input (shortened variable names,
## defaults that changed) end with "WARNING(S) FOUND IN THE INPUT
## INSTRUCTIONS" and are skipped; estimation warnings (a matrix not positive
## definite, standard errors not trustworthy, no convergence) are shortened to
## their first sentence plus the variable or parameter named.
## lavaan: the fit object keeps no warning text, so convergence and
## lavInspect(fit, "post.check") stand in for them.

## "THE RESIDUAL COVARIANCE MATRIX (THETA) IS NOT POSITIVE DEFINITE." ->
## "The residual covariance matrix (THETA) is not positive definite"
mplus_sentence_case <- function(x) {
  keep <- unique(c(regmatches(x, gregexpr("\\(([A-Z0-9]+)\\)", x))[[1]]))
  y <- tolower(x)
  for (k in keep) y <- gsub(tolower(k), k, y, fixed = TRUE)
  for (k in c("mplus", "tech4", "tech1", "tech11", "tech14")) {
    y <- gsub(paste0("\\b", k, "\\b"), toupper(k), y, perl = TRUE)
  }
  y <- sub("\\bmplus\\b", "Mplus", y, ignore.case = TRUE, perl = TRUE)
  paste0(toupper(substr(y, 1, 1)), substr(y, 2, nchar(y)))
}

## Full variable name for an 8-character Mplus name, when exactly one matches.
mplus_full_name <- function(nm, x) {
  pt <- x$parameters$unstandardized
  if (is.null(pt)) return(nm)
  full <- unique(c(toupper(pt$param), toupper(sub("\\.(BY|ON|WITH)$", "", pt$paramHeader))))
  up <- toupper(nm)
  if (up %in% full) return(up)
  hit <- full[startsWith(full, up)]
  if (length(hit) == 1L) hit else up
}

## One short line per estimation warning or error in an Mplus model.
mplus_warnings <- function(x) {
  blocks <- c(lapply(unclass(x$errors), function(b) list(b, "error")),
              lapply(unclass(x$warnings), function(b) list(b, "warning")))
  out <- character()
  for (bk in blocks) {
    txt <- trimws(gsub("[[:space:]]+", " ", paste(unlist(bk[[1]]), collapse = " ")))
    if (!nzchar(txt)) next
    if (grepl("FOUND IN THE INPUT INSTRUCTIONS", txt, ignore.case = TRUE)) next
    body <- sub("^(\\*\\*\\* )?(WARNING|ERROR)[: ]+", "", txt, ignore.case = TRUE)
    first <- regmatches(body, regexpr("^.*?[.](?=\\s|$)", body, perl = TRUE))
    if (!length(first)) first <- body
    first <- sub("[.]$", "", trimws(first))
    msg <- mplus_sentence_case(first)
    hit <- regmatches(txt, regexec(
      "(?i)PROBLEM INVOLVING (?:THE FOLLOWING )?(VARIABLE|PARAMETER)S?:?\\s+(.*)$", txt, perl = TRUE))[[1]]
    if (length(hit) == 3L) {
      if (toupper(hit[2]) == "VARIABLE") {
        nm <- mplus_full_name(sub("[.,;:]+$", "", strsplit(hit[3], " ")[[1]][1]), x)
        msg <- paste0(msg, " (variable ", nm, ")")
      } else {
        # "Parameter 15, F2 BY Y8" (Mplus's numbering, as in TECH1)
        par <- sub("[.]$", "", trimws(sub("(?i)^parameter\\s+", "", hit[3], perl = TRUE)))
        msg <- paste0(msg, " (parameter ", par, ")")
      }
    }
    out <- c(out, if (bk[[2]] == "error") paste("Error:", msg) else msg)
  }
  unique(out)
}

## The same for a lavaan model.
lavaan_warnings <- function(x) {
  out <- character()
  conv <- tryCatch(lavaan::lavInspect(x, "converged"), error = function(e) TRUE)
  if (!isTRUE(conv)) out <- c(out, "The model did not converge")
  post <- tryCatch(suppressWarnings(lavaan::lavInspect(x, "post.check")), error = function(e) TRUE)
  if (isTRUE(conv) && !isTRUE(post)) {
    pe <- tryCatch(lavaan::parameterEstimates(x, se = FALSE, ci = FALSE), error = function(e) NULL)
    neg <- if (is.null(pe)) character() else
      unique(pe$lhs[pe$op == "~~" & pe$lhs == pe$rhs & !is.na(pe$est) & pe$est < 0])
    out <- c(out, if (length(neg)) {
      paste0("Negative variance estimate", if (length(neg) > 1L) "s" else "",
             " (", paste(neg, collapse = ", "), ")")
    } else {
      "A model-implied or estimated covariance matrix is not positive definite"
    })
  }
  out
}

## Note lines for a set of models; model names are added when there are
## several.
model_warning_notes <- function(models, model_names) {
  lines <- character()
  for (i in seq_along(models)) {
    m <- models[[i]]
    w <- if (is_mplus(m)) mplus_warnings(m) else if (inherits(m, "lavaan")) lavaan_warnings(m) else character()
    if (!length(w)) next
    src <- if (is_mplus(m)) "Mplus warning" else "lavaan warning"
    lead <- if (length(models) > 1L) paste0(src, " (", model_names[i], ")") else src
    lines <- c(lines, paste0(lead, ": ", paste(w, collapse = "; "), "."))
  }
  lines
}
