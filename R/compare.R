#' Fit-comparison table for several lavaan models
#'
#' One row per model with its fit indices and, for nested models, the
#' chi-square difference test against the previous (less restricted) model,
#' plus changes in CFI and RMSEA. Models are ordered from fewest to most
#' degrees of freedom, so the usual measurement-invariance sequence
#' (configural, metric, scalar, strict) reads top to bottom. The difference
#' test comes from [lavaan::lavTestLRT()], which applies the appropriate
#' scaled test (e.g. Satorra-Bentler or Satorra 2000) for robust estimators.
#'
#' For Mplus models, ML differences are computed directly, MLR/MLM use the
#' Satorra-Bentler (2001) scaled difference from the scaling correction
#' factors Mplus prints, and WLSMV/ULSMV use the `DIFFTEST` result saved in
#' the more restricted model's output (run Mplus with `DIFFTEST` for this).
#' Mixture models are ordered by number of parameters and get no difference
#' test; their VLMR/LMR/BLRT p values each compare k with k - 1 classes.
#'
#' @param ... Fitted lavaan models, or Mplus models read with
#'   `MplusAutomation::readModels()`, optionally named.
#' @param model_names Optional character vector of row labels.
#' @param indices Fit indices per model; see [sem_fit_measures()]. `"auto"`
#'   gives chi-square, CFI, TLI, RMSEA and SRMR, or for Mplus mixture models
#'   a class-enumeration table: log-likelihood, parameters, AIC, BIC,
#'   adjusted BIC, entropy, smallest class proportion and the VLMR, LMR and
#'   bootstrap LRT p values (indices a model lacks are dropped).
#' @param nested Are the models nested? If `FALSE`, no difference tests.
#' @param deltas Indices whose change from the previous model is shown.
#' @param method Passed to [lavaan::lavTestLRT()]; `"default"` lets lavaan
#'   choose.
#' @param robust,rmsea_ci,stars,digits,fit_digits As in [semtable()].
#' @param title,notes,auto_notes,include_warnings As in [semtable()].
#'
#' @return An object of class `semtabler`.
#' @examples
#' library(lavaan)
#' HS <- "visual  =~ x1 + x2 + x3
#'        textual =~ x4 + x5 + x6
#'        speed   =~ x7 + x8 + x9"
#' configural <- cfa(HS, data = HolzingerSwineford1939, group = "school")
#' metric <- cfa(HS, data = HolzingerSwineford1939, group = "school",
#'               group.equal = "loadings")
#' scalar <- cfa(HS, data = HolzingerSwineford1939, group = "school",
#'               group.equal = c("loadings", "intercepts"))
#' compare_fit(Configural = configural, Metric = metric, Scalar = scalar)
#' @export
compare_fit <- function(...,
                        model_names = NULL,
                        indices = "auto",
                        nested = TRUE,
                        deltas = c("cfi", "rmsea"),
                        method = "default",
                        robust = TRUE,
                        rmsea_ci = FALSE,
                        stars = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
                        digits = 2,
                        fit_digits = 3,
                        title = NULL,
                        notes = NULL,
                        auto_notes = TRUE,
                        include_warnings = TRUE) {
  models <- collect_models(...)
  for (i in seq_along(models)) check_model(models[[i]], sprintf("model %d", i))
  nm <- resolve_model_names(models, model_names)
  src <- vapply(models, function(m) if (is_mplus(m)) "Mplus" else "lavaan", character(1))
  mixture <- vapply(models, function(m) is_mplus(m) && mplus_blocks(m$parameters$unstandardized)$kind == "class",
                    logical(1))
  if (length(models) < 2L || any(mixture) || length(unique(src)) > 1L) nested <- FALSE
  auto <- identical(indices, "auto")
  if (auto) {
    indices <- if (all(mixture)) c("logl", "npar", "aic", "bic", "bic2", "entropy",
                                   "min_class", "vlmr", "lmr", "blrt")
               else c("chisq", "cfi", "tli", "rmsea", "srmr")
  }
  if (any(mixture)) deltas <- character()

  order_key <- vapply(models, function(m) {
    if (is_mplus(m)) {
      s <- m$summaries
      if (all(mixture)) suppressWarnings(as.numeric(s$Parameters %||% NA))
      else suppressWarnings(as.numeric(s$ChiSqM_DF %||% NA))
    } else model_df(m)
  }, numeric(1))
  ord <- order(order_key)
  models <- models[ord]
  nm <- nm[ord]

  fits <- lapply(models, model_fit, indices = indices, robust = robust)
  no_test <- vapply(models, lavaan_no_test, logical(1))
  if (auto) {   # drop indices that no model has (keep them all if none has any)
    has <- vapply(indices, function(k) any(vapply(fits, function(f)
      any(!is.na(f$value[tolower(f$index) == tolower(k)])), logical(1))), logical(1))
    if (any(has)) indices <- indices[has]
  }
  any_scaled <- any(vapply(fits, function(f) isTRUE(attr(f, "scaled")), logical(1)))

  lrt <- NULL
  lrt_method <- NULL
  # a difference test needs a test statistic in every model, the same
  # observed variables, the same data, and all models scaled or none
  ov_differ <- FALSE; data_differ <- FALSE; scaled_mixed <- FALSE
  lav_nested <- nested && all(src == "lavaan") && length(models) > 1L
  if (lav_nested && !any(no_test)) {
    ovs <- lapply(models, function(m) sort(unique(unlist(lavaan::lavNames(m, "ov")))))
    ov_differ <- !all(vapply(ovs, identical, logical(1), ovs[[1]]))
    if (!ov_differ) data_differ <- !same_sample_stats(models)
    if (!ov_differ && !data_differ) {
      sc <- vapply(models, lavaan_has_scaled_test, logical(1))
      scaled_mixed <- any(sc) && !all(sc)
    }
  }
  if (lav_nested && !any(no_test) && !ov_differ && !data_differ && !scaled_mixed) {
    lrt <- tryCatch(
      lavaan_lrt(models, nm, method),
      error = function(e) {
        warning("Chi-square difference test failed: ", conditionMessage(e), call. = FALSE)
        NULL
      })
    lrt_method <- if (!is.null(lrt)) attr(lrt, "heading") else NULL
  } else if (nested && all(src == "Mplus")) {
    ml <- mplus_lrt(models)
    lrt <- data.frame(`Chisq diff` = ml$chisq_diff, `Df diff` = ml$df_diff,
                      `Pr(>Chisq)` = ml$p, check.names = FALSE)
    meths <- unique(stats::na.omit(ml$method))
    attr(lrt, "mplus_methods") <- meths
  }

  ## columns
  flabs <- default_fit_labels
  col_labels <- vapply(indices, function(i) {
    k <- tolower(i)
    l <- if (k %in% names(flabs)) flabs[[k]] else toupper(i)
    if (k == "rmsea" && rmsea_ci) l <- paste0(l, " [90% CI]")
    l
  }, character(1))
  lrt_cols <- if (!is.null(lrt)) c("{Delta}{chi2}", "{Delta}df", "p") else character()
  delta_cols <- if (length(models) > 1L && length(deltas)) paste0("{Delta}", toupper(deltas)) else character()
  all_cols <- c(col_labels, lrt_cols, delta_cols)

  header <- list(list(cells = lapply(unname(all_cols), function(t) list(text = t, span = 1L)),
                      rule = FALSE, italic = FALSE, stub = "Model"))

  get_val <- function(f, key) {
    r <- f[tolower(f$index) == key, , drop = FALSE]
    if (nrow(r)) r$value[1] else NA_real_
  }

  body <- list()
  for (i in seq_along(models)) {
    cells <- list()
    for (k in seq_along(indices)) {
      key <- tolower(indices[k])
      if (key %in% c("n", "ntotal")) key <- "nobs"
      fr <- fits[[i]][tolower(fits[[i]]$index) == key, , drop = FALSE]
      txt <- if (nrow(fr) && !is.na(fr$value[1])) format_fit(fr[1, ], key, digits, fit_digits, rmsea_ci, stars) else ""
      cells[[length(cells) + 1L]] <- list(text = txt, span = 1L)
    }
    if (!is.null(lrt)) {
      if (i == 1L) {
        for (j in 1:3) cells[[length(cells) + 1L]] <- list(text = "", span = 1L)
      } else {
        cd <- lrt_col(lrt, "Chisq diff")[i]
        dd <- lrt_col(lrt, "Df diff")[i]
        pp <- lrt_col(lrt, "Pr(>Chisq)")[i]
        ddt <- if (!is.na(dd) && abs(dd - round(dd)) < 1e-8) format(round(dd)) else fmt_num(dd, 2)
        cells[[length(cells) + 1L]] <- list(text = paste0(fmt_num(cd, digits), star_string(pp, stars)), span = 1L)
        cells[[length(cells) + 1L]] <- list(text = ddt, span = 1L)
        cells[[length(cells) + 1L]] <- list(text = fmt_p(pp), span = 1L)
      }
    }
    if (length(delta_cols)) {
      for (d in deltas) {
        txt <- ""
        if (i > 1L) {
          dv <- get_val(fits[[i]], tolower(d)) - get_val(fits[[i - 1L]], tolower(d))
          txt <- fmt_num(dv, fit_digits)
        }
        cells[[length(cells) + 1L]] <- list(text = txt, span = 1L)
      }
    }
    body[[length(body) + 1L]] <- list(type = "data", label = nm[i], indent = 0L, cells = cells)
  }

  note_vec <- character()
  if (auto_notes) {
    mm <- attr(lrt, "mplus_methods")
    if (!is.null(mm)) {
      if ("satorra.bentler.2001" %in% mm) {
        note_vec <- c(note_vec, "{Delta}{chi2}: Satorra-Bentler (2001) scaled difference from Mplus scaling correction factors.")
      }
      if ("DIFFTEST" %in% mm) {
        note_vec <- c(note_vec, "{Delta}{chi2}: Mplus DIFFTEST.")
      }
      if ("difftest_missing" %in% mm) {
        note_vec <- c(note_vec, "No {Delta}{chi2} for WLSMV/ULSMV models without DIFFTEST output; rerun the restricted model in Mplus with DIFFTEST.")
      }
    }
    if (any(mixture)) {
      note_vec <- c(note_vec, "VLMR, LMR and BLRT p values test k classes against k - 1 classes.")
    }
    if (!is.null(lrt) && is.null(mm)) {
      note_vec <- c(note_vec, paste0(
        "Difference tests compare each model with the one above it",
        if (!is.null(lrt_method) && any(grepl("method", lrt_method)))
          paste0(" (", lrt_method_label(sub(".*method = [^A-Za-z0-9]*([A-Za-z0-9._]+).*", "\\1",
                                            grep("method", lrt_method, value = TRUE)[1])), ")")
        else "", "."))
    }
    if (ov_differ) {
      note_vec <- c(note_vec, paste("No {chi2} difference tests: the models use different observed",
                                    "variables, so they are not nested."))
    }
    if (data_differ) {
      note_vec <- c(note_vec, paste("No {chi2} difference tests: the models are fitted to different",
                                    "data (their sample statistics differ), so they are not nested."))
    }
    if (scaled_mixed) {
      note_vec <- c(note_vec, paste("No {chi2} difference tests: the models mix scaled and unscaled",
                                    "test statistics; fit them with the same estimator and test."))
    }
    if (any(no_test)) {
      note_vec <- c(note_vec, paste0(
        "No {chi2} or fit indices",
        if (length(models) > 1L && !all(no_test)) paste0(" for ", paste(nm[no_test], collapse = ", ")) else "",
        ": fitted with test = \"none\"",
        if (lav_nested) "; no difference tests." else "."))
    }
    if (shows_stars(body, stars)) {
      note_vec <- c(note_vec, star_note(stars))
    }
    if (any_scaled && all(src == "lavaan")) {
      note_vec <- c(note_vec, paste0(
        "Scaled {chi2} and robust CFI, TLI and RMSEA reported where available",
        if (!is.null(lrt)) "; {Delta}{chi2} is the scaled difference test." else "."))
    }
    if (any(src == "Mplus")) {
      ests <- unique(vapply(models[src == "Mplus"], function(m) toupper(m$summaries$Estimator %||% "?"), character(1)))
      note_vec <- c(note_vec, paste0("Fit statistics as printed by Mplus (estimator: ",
                                     paste(ests, collapse = ", "), ")."))
    }
  }
  if (auto_notes) note_vec <- c(note_vec, saturated_note(models, nm))
  if (isTRUE(include_warnings)) note_vec <- c(note_vec, model_warning_notes(models, nm))
  note_vec <- c(note_vec, notes)

  structure(list(
    title = title,
    ncol = 1L + length(all_cols),
    header = header,
    body = body,
    notes = note_vec,
    align = c("l", rep("c", length(all_cols))),
    meta = list(models = nm, lrt = lrt)
  ), class = c("semtabler", "semtabler_compare"))
}

lrt_col <- function(lrt, name) {
  nms <- names(lrt)
  hit <- which(nms == name)
  if (!length(hit)) hit <- which(gsub("[^a-z]", "", tolower(nms)) == gsub("[^a-z]", "", tolower(name)))
  if (!length(hit)) return(rep(NA_real_, nrow(lrt)))
  as.numeric(lrt[[hit[1]]])
}

# Run lavaan::lavTestLRT() so that lavaan's own messages and row names use
# the table's model names. Without names, lavaan labels each model by
# deparsing the call, and do.call() puts whole model objects in that call.
# The argument is `model.names` in older lavaan (0.6-17 has it) and
# `model_names` in newer versions (0.7-4 and the GitHub version have it);
# with neither, the models are passed as symbols bound to their names, so
# the deparsed labels are the names themselves.
lavaan_lrt <- function(models, nm, method = "default") {
  fn <- names(formals(lavaan::lavTestLRT))
  args <- list(method = method)
  if ("model_names" %in% fn) {
    return(do.call(lavaan::lavTestLRT, c(unname(models), args, list(model_names = nm))))
  }
  if ("model.names" %in% fn) {
    return(do.call(lavaan::lavTestLRT, c(unname(models), args, list(model.names = nm))))
  }
  lavaan_lrt_symbols(models, nm, method)
}

lavaan_lrt_symbols <- function(models, nm, method = "default") {
  env <- new.env(parent = asNamespace("lavaan"))
  syms <- lapply(seq_along(models), function(i) {
    assign(nm[i], models[[i]], envir = env)
    as.name(nm[i])
  })
  cl <- as.call(c(list(quote(lavaan::lavTestLRT)), syms, list(method = method)))
  eval(cl, env)
}

## Readable name for a lavTestLRT() method, e.g. "satorra.2000" ->
## "Satorra 2000", "satorra.bentler.2010" -> "Satorra-Bentler 2010".
lrt_method_label <- function(method) {
  known <- c(satorra.bentler.2001 = "Satorra-Bentler 2001",
             satorra.bentler.2010 = "Satorra-Bentler 2010",
             satorra.2000 = "Satorra 2000",
             mean.var.adjusted.plrt = "mean- and variance-adjusted PLRT",
             browne.residual.adf = "Browne residual-based, ADF",
             browne.residual.nt = "Browne residual-based, normal theory",
             standard = "standard")
  key <- tolower(method)
  if (key %in% names(known)) return(unname(known[[key]]))
  x <- gsub("[._]+", " ", method)
  x <- gsub("\\b(satorra|bentler|browne|yuan|chan|satterthwaite)\\b", "\\U\\1", x, perl = TRUE)
  x <- gsub("\\b([A-Z])([A-Z]+)\\b", "\\1\\L\\2", x, perl = TRUE)
  gsub("(Satorra|Yuan) (Bentler|Chan)", "\\1-\\2", x)
}

## TRUE when the lavaan models were fitted to the same sample statistics
## (covariances and thresholds per group, matched by variable name).
same_sample_stats <- function(models) {
  get <- function(m) {
    ss <- tryCatch(lavaan::lavInspect(m, "sampstat"), error = function(e) NULL)
    if (is.null(ss)) return(NULL)
    if (!is.null(ss$cov) || !is.null(ss$res.cov)) ss <- list(ss)    # one group
    lapply(ss, function(g) {
      cv <- if (!is.null(g$cov)) g$cov else g$res.cov
      if (is.null(cv)) return(NULL)
      cv <- unclass(cv)
      o <- order(rownames(cv))
      list(cov = cv[o, o, drop = FALSE],
           th = if (!is.null(g$th)) sort(unclass(g$th)) else NULL)
    })
  }
  st <- lapply(models, get)
  if (any(vapply(st, is.null, logical(1)))) return(TRUE)       # cannot tell: assume same
  ref <- st[[1]]
  n1 <- lavaan::lavInspect(models[[1]], "ntotal")
  for (k in seq_along(st)[-1]) {
    if (lavaan::lavInspect(models[[k]], "ntotal") != n1) return(FALSE)
    if (length(st[[k]]) != length(ref)) return(FALSE)
    for (g in seq_along(ref)) {
      a <- ref[[g]]; b <- st[[k]][[g]]
      if (!identical(dimnames(a$cov), dimnames(b$cov))) return(FALSE)
      if (!isTRUE(all.equal(a$cov, b$cov, tolerance = 1e-6, check.attributes = FALSE))) return(FALSE)
      if (!is.null(a$th) && !is.null(b$th) &&
          !isTRUE(all.equal(a$th, b$th, tolerance = 1e-6, check.attributes = FALSE))) return(FALSE)
    }
  }
  TRUE
}

## TRUE when a lavaan model has a scaled test statistic.
lavaan_has_scaled_test <- function(model) {
  fm <- tryCatch(lavaan::fitMeasures(model, "chisq.scaled"), error = function(e) NA_real_)
  length(fm) > 0L && is.finite(fm[[1]])
}
