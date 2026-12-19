## Table builder: turns lavaan models into a format-neutral table "spec"
## that the renderers (HTML, LaTeX, Markdown, Word, text) draw.

default_param_labels <- c(
  loadings = "Factor loadings",
  regressions = "Regressions",
  intercepts = "Intercepts",
  means = "Means",
  thresholds = "Thresholds",
  scales = "Scaling factors",
  residual_variances = "Residual variances",
  latent_variances = "Latent variances",
  residual_covariances = "Residual covariances",
  latent_covariances = "Latent covariances",
  variances = "Variances",
  covariances = "Covariances",
  rsquare = "{R2}",
  indirect = "Indirect effects",
  defined = "Defined parameters",
  probabilities = "Item-response probabilities"
)

default_params <- c("loadings", "regressions", "thresholds", "probabilities", "means",
                    "intercepts", "latent_variances", "latent_covariances",
                    "variances", "covariances",
                    "residual_variances", "residual_covariances", "indirect",
                    "defined")

stat_labels <- c(est = "Estimate", se = "SE", z = "z", p = "p",
                 ci = "CI", std = "Std.", est_se = "Estimate (SE)")

default_fit_labels <- c(nobs = "N", chisq = "{chi2} (df)", cfi = "CFI",
                        tli = "TLI", rmsea = "RMSEA", srmr = "SRMR",
                        aic = "AIC", bic = "BIC", bic2 = "Adj. BIC",
                        logl = "Log-likelihood", npar = "Parameters",
                        wrmr = "WRMR", entropy = "Entropy",
                        min_class = "Smallest class", vlmr = "VLMR-LRT p",
                        lmr = "LMR-LRT p", blrt = "BLRT p")

auto_fit <- function(info) {
  if (isTRUE(info$mixture)) c("nobs", "logl", "npar", "aic", "bic", "bic2", "entropy")
  else c("nobs", "chisq", "cfi", "tli", "rmsea", "srmr")
}

## ---- number formatting --------------------------------------------------

## keep_sign: a negative value that rounds to zero prints as -0.00 (used for
## CI bounds, so an interval that crosses zero shows it)
fmt_num <- function(x, digits = 2, leading_zero = TRUE, keep_sign = FALSE) {
  out <- ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
  zero <- formatC(0, format = "f", digits = digits)
  negzero <- out == formatC(-0, format = "f", digits = digits) | out == paste0("-", zero)
  out[negzero] <- zero
  if (keep_sign) out[negzero & !is.na(x) & x < 0] <- paste0("-", zero)
  if (!leading_zero) out <- sub("^(-?)0\\.", "\\1.", out)
  out
}

fmt_p <- function(p, digits = 3) {
  out <- ifelse(is.na(p), "",
                ifelse(p < 10^-digits, paste0("<", sub("^0", "", formatC(10^-digits, format = "f", digits = digits))),
                       sub("^0", "", formatC(p, format = "f", digits = digits))))
  out
}

# Does any cell of the table body carry a significance star?
shows_stars <- function(body, stars) {
  if (is.null(stars) || !length(stars)) return(FALSE)
  txt <- unlist(lapply(body, function(r) {
    if (is.null(r$cells)) character() else vapply(r$cells, function(cl) cl$text, character(1))
  }))
  if (!length(txt)) return(FALSE)
  any(vapply(unique(names(stars)), function(sym) any(grepl(sym, txt, fixed = TRUE)), logical(1)))
}

star_note <- function(stars) {
  s <- sort(stars, decreasing = TRUE)
  vals <- vapply(unname(s), function(v) sub("^0", "", format(v)), character(1))
  paste0(paste(paste0(names(s), " p < ", vals), collapse = ", "), ".")
}

star_string <- function(p, stars) {
  if (is.null(stars) || length(stars) == 0) return(rep("", length(p)))
  thr <- sort(stars)                # ascending thresholds
  sym <- names(thr)
  vapply(p, function(pp) {
    if (is.na(pp)) return("")
    hit <- which(pp < thr)
    if (length(hit)) sym[min(hit)] else ""
  }, character(1))
}

## ---- main user function -------------------------------------------------

#' Publication-ready table of one or more lavaan models
#'
#' Places one or more fitted lavaan models side by side, with groups of a
#' multi-group model as adjacent column blocks. Parameters are arranged in
#' sections by type (see [param_types]); indicators are nested under their
#' factor, thresholds under their variable, and so on. A block of fit indices
#' follows. The result prints in the console and, inside R Markdown or Quarto,
#' renders automatically in the document's output format. Use
#' [save_semtable()] or [as_html()], [as_latex()], [as_markdown()],
#' `flextable::as_flextable()` to export.
#'
#' @param ... One or more fitted lavaan models, or Mplus models read with
#'   `MplusAutomation::readModels()` (single `mplus.model` objects or an
#'   `mplus.model.list` read from a folder). Names given here
#'   (e.g. `semtable(Configural = fit1, Metric = fit2)`) become column
#'   headings unless `model_names` is supplied.
#' @param model_names Optional character vector of column headings.
#' @param params Parameter types to show, in display order. See
#'   [param_types]. Types that a model does not contain are skipped.
#'   R-squared is not shown by default; turn it on with `rsquare = TRUE`,
#'   or name `"rsquare"` here. `"all"` includes it.
#' @param rsquare Add the R-squared rows (after the other parameter types)?
#'   Default `FALSE`.
#' @param columns Statistics shown for each model/group: any of `"est"`,
#'   `"se"`, `"z"`, `"p"`, `"ci"`, `"std"` (the fully standardized estimate
#'   next to an unstandardized one), or `"est_se"` (estimate and standard
#'   error in one cell).
#' @param standardized Report standardized estimates (and their SEs) in place
#'   of unstandardized ones: `"none"`, `"std.all"`, `"std.lv"`, or `"std.nox"`.
#' @param groups For multi-group models (or the classes of an Mplus mixture
#'   model), the blocks to show, by label or number. `NULL` shows all.
#' @param fit Fit indices to show under the parameters (see
#'   [sem_fit_measures()]); `NULL` for none. `"auto"` picks N, chi-square,
#'   CFI, TLI, RMSEA and SRMR, or for Mplus mixture models N per class,
#'   log-likelihood, parameters, AIC, BIC, adjusted BIC and entropy.
#' @param robust Report scaled chi-square and robust CFI/TLI/RMSEA when the
#'   estimator provides them (e.g. `MLR`, `WLSMV`).
#' @param rmsea_ci Show the RMSEA confidence interval?
#' @param stars Named numeric vector of p-value thresholds, names being the
#'   symbols; `NULL` for none.
#' @param fixed_mark Symbol appended to fixed (not estimated) parameters, e.g.
#'   marker loadings. `""` to omit, `NULL` to hide fixed parameters entirely.
#' @param digits Decimal places for parameter estimates.
#' @param fit_digits Decimal places for fit indices (chi-square uses
#'   `digits`).
#' @param level Confidence level for `"ci"`.
#' @param indirect Which lavaan defined (`:=`) parameters are indirect
#'   effects, shown in their own "Indirect effects" section with each path
#'   written out (X -> M -> Y). `NULL` (default) detects products of
#'   labeled regression paths that form a chain; see [sem_params()]. When the
#'   table has indirect effects and `columns` is not given, a CI column is
#'   added and filled for the indirect effects only.
#' @param boot_ci Bootstrap confidence interval for models fitted with
#'   `se = "bootstrap"`: `"perc"` (percentile, default), `"bca.simple"`
#'   (bias-corrected), `"basic"` or `"norm"`.
#' @param labels Named character vector relabeling variables and factors,
#'   e.g. `c(x1 = "Visual perception", visual = "Visual")`.
#' @param param_labels Named character vector overriding section titles,
#'   e.g. `c(loadings = "Loadings")`.
#' @param fit_labels Named character vector overriding fit-index labels.
#' @param title Optional table title / caption.
#' @param notes Character vector of extra notes printed under the table.
#' @param auto_notes Add notes on significance stars, fixed parameters, the
#'   estimator and robust statistics?
#' @param include_warnings Add the models' estimation warnings to the note?
#'   For Mplus: the warnings and errors `readModels()` kept (a matrix not
#'   positive definite, untrustworthy standard errors, no convergence),
#'   shortened to their first sentence and the variable or parameter named;
#'   notices about the input, such as shortened variable names, are left
#'   out. For lavaan: non-convergence, or a failed
#'   `lavInspect(fit, "post.check")` (negative variances or a covariance
#'   matrix not positive definite).
#'
#' @return An object of class `semtabler`.
#' @examples
#' library(lavaan)
#' HS <- "visual  =~ x1 + x2 + x3
#'        textual =~ x4 + x5 + x6
#'        speed   =~ x7 + x8 + x9"
#' fit1 <- cfa(HS, data = HolzingerSwineford1939)
#' fit2 <- cfa(HS, data = HolzingerSwineford1939, group = "school")
#' semtable(fit1)
#' semtable(`One group` = fit1, `By school` = fit2,
#'          params = c("loadings", "latent_covariances"))
#' @export
semtable <- function(...,
                     model_names = NULL,
                     params = default_params,
                     rsquare = FALSE,
                     columns = c("est", "se"),
                     standardized = c("none", "std.all", "std.lv", "std.nox"),
                     groups = NULL,
                     fit = "auto",
                     robust = TRUE,
                     rmsea_ci = TRUE,
                     stars = c("*" = 0.05, "**" = 0.01, "***" = 0.001),
                     fixed_mark = "+",
                     digits = 2,
                     fit_digits = 3,
                     level = 0.95,
                     indirect = NULL,
                     boot_ci = c("perc", "bca.simple", "basic", "norm"),
                     labels = NULL,
                     param_labels = NULL,
                     fit_labels = NULL,
                     title = NULL,
                     notes = NULL,
                     auto_notes = TRUE,
                     include_warnings = TRUE) {
  models <- collect_models(...)
  for (i in seq_along(models)) check_model(models[[i]], sprintf("model %d", i))
  model_names <- resolve_model_names(models, model_names)
  standardized <- match.arg(standardized)
  boot_ci <- match.arg(boot_ci)
  columns_given <- !missing(columns)

  if (identical(params, "all")) params <- param_types
  if (isTRUE(rsquare)) params <- union(params, "rsquare")
  bad <- setdiff(params, param_types)
  if (length(bad)) stop("Unknown parameter type(s): ", paste(bad, collapse = ", "),
                        ". See ?param_types.", call. = FALSE)
  columns <- match.arg(columns, names(stat_labels), several.ok = TRUE)
  if (!is.null(stars) && (is.null(names(stars)) || any(names(stars) == ""))) {
    stop("`stars` must be a named numeric vector, e.g. c('*' = .05).", call. = FALSE)
  }
  plabs <- default_param_labels
  plabs[names(param_labels)] <- param_labels
  flabs <- default_fit_labels
  flabs[names(fit_labels)] <- fit_labels

  ## --- build column blocks: one per model x group ---------------------------
  blocks <- list()
  infos <- list()
  fits <- list()
  parts_list <- list()
  for (m in seq_along(models)) {
    mod <- models[[m]]
    parts <- model_parts(mod, standardized = standardized, level = level,
                         indirect = indirect, boot_ci = boot_ci,
                         rsquare = "rsquare" %in% params)
    parts_list[[m]] <- parts
    infos[[m]] <- parts$info
    bl <- parts$blocks
    keep <- seq_len(nrow(bl))
    if (!is.null(groups) && nrow(bl) > 1L) {
      keep <- if (is.numeric(groups)) intersect(groups, keep)
              else which(bl$label %in% groups | bl$key %in% groups)
      if (length(keep) == 0L) {
        stop(sprintf("None of the requested groups are in model '%s'.", model_names[m]),
             call. = FALSE)
      }
    }
    for (g in keep) {
      blocks[[length(blocks) + 1L]] <- list(
        model = m, group = g, group_label = bl$label[g],
        params = parts$params[parts$params$group == g, , drop = FALSE],
        nobs = bl$nobs[g], prop = bl$prop[g]
      )
    }
  }
  no_test <- vapply(models, lavaan_no_test, logical(1))
  fit_dropped <- FALSE
  if (identical(fit, "auto")) {
    canon <- c("nobs", "chisq", "cfi", "tli", "rmsea", "srmr", "logl", "npar",
               "aic", "bic", "bic2", "entropy")
    wanted <- unique(unlist(lapply(infos, auto_fit)))
    fit <- canon[canon %in% wanted]
    # test = "none" in every model: no fit statistics to show
    if (all(no_test)) { fit <- NULL; fit_dropped <- TRUE }
  }
  if (!is.null(fit)) {
    for (m in seq_along(models)) fits[[m]] <- model_fit(models[[m]], setdiff(fit, "nobs"), robust = robust)
  }
  ## --- rows: union of parameters across blocks -----------------------------
  long <- do.call(rbind, lapply(seq_along(blocks), function(b) {
    p <- blocks[[b]]$params
    p <- p[p$param_type %in% params, , drop = FALSE]
    if (is.null(fixed_mark)) p <- p[!p$fixed, , drop = FALSE]
    if (!nrow(p)) return(NULL)
    rk <- row_keys(p)
    data.frame(block = b, p[, c("param_type", "est", "se", "z", "pvalue",
                                "ci_lower", "ci_upper", "std_all", "fixed")],
               subhead = rk$subhead, item = rk$item, first = seq_len(nrow(p)),
               stringsAsFactors = FALSE)
  }))
  # indirect effects get a CI column unless the columns were chosen
  ci_types <- NULL
  has_indirect <- !is.null(long) && any(long$param_type == "indirect")
  if (has_indirect && !columns_given && !"ci" %in% columns) {
    columns <- c(columns, "ci")
    ci_types <- "indirect"
  }
  nstat <- length(columns)

  body <- list()
  if (!is.null(long) && nrow(long)) {
    long$key <- paste(long$param_type, long$subhead, long$item, sep = "\r")
    long$type_order <- match(long$param_type, params)
    first_seen <- tapply(seq_len(nrow(long)), long$key, min)
    long$seen <- first_seen[long$key]
    keys <- unique(long[order(long$type_order, long$seen), c("param_type", "subhead", "item", "key")])
    for (tp in params) {
      kt <- keys[keys$param_type == tp, , drop = FALSE]
      if (!nrow(kt)) next
      body[[length(body) + 1L]] <- list(type = "section", label = plabs[[tp]], indent = 0L)
      last_sub <- NULL
      for (r in seq_len(nrow(kt))) {
        sub <- kt$subhead[r]
        indent <- 1L
        if (!is.na(sub) && sub != "") {
          if (!identical(sub, last_sub)) {
            body[[length(body) + 1L]] <- list(type = "subhead",
                                              label = relabel(sub, labels), indent = 1L)
            last_sub <- sub
          }
          indent <- 2L
        }
        cells <- list()
        for (b in seq_along(blocks)) {
          hit <- long[long$block == b & long$key == kt$key[r], , drop = FALSE]
          vals <- if (nrow(hit)) format_cells(hit[1, ], columns, digits, stars, fixed_mark,
                                              ci_types = ci_types)
                  else rep("", nstat)
          for (v in vals) cells[[length(cells) + 1L]] <- list(text = v, span = 1L)
        }
        body[[length(body) + 1L]] <- list(type = "data",
                                          label = item_label(kt$item[r], tp, labels),
                                          indent = indent, cells = cells)
      }
    }
  }

  ## --- fit block -------------------------------------------------------------
  any_scaled <- FALSE
  if (!is.null(fit) && length(fit)) {
    body[[length(body) + 1L]] <- list(type = "section", label = "Model fit", indent = 0L)
    for (idx in fit) {
      key <- tolower(idx)
      if (key %in% c("n", "ntotal")) key <- "nobs"
      lab <- if (key %in% names(flabs)) flabs[[key]] else toupper(idx)
      if (key == "rmsea" && rmsea_ci) lab <- paste0(lab, " [", round(100 * 0.9), "% CI]")
      cells <- list()
      if (key == "nobs") {
        for (b in seq_along(blocks)) {
          cells[[length(cells) + 1L]] <- list(text = fmt_n(blocks[[b]]$nobs, blocks[[b]]$prop),
                                              span = nstat)
        }
      } else {
        for (m in seq_along(models)) {
          span <- nstat * sum(vapply(blocks, function(bl) bl$model == m, logical(1)))
          fr <- fits[[m]]
          fr <- fr[tolower(fr$index) == key | (key %in% c("chi2", "chisquare") & fr$index == "chisq"), , drop = FALSE]
          txt <- ""
          if (nrow(fr) && !is.na(fr$value[1])) {
            if (isTRUE(attr(fits[[m]], "scaled"))) any_scaled <- TRUE
            txt <- format_fit(fr[1, ], key, digits, fit_digits, rmsea_ci, stars)
          }
          cells[[length(cells) + 1L]] <- list(text = txt, span = span)
        }
      }
      if (all(vapply(cells, function(cl) !nzchar(cl$text), logical(1)))) next
      body[[length(body) + 1L]] <- list(type = "fit", label = lab, indent = 1L, cells = cells)
    }
  }

  ## --- header ----------------------------------------------------------------
  header <- list()
  multi_model <- length(models) > 1L
  multi_group <- any(vapply(blocks, function(b) b$group_label != "", logical(1)))
  if (multi_model) {
    cells <- list()
    for (m in seq_along(models)) {
      nb <- sum(vapply(blocks, function(bl) bl$model == m, logical(1)))
      cells[[m]] <- list(text = model_names[m], span = nb * nstat)
    }
    header[[length(header) + 1L]] <- list(cells = cells, rule = TRUE)
  }
  if (multi_group) {
    cells <- lapply(blocks, function(b) list(text = b$group_label, span = nstat))
    header[[length(header) + 1L]] <- list(cells = cells, rule = TRUE)
  }
  slab <- stat_labels[columns]
  if ("ci" %in% columns) slab[["ci"]] <- paste0(round(100 * level), "% CI")
  if (standardized != "none") {
    slab[slab == "Estimate"] <- "Std. Est."
    slab[slab == "Estimate (SE)"] <- "Std. Est. (SE)"
  }
  cells <- list()
  for (b in seq_along(blocks)) for (s in unname(slab)) cells[[length(cells) + 1L]] <- list(text = s, span = 1L)
  header[[length(header) + 1L]] <- list(cells = cells, rule = FALSE, italic = TRUE)

  ## --- notes -----------------------------------------------------------------
  note_vec <- character()
  if (auto_notes) {
    if (shows_stars(body, stars)) {
      note_vec <- c(note_vec, star_note(stars))
    }
    any_fixed <- !is.null(long) && any(long$fixed)
    if (!is.null(fixed_mark) && nzchar(fixed_mark) && any_fixed) {
      note_vec <- c(note_vec, paste0(fixed_mark, " Fixed parameter."))
    }
    if (standardized != "none") {
      note_vec <- c(note_vec, sprintf("Standardized estimates (%s) with their standard errors.",
                                      standardized))
    }
    ests <- vapply(infos, function(i) {
      if (is.null(i$se_note)) i$estimator else paste(i$estimator, "with", i$se_note)
    }, character(1))
    est_txt <- if (length(unique(ests)) == 1L) paste0("Estimator: ", ests[1], ".")
               else paste0("Estimators: ", paste(paste0(model_names, " = ", ests), collapse = "; "), ".")
    note_vec <- c(note_vec, est_txt)
    if (!is.null(fit) && length(fit)) note_vec <- c(note_vec, saturated_note(models, model_names))
    note_vec <- c(note_vec, none_notes(no_test, model_names, fit_shown = !is.null(fit) && length(fit) > 0L,
                                       fit_dropped = fit_dropped))
    srcs <- vapply(infos, function(i) if (is.null(i$source)) "lavaan" else i$source, character(1))
    if (any_scaled && any(srcs == "lavaan")) {
      note_vec <- c(note_vec,
                    "Scaled {chi2} and robust CFI, TLI and RMSEA reported where available.")
    }
    if (any(srcs == "Mplus")) {
      note_vec <- c(note_vec, "Mplus estimates and fit statistics as printed by Mplus.")
      # parameter CIs: Mplus's own (CINTERVAL) or Wald from Mplus SEs
      if ("ci" %in% columns && !(has_indirect && !is.null(ci_types))) {
        sec <- if (standardized == "none") "unstandardized" else mplus_std_section[[standardized]]
        mp <- models[srcs == "Mplus"]
        own <- vapply(mp, function(m) !is.null(m$parameters[[paste0("ci.", sec)]]), logical(1))
        lvl <- as.character(level) %in% c("0.9", "0.95", "0.99")
        txt <- if (all(own) && lvl) {
          kinds <- unique(vapply(mp, function(m) mplus_ci_kind(m)$kind, character(1)))
          paste0(round(100 * level), "% CI as printed by Mplus",
                 if (identical(kinds, "boot")) " (percentile bootstrap)"
                 else if (identical(kinds, "bcboot")) " (bias-corrected bootstrap)" else "", ".")
        } else if (!any(own) || !lvl) {
          paste0(round(100 * level), "% CI: Wald interval from the Mplus estimate and SE.")
        } else {
          paste0(round(100 * level), "% CI as printed by Mplus where OUTPUT requested CINTERVAL; ",
                 "otherwise Wald interval from the Mplus estimate and SE.")
        }
        note_vec <- c(note_vec, txt)
      }
    }
    if (any(vapply(infos, function(i) isTRUE(i$mixture), logical(1)))) {
      note_vec <- c(note_vec, "N for each class is the model-estimated class count (proportion).")
    }
    if (has_indirect && "ci" %in% columns) {
      note_vec <- c(note_vec, indirect_ci_note(models, model_names, level, boot_ci,
                                               standardized, only = !is.null(ci_types)))
    }
  }
  if (isTRUE(include_warnings)) note_vec <- c(note_vec, model_warning_notes(models, model_names))
  note_vec <- c(note_vec, notes)

  structure(list(
    title = title,
    ncol = 1L + nstat * length(blocks),
    header = header,
    body = body,
    notes = note_vec,
    align = c("l", rep("c", nstat * length(blocks))),
    meta = list(models = model_names, columns = columns, blocks = lapply(blocks, function(b)
      b[c("model", "group", "group_label")]), standardized = standardized)
  ), class = c("semtabler", "semtabler_spec"))
}

collect_models <- function(...) {
  models <- expand_efa_lists(unwrap_mplus_objects(list(...)))
  if (length(models) == 1L && is.list(models[[1]]) && !inherits(models[[1]], "lavaan") &&
      !is_mplus(models[[1]]) && !is_mplus_list(models[[1]])) {
    models <- models[[1]]
  }
  if (length(models) == 0L) {
    stop("Supply at least one fitted lavaan model or Mplus model.", call. = FALSE)
  }
  expand_model_list(models)
}

## lavaan::efa() with several factor counts returns an "efaList": one fitted
## model per count (nf1, nf2, ...) plus a loadings summary. Replace it by its
## models, named "1 factor", "2 factors", ... (prefixed by the argument
## name when one was given).
expand_efa_lists <- function(models) {
  if (!any(vapply(models, inherits, logical(1), "efaList"))) return(models)
  nms <- names(models)
  if (is.null(nms)) nms <- rep("", length(models))
  out <- list(); out_nm <- character()
  for (i in seq_along(models)) {
    m <- models[[i]]
    if (inherits(m, "efaList")) {
      fits <- Filter(function(x) inherits(x, "lavaan"), unclass(m))
      k <- vapply(fits, function(f) length(lavaan::lavNames(f, "lv")), integer(1))
      lab <- paste(k, ifelse(k == 1L, "factor", "factors"))
      if (nzchar(nms[i])) lab <- paste0(nms[i], ": ", lab)
      out <- c(out, unname(fits)); out_nm <- c(out_nm, lab)
    } else {
      out <- c(out, list(m)); out_nm <- c(out_nm, nms[i])
    }
  }
  names(out) <- out_nm
  out
}

fmt_n <- function(n, prop = NA) {
  if (is.null(n) || is.na(n)) return("")
  txt <- if (abs(n - round(n)) < 1e-8) format(round(n)) else formatC(n, format = "f", digits = 1)
  if (!is.null(prop) && !is.na(prop)) txt <- paste0(txt, " (", fmt_num(prop, 2, leading_zero = FALSE), ")")
  txt
}

resolve_model_names <- function(models, model_names) {
  n <- length(models)
  if (!is.null(model_names)) {
    if (length(model_names) != n) {
      stop(sprintf("`model_names` has %d element(s) but %d model(s) were supplied.",
                   length(model_names), n), call. = FALSE)
    }
    return(as.character(model_names))
  }
  nm <- names(models)
  if (is.null(nm)) nm <- rep("", n)
  nm[is.na(nm)] <- ""
  for (i in which(nm == "")) {
    t <- if (is_mplus(models[[i]])) models[[i]]$summaries$Title else NULL
    nm[i] <- if (!is.null(t) && !is.na(t) && nzchar(trimws(t))) trimws(t) else paste("Model", i)
  }
  nm
}

relabel <- function(x, labels) {
  if (is.null(labels)) return(x)
  hit <- x %in% names(labels)
  x[hit] <- unname(labels[x[hit]])
  x
}

row_keys <- function(p) {
  sub <- rep("", nrow(p))
  item <- p$lhs
  if ("path" %in% names(p)) {
    ind <- p$param_type == "indirect" & !is.na(p$path)
    item[ind] <- p$path[ind]
  }
  nest <- p$param_type %in% c("loadings", "regressions", "thresholds", "probabilities")
  sub[nest] <- p$lhs[nest]
  item[nest] <- p$rhs[nest]
  cov <- p$param_type %in% c("latent_covariances", "residual_covariances", "covariances")
  item[cov] <- paste(p$lhs[cov], p$rhs[cov], sep = "\t")
  list(subhead = sub, item = item)
}

item_label <- function(item, type, labels) {
  if (type %in% c("latent_covariances", "residual_covariances", "covariances")) {
    parts <- strsplit(item, "\t", fixed = TRUE)[[1]]
    return(paste(relabel(parts[1], labels), "{cov}", relabel(parts[2], labels)))
  }
  if (type %in% c("thresholds", "probabilities")) return(item)
  if (type == "indirect" && grepl("\t", item, fixed = TRUE)) {
    parts <- strsplit(item, "\t", fixed = TRUE)[[1]]
    return(paste(relabel(parts, labels), collapse = " {to} "))
  }
  relabel(item, labels)
}

## Note on the confidence intervals shown for indirect effects.
indirect_ci_note <- function(models, model_names, level, boot_ci, standardized, only) {
  kinds <- c(perc = "percentile", bca.simple = "bias-corrected", basic = "basic",
             norm = "normal-approximation")
  desc <- vapply(models, function(m) {
    if (is_mplus(m)) {
      ck <- mplus_ci_kind(m)
      if (!as.character(level) %in% c("0.9", "0.95", "0.99")) ck$kind <- "none"
      dr <- if (is.na(ck$draws)) "" else paste0(", ", format(ck$draws, big.mark = ","), " draws")
      return(switch(ck$kind,
        boot = paste0("percentile bootstrap", dr, ", as printed by Mplus"),
        bcboot = paste0("bias-corrected bootstrap", dr, ", as printed by Mplus"),
        symmetric = "symmetric, as printed by Mplus",
        if (is.na(ck$draws)) "delta method" else
          paste0("normal approximation with bootstrap standard errors", dr)))
    }
    opts <- lavaan::lavInspect(m, "options")
    if (!identical(opts$se, "bootstrap") || standardized != "none") {
      return("delta method")
    }
    b <- tryCatch(nrow(lavaan::lavInspect(m, "boot")), error = function(e) NULL)
    if (is.null(b) || !length(b)) b <- opts$bootstrap
    sprintf("%s bootstrap, %s draws", kinds[[boot_ci]], format(b, big.mark = ","))
  }, character(1))
  lead <- sprintf("%d%% CI%s: ", round(100 * level), if (only) " for indirect effects" else "")
  body <- if (length(unique(desc)) == 1L) desc[1]
          else paste(paste0(model_names, ", ", desc), collapse = "; ")
  paste0(lead, body, ".")
}

format_cells <- function(row, columns, digits, stars, fixed_mark, ci_types = NULL) {
  fixed <- isTRUE(row$fixed)
  r2 <- row$param_type == "rsquare"
  mark <- if (fixed && !is.null(fixed_mark)) fixed_mark else ""
  # probabilities are tested against 0 by Mplus, which is not informative
  st <- if (fixed || r2 || row$param_type == "probabilities") "" else star_string(row$pvalue, stars)
  est <- paste0(fmt_num(row$est, digits), st, mark)
  vapply(columns, function(col) {
    switch(col,
      est = est,
      se = if (fixed || r2) "" else fmt_num(row$se, digits),
      z = if (fixed || r2) "" else fmt_num(row$z, digits),
      p = if (fixed || r2) "" else fmt_p(row$pvalue),
      ci = if (fixed || r2 || is.na(row$ci_lower) ||
               (!is.null(ci_types) && !row$param_type %in% ci_types)) "" else
        paste0("[", fmt_num(row$ci_lower, digits, keep_sign = TRUE), ", ",
               fmt_num(row$ci_upper, digits, keep_sign = TRUE), "]"),
      std = if (r2) "" else fmt_num(row$std_all, digits),
      est_se = if (fixed || r2 || is.na(row$se)) est else
        paste0(est, " (", fmt_num(row$se, digits), ")"),
      "")
  }, character(1), USE.NAMES = FALSE)
}

format_fit <- function(fr, key, digits, fit_digits, rmsea_ci, stars) {
  if (key == "chisq") {
    df <- fr$df
    dft <- if (abs(df - round(df)) < 1e-8) format(round(df)) else fmt_num(df, 2)
    return(paste0(fmt_num(fr$value, digits), star_string(fr$pvalue, stars), " (", dft, ")"))
  }
  if (key %in% c("aic", "bic", "bic2", "abic", "logl", "ll")) return(fmt_num(fr$value, digits))
  if (key %in% c("npar", "parameters", "nobs")) return(format(round(fr$value)))
  if (key %in% c("vlmr", "lmr", "blrt")) return(fmt_p(fr$value))
  txt <- fmt_num(fr$value, fit_digits)
  if (key == "rmsea" && rmsea_ci && !is.na(fr$ci_lower)) {
    txt <- paste0(txt, " [", fmt_num(fr$ci_lower, fit_digits), ", ",
                  fmt_num(fr$ci_upper, fit_digits), "]")
  }
  txt
}


## Note for models with no degrees of freedom left: their fit statistics are
## perfect by construction.
## Note for lavaan models fitted with test = "none".
none_notes <- function(no_test, model_names, fit_shown = TRUE, fit_dropped = FALSE) {
  # se = "none" is already named in the estimator note
  out <- character()
  if (any(no_test) && (fit_shown || fit_dropped)) {
    out <- c(out, paste0("No {chi2} or fit indices", if (length(no_test) > 1L && !all(no_test))
      paste0(" for ", paste(model_names[no_test], collapse = ", ")) else "",
      ": fitted with test = \"none\"."))
  }
  out
}

saturated_note <- function(models, model_names) {
  df <- vapply(models, model_df, numeric(1))
  sat <- !is.na(df) & df == 0
  if (!any(sat)) return(character())
  who <- if (length(models) == 1L) "Saturated model" else
    paste0("Saturated model", if (sum(sat) > 1L) "s" else "", " (", paste(model_names[sat], collapse = ", "), ")")
  paste0(who, ": df = 0, so {chi2} and the fit indices are not informative.")
}
