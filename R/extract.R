## Extraction layer: everything here reads lavaan objects ONLY through
## lavaan's exported functions (parameterEstimates, standardizedSolution,
## fitMeasures, lavInspect, lavNames, lavTestLRT). No S4 slot access.

#' Parameter types recognized by semtabler
#'
#' The names used in the `params` argument of [semtable()] and in the
#' `param_type` column returned by [sem_params()].
#'
#' * `loadings` (`=~`)
#' * `regressions` (`~`)
#' * `intercepts` (`~1` on observed outcomes and indicators)
#' * `means` (`~1` on latent variables and on exogenous observed variables)
#' * `thresholds` (`|`, ordered-categorical indicators)
#' * `scales` (`~*~`, scaling factors for ordered indicators)
#' * `residual_variances` (`~~`, observed outcome or indicator with itself)
#' * `latent_variances` (`~~`, latent variable with itself)
#' * `variances` (`~~`, exogenous observed variable with itself: a predictor
#'   only, or a variable that appears only in covariances)
#' * `residual_covariances` (`~~`, two observed variables, at least one an
#'   outcome or indicator)
#' * `latent_covariances` (`~~`, two latent variables)
#' * `covariances` (`~~`, two exogenous observed variables)
#'
#' Exogenous covariates under lavaan's `fixed.x = TRUE` are left out: their
#' means, variances and covariances are the sample values, not estimates.
#' * `rsquare` (R-squared of endogenous variables)
#' * `indirect` (lavaan `:=` parameters defined as a product of labeled
#'   regression paths that form a chain, such as `ab := a*b`; see
#'   [sem_params()])
#' * `defined` (`:=`, other user-defined parameters; Mplus `MODEL CONSTRAINT` new
#'   parameters)
#' * `probabilities` (Mplus mixtures: item-response probabilities per class,
#'   from `RESULTS IN PROBABILITY SCALE`)
#'
#' @format A character vector.
#' @export
param_types <- c("loadings", "regressions", "intercepts", "means",
                 "thresholds", "scales", "residual_variances",
                 "latent_variances", "variances", "residual_covariances",
                 "latent_covariances", "covariances", "rsquare", "indirect", "defined",
                 "probabilities")

check_lavaan <- function(x, arg = "model") {
  if (!inherits(x, "lavaan")) {
    stop(sprintf("`%s` must be a fitted lavaan model (class 'lavaan'), not '%s'.",
                 arg, paste(class(x), collapse = "/")), call. = FALSE)
  }
  if (!isTRUE(lavaan::lavInspect(x, "converged"))) {
    warning(sprintf("`%s` did not converge; estimates may be meaningless.", arg),
            call. = FALSE)
  }
  invisible(x)
}

## Observed variables that are neither regression outcomes nor indicators:
## predictors only, or variables that appear only in covariances. Their
## parameters are means, variances and covariances, not intercepts and
## residuals.
exogenous_observed <- function(model) {
  nm <- function(type) unique(unlist(lavaan::lavNames(model, type)))
  setdiff(nm("ov"), union(nm("eqs.y"), nm("ov.ind")))
}

classify_params <- function(lhs, op, rhs, lv, ox = character()) {
  type <- rep(NA_character_, length(op))
  lhs_lv <- lhs %in% lv
  rhs_lv <- rhs %in% lv
  type[op == "=~"] <- "loadings"
  type[op == "~"] <- "regressions"
  type[op == "~1" & !lhs_lv] <- "intercepts"
  type[op == "~1" & lhs_lv] <- "means"
  type[op == "|"] <- "thresholds"
  type[op == "~*~"] <- "scales"
  type[op == "r2"] <- "rsquare"
  type[op == ":="] <- "defined"
  same <- op == "~~" & lhs == rhs
  diff <- op == "~~" & lhs != rhs
  type[same & lhs_lv] <- "latent_variances"
  type[same & !lhs_lv] <- "residual_variances"
  type[diff & (lhs_lv & rhs_lv)] <- "latent_covariances"
  type[diff & !(lhs_lv & rhs_lv)] <- "residual_covariances"
  # exogenous observed variables
  lhs_x <- lhs %in% ox
  type[op == "~1" & lhs_x] <- "means"
  type[same & lhs_x] <- "variances"
  type[diff & lhs_x & rhs %in% ox] <- "covariances"
  type
}

## An indirect effect is a product of labeled regression paths that link up
## into a chain: a*b with M ~ a*X and Y ~ b*M is X -> M -> Y. Returns the
## variables along the path, or NULL when the expression is anything else.
trace_indirect <- function(expr, pe) {
  e <- gsub("[[:space:]()]", "", expr)
  if (!nzchar(e) || grepl("[^A-Za-z0-9._*]", e)) return(NULL)
  f <- strsplit(e, "*", fixed = TRUE)[[1]]
  if (length(f) < 2L || any(!nzchar(f)) || anyDuplicated(f)) return(NULL)
  reg <- pe[pe$op == "~" & !is.na(pe$label) & pe$label != "", c("lhs", "rhs", "label", "group")]
  edges <- lapply(f, function(l) {
    r <- unique(reg[reg$label == l, c("lhs", "rhs")])
    if (nrow(r) != 1L) return(NULL)
    c(from = r$rhs, to = r$lhs)
  })
  if (any(vapply(edges, is.null, logical(1)))) return(NULL)
  from <- vapply(edges, `[[`, "", "from")
  to <- vapply(edges, `[[`, "", "to")
  start <- which(!from %in% to)
  if (length(start) != 1L) return(NULL)
  path <- c(from[start], to[start])
  used <- start
  while (length(used) < length(edges)) {
    nxt <- setdiff(which(from == path[length(path)]), used)
    if (length(nxt) != 1L) return(NULL)
    path <- c(path, to[nxt]); used <- c(used, nxt)
  }
  if (anyDuplicated(path)) return(NULL)
  grp <- Reduce(intersect, lapply(f, function(l) unique(reg$group[reg$label == l])))
  attr(path, "group") <- grp
  path
}

#' Tidy parameter estimates from a lavaan model
#'
#' Returns one row per parameter (per group), classified by parameter type,
#' with unstandardized and standardized estimates. Fixed parameters are
#' flagged. Only lavaan's exported functions are used, so the result is
#' stable across lavaan versions.
#'
#' @param model A fitted lavaan model, or an Mplus model read with
#'   `MplusAutomation::readModels()`.
#' @param standardized Which estimate goes in the `est` column: `"none"`
#'   (unstandardized), or a standardization type passed to
#'   [lavaan::standardizedSolution()]: `"std.all"`, `"std.lv"` or `"std.nox"`.
#'   For standardized solutions the standard errors, z, p values and
#'   confidence intervals are those of the standardized estimates.
#' @param level Confidence level for intervals.
#' @param indirect Which defined (`:=`) parameters are indirect effects.
#'   `NULL` (default) detects them: a product of two or more labeled
#'   regression paths that form a chain (`a*b` with `M ~ a*X` and
#'   `Y ~ b*M`). Or a character vector of `:=` names; `character()` for none.
#'   Other defined parameters keep type `defined`.
#' @param boot_ci Bootstrap confidence interval when the model was fitted with
#'   `se = "bootstrap"`: `"perc"` (percentile, default), `"bca.simple"`
#'   (bias-corrected), `"basic"` or `"norm"`; passed to
#'   [lavaan::parameterEstimates()] as `boot.ci.type`. Ignored otherwise.
#'
#' @param rsquare Include R-squared rows (`op` `"r2"`)? Default `TRUE`.
#'
#' @return A tibble with columns `group`, `group_label`, `param_type`, `lhs`,
#'   `op`, `rhs`, `label`, `est`, `se`, `z`, `pvalue`, `ci_lower`,
#'   `ci_upper`, `std_all`, `fixed`, and `path` (for indirect effects, the
#'   variables along the path separated by tab characters; otherwise `NA`).
#' @examples
#' library(lavaan)
#' fit <- cfa("visual =~ x1 + x2 + x3", data = HolzingerSwineford1939)
#' sem_params(fit)
#' @export
sem_params <- function(model, standardized = c("none", "std.all", "std.lv", "std.nox"),
                       level = 0.95, indirect = NULL,
                       boot_ci = c("perc", "bca.simple", "basic", "norm"),
                       rsquare = TRUE) {
  standardized <- match.arg(standardized)
  boot_ci <- match.arg(boot_ci)
  model <- unwrap_mplus_object(model)
  if (is_mplus(model)) return(mplus_parts(model, standardized, level)$params)
  check_lavaan(model)
  ngroups <- lavaan::lavInspect(model, "ngroups")
  glabels <- lavaan::lavInspect(model, "group.label")
  if (length(glabels) == 0L) glabels <- rep("", ngroups)
  nlevels <- tryCatch(lavaan::lavInspect(model, "nlevels"), error = function(e) 1L)
  if (isTRUE(nlevels > 1L)) {
    stop("Multilevel models are not yet supported by semtabler.", call. = FALSE)
  }
  lv <- lavaan::lavNames(model, "lv")

  # lavaan warns when asked for R-squared in a model with no dependent
  # variables (an equal-means baseline model, say); there is nothing to show
  pe <- withCallingHandlers(
    lavaan::parameterEstimates(model, standardized = TRUE, ci = TRUE,
                               level = level, rsquare = isTRUE(rsquare),
                               boot.ci.type = boot_ci),
    warning = function(w) {
      if (grepl("no dependent variables", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    })
  # with se = "none" lavaan returns no se, z, pvalue or CI columns
  for (col in c("se", "z", "pvalue", "ci.lower", "ci.upper")) {
    if (is.null(pe[[col]])) pe[[col]] <- rep(NA_real_, nrow(pe))
  }
  if (is.null(pe$group)) pe$group <- 1L
  pe$group[is.na(pe$group) | pe$group == 0L] <- 1L
  if (is.null(pe$label)) pe$label <- ""
  if (is.null(pe$std.all)) pe$std.all <- NA_real_
  # exogenous covariates with fixed.x = TRUE: their means, variances and
  # covariances are fixed at the sample values, not estimated (lavaan's
  # summary() leaves them out too)
  pt <- tryCatch(lavaan::parTable(model), error = function(e) NULL)
  if (!is.null(pt) && !is.null(pt$exo)) {
    ptg <- if (is.null(pt$group)) rep(1L, nrow(pt)) else pt$group
    ptg[is.na(ptg) | ptg == 0L] <- 1L
    exo <- pt$exo == 1L & pt$free == 0L
    k_exo <- paste(pt$lhs, pt$op, pt$rhs, ptg, sep = "\r")[exo]
    pe <- pe[!paste(pe$lhs, pe$op, pe$rhs, pe$group, sep = "\r") %in% k_exo, , drop = FALSE]
  }

  # fixed parameters: lavaan reports se = 0 and no test statistic
  se0 <- !is.na(pe$se) & pe$se == 0
  fixed <- se0 & is.na(pe$z) & pe$op != "r2"

  out <- data.frame(
    group = as.integer(pe$group),
    lhs = pe$lhs, op = pe$op, rhs = pe$rhs,
    label = pe$label,
    est = pe$est,
    se = ifelse(fixed, NA_real_, pe$se),
    z = pe$z, pvalue = pe$pvalue,
    ci_lower = pe$ci.lower, ci_upper = pe$ci.upper,
    std_all = pe$std.all,
    fixed = fixed,
    stringsAsFactors = FALSE
  )

  if (standardized != "none") {
    ss <- lavaan::standardizedSolution(model, type = standardized, ci = TRUE,
                                       level = level)
    if (is.null(ss$group)) ss$group <- 1L
    ss$group[is.na(ss$group) | ss$group == 0L] <- 1L
    key_o <- paste(out$group, out$lhs, out$op, out$rhs, sep = "\r")
    key_s <- paste(ss$group, ss$lhs, ss$op, ss$rhs, sep = "\r")
    m <- match(key_o, key_s)
    has <- !is.na(m)
    out$est[has] <- ss$est.std[m[has]]
    out$se[has] <- ifelse(out$fixed[has], NA_real_, ss$se[m[has]])
    out$z[has] <- ss$z[m[has]]
    out$pvalue[has] <- ss$pvalue[m[has]]
    out$ci_lower[has] <- ss$ci.lower[m[has]]
    out$ci_upper[has] <- ss$ci.upper[m[has]]
    # a standardized solution has no test for fixed-to-1 loadings in
    # unstandardized metric; keep the 'fixed' flag only where the
    # standardized SE is also unavailable
    out$fixed[has] <- out$fixed[has] & (is.na(ss$se[m[has]]) | ss$se[m[has]] == 0)
    out$se[has] <- ifelse(out$fixed[has], NA_real_, ss$se[m[has]])
  }

  out$param_type <- classify_params(out$lhs, out$op, out$rhs, lv, exogenous_observed(model))
  out$path <- NA_character_
  def <- which(out$op == ":=")
  if (length(def)) {
    if (!is.null(indirect)) {
      unknown <- setdiff(indirect, out$lhs[def])
      if (length(unknown)) {
        stop("`indirect` names no defined (:=) parameter: ", paste(unknown, collapse = ", "),
             call. = FALSE)
      }
    }
    for (i in def) {
      tr <- trace_indirect(out$rhs[i], pe)
      is_ind <- if (is.null(indirect)) !is.null(tr) else out$lhs[i] %in% indirect
      if (is_ind) {
        out$param_type[i] <- "indirect"
        if (!is.null(tr)) {
          out$path[i] <- paste(tr, collapse = "\t")
          # group-specific labels: show the effect under its own group
          if (length(attr(tr, "group")) == 1L) out$group[i] <- attr(tr, "group")
        }
      }
    }
    # two effects along the same path in the same group keep their names
    ind <- which(out$param_type == "indirect" & !is.na(out$path))
    dup <- duplicated(paste(out$group[ind], out$path[ind])) |
      duplicated(paste(out$group[ind], out$path[ind]), fromLast = TRUE)
    out$path[ind[dup]] <- NA_character_
  }
  out <- out[!is.na(out$param_type), , drop = FALSE]
  out$group_label <- glabels[out$group]
  out <- out[, c("group", "group_label", "param_type", "lhs", "op", "rhs",
                 "label", "est", "se", "z", "pvalue", "ci_lower", "ci_upper",
                 "std_all", "fixed", "path")]
  rownames(out) <- NULL
  tibble::as_tibble(out)
}

## ---- fit measures -------------------------------------------------------

# lavaan 0.7 accepts dotted or underscored names and renamed gfi/agfi.
fm_aliases <- list(gfi = c("gfi", "gfi_lisrel", "gfi.lisrel"),
                   agfi = c("agfi", "agfi_lisrel", "agfi.lisrel"))

fm_lookup <- function(fm, name) {
  nm <- names(fm)
  cands <- unique(c(fm_aliases[[name]], name, chartr("._", "_.", name)))
  for (cand in cands) {
    if (cand %in% nm) return(unname(fm[[cand]]))
  }
  norm <- function(x) gsub("[._]", "", tolower(x))
  hit <- which(norm(nm) == norm(name))
  if (length(hit)) return(unname(fm[[hit[1]]]))
  NA_real_
}

#' Fit measures from a lavaan or Mplus model, with automatic robust variants
#'
#' Looks up fit indices by name. When the model was estimated with a scaled
#' test statistic (e.g. `MLR`, `MLM`, `WLSMV`, `ULSMV`) and `robust = TRUE`,
#' the scaled chi-square (with its scaled df and p value) and the robust
#' CFI/TLI/RMSEA are returned in place of the standard versions, falling back
#' to the `.scaled` variants when no `.robust` value exists.
#'
#' For Mplus models the values are those Mplus printed (already scaled for
#' robust estimators). Extra indices for Mplus: `"wrmr"`, `"entropy"`,
#' `"min_class"` (smallest class proportion), `"vlmr"`, `"lmr"`, `"blrt"`
#' (p values of the class-enumeration tests), or any column of
#' `$summaries`.
#'
#' @param model A fitted lavaan model, or an Mplus model read with
#'   `MplusAutomation::readModels()`.
#' @param indices Character vector of fit indices, using
#'   [lavaan::fitMeasures()] names (dotted or underscored). `"chisq"` also
#'   returns `df` and `pvalue`. `"rmsea_ci"` adds the RMSEA confidence
#'   interval. `"nobs"` gives the total sample size.
#' @param robust Use scaled/robust variants when available?
#'
#' @return A tibble with columns `index`, `value`, `source` (the lavaan
#'   name actually used), `df` and `pvalue` (for the chi-square row), and
#'   `ci_lower`, `ci_upper` (for the RMSEA row).
#' @examples
#' library(lavaan)
#' fit <- cfa("visual =~ x1 + x2 + x3", data = HolzingerSwineford1939,
#'            estimator = "MLR")
#' sem_fit_measures(fit)
#' @export
sem_fit_measures <- function(model,
                             indices = c("chisq", "cfi", "tli", "rmsea", "srmr"),
                             robust = TRUE) {
  model <- unwrap_mplus_object(model)
  if (is_mplus(model)) return(mplus_fit_measures(model, indices))
  check_lavaan(model)
  no_test <- lavaan_no_test(model)
  # with test = "none" lavaan has no fit measures; only N is known
  fm <- if (no_test) c(ntotal = lavaan::lavInspect(model, "ntotal")) else lavaan::fitMeasures(model)
  scaled <- robust && is.finite(fm_lookup(fm, "chisq.scaled"))
  rows <- lapply(indices, function(idx) {
    base <- tolower(idx)
    res <- list(index = idx, value = NA_real_, source = NA_character_,
                df = NA_real_, pvalue = NA_real_,
                ci_lower = NA_real_, ci_upper = NA_real_)
    pick <- function(name) {
      v <- fm_lookup(fm, name)
      if (is.finite(v)) {
        res$value <<- v
        res$source <<- name
        TRUE
      } else FALSE
    }
    if (base %in% c("chisq", "chi2", "chisquare")) {
      res$index <- "chisq"
      if (scaled && pick("chisq.scaled")) {
        res$df <- fm_lookup(fm, "df.scaled")
        res$pvalue <- fm_lookup(fm, "pvalue.scaled")
      } else if (pick("chisq")) {
        res$df <- fm_lookup(fm, "df")
        res$pvalue <- fm_lookup(fm, "pvalue")
      }
    } else if (base %in% c("cfi", "tli", "nnfi", "rni", "rmsea")) {
      done <- scaled && (pick(paste0(base, ".robust")) || pick(paste0(base, ".scaled")))
      if (!done) pick(base)
      if (base == "rmsea" && !is.na(res$source)) {
        suffix <- sub("^rmsea", "", res$source)
        res$ci_lower <- fm_lookup(fm, paste0("rmsea.ci.lower", suffix))
        res$ci_upper <- fm_lookup(fm, paste0("rmsea.ci.upper", suffix))
      }
    } else if (base %in% c("nobs", "n", "ntotal")) {
      res$index <- "nobs"
      pick("ntotal")
    } else {
      if (!pick(idx) && !no_test) {
        warning(sprintf("Fit index '%s' is not available for this model.", idx),
                call. = FALSE)
      }
    }
    as.data.frame(res, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  tib <- tibble::as_tibble(out)
  attr(tib, "scaled") <- scaled
  attr(tib, "no_test") <- no_test
  tib
}

## TRUE when a lavaan model was fitted with test = "none" (no test
## statistic, so no chi-square and no fit indices).
lavaan_no_test <- function(model) {
  if (!inherits(model, "lavaan")) return(FALSE)
  tst <- tryCatch(lavaan::lavInspect(model, "options")$test, error = function(e) NULL)
  length(tst) > 0L && all(tolower(tst) == "none")
}

model_info <- function(model) {
  opt <- lavaan::lavInspect(model, "options")
  est <- estimator_name(opt[["estimator"]], opt[["test"]], opt[["se"]])
  ordered <- tryCatch(length(lavaan::lavNames(model, "ov.ord")) > 0,
                      error = function(e) FALSE)
  list(estimator = toupper(est),
       se_note = lavaan_se_note(model, toupper(est), opt[["se"]]),
       ngroups = lavaan::lavInspect(model, "ngroups"),
       nobs = sum(lavaan::lavInspect(model, "nobs")),
       ordered = ordered)
}

## Standard errors other than the estimator's default, for the note:
## ML with se = "robust.sem" -> "robust (sandwich) standard errors". MLR,
## MLM, WLSMV and the like imply their robust SEs and get no mention.
lavaan_se_note <- function(model, est, se) {
  se <- tolower(as.character(se))[1]
  if (is.na(se) || !nzchar(se)) return(NULL)
  default <- if (est %in% "MLR") "robust.huber.white"
             else if (est %in% c("MLM", "MLMV", "MLMVS", "WLSM", "WLSMV", "WLSMVS",
                                 "ULSM", "ULSMV", "ULSMVS")) "robust.sem"
             else "standard"
  if (se == default) return(NULL)
  switch(se,
    robust.sem = "robust (sandwich) standard errors",
    robust.huber.white = "robust (Huber-White) standard errors",
    robust.cluster = "cluster-robust standard errors",
    bootstrap = {
      b <- tryCatch(nrow(lavaan::lavInspect(model, "boot")), error = function(e) NULL)
      if (is.null(b) || !length(b)) b <- lavaan::lavInspect(model, "options")$bootstrap
      sprintf("bootstrap standard errors (%s draws)", format(b, big.mark = ","))
    },
    none = "no standard errors",
    standard = "standard (information-based) standard errors",
    paste0(gsub(".", " ", se, fixed = TRUE), " standard errors"))
}

## Degrees of freedom of the model test; NA when not available.
model_df <- function(model) {
  if (is_mplus(model)) {
    v <- model$summaries$ChiSqM_DF
    return(if (is.null(v)) NA_real_ else suppressWarnings(as.numeric(v[1])))
  }
  if (inherits(model, "lavaan")) {
    return(tryCatch(unname(lavaan::fitMeasures(model, "df")), error = function(e) NA_real_))
  }
  NA_real_
}

# lavaan stores the base estimator (e.g. DWLS) plus test/se options; map
# back to the familiar shorthand users typed (WLSMV, MLR, ...).
estimator_name <- function(estimator, test, se) {
  if (is.null(estimator) || !length(estimator)) return(NA_character_)
  est <- toupper(estimator[1])
  test <- tolower(as.character(test))
  se <- tolower(as.character(se))[1]
  has <- function(x) any(test %in% x)
  if (est == "DWLS") {
    if (has("scaled.shifted")) return("WLSMV")
    if (has(c("mean.var.adjusted", "satterthwaite"))) return("WLSMVS")
    if (has("satorra.bentler")) return("WLSM")
  }
  if (est == "ULS") {
    if (has("scaled.shifted")) return("ULSMV")
    if (has(c("mean.var.adjusted", "satterthwaite"))) return("ULSMVS")
    if (has("satorra.bentler")) return("ULSM")
  }
  if (est == "ML") {
    if (has(c("yuan.bentler.mplus", "yuan.bentler"))) return("MLR")
    if (has("satorra.bentler")) return("MLM")
    if (has(c("mean.var.adjusted", "satterthwaite"))) return("MLMVS")
    if (has("scaled.shifted")) return("MLMV")
  }
  est
}

## ---- model adapter (lavaan or Mplus) ------------------------------------------

check_model <- function(x, arg = "model") {
  if (inherits(x, "lavaan")) return(check_lavaan(x, arg))
  if (is_mplus(x)) return(check_mplus(x, arg))
  stop(sprintf(paste0("`%s` must be a fitted lavaan model or an Mplus model read with ",
                      "MplusAutomation::readModels(), not '%s'."),
               arg, paste(class(x), collapse = "/")), call. = FALSE)
}

lavaan_parts <- function(model, standardized = "none", level = 0.95, indirect = NULL,
                         boot_ci = "perc", rsquare = TRUE) {
  pt <- sem_params(model, standardized = standardized, level = level,
                   indirect = indirect, boot_ci = boot_ci, rsquare = rsquare)
  ng <- lavaan::lavInspect(model, "ngroups")
  gl <- lavaan::lavInspect(model, "group.label")
  if (length(gl) == 0L) gl <- rep("", ng)
  if (ng == 1L) gl <- ""
  nobs <- lavaan::lavInspect(model, "nobs")
  info <- model_info(model)
  info$source <- "lavaan"
  info$mixture <- FALSE
  list(params = pt,
       blocks = data.frame(block = seq_len(ng), key = as.character(seq_len(ng)), label = gl,
                           nobs = as.numeric(nobs), prop = NA_real_, stringsAsFactors = FALSE),
       kind = if (ng > 1L) "group" else "single",
       info = info)
}

model_parts <- function(model, standardized = "none", level = 0.95, indirect = NULL,
                        boot_ci = "perc", rsquare = TRUE) {
  if (is_mplus(model)) mplus_parts(model, standardized, level)
  else lavaan_parts(model, standardized, level, indirect = indirect, boot_ci = boot_ci,
                    rsquare = rsquare)
}

model_fit <- function(model, indices, robust = TRUE) {
  if (is_mplus(model)) mplus_fit_measures(model, indices)
  else sem_fit_measures(model, indices, robust = robust)
}
