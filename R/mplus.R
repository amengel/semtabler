## Adapter for Mplus output read with MplusAutomation::readModels().
##
## The structure used here was taken from MplusAutomation's parser source
## and its test suite (v1.4):
##   x$parameters$unstandardized : paramHeader, param, est, se, est_se, pval
##                                 [+ Group, LatentClass, BetweenWithin]
##   x$parameters$stdyx.standardized / std.standardized / stdy.standardized
##   x$parameters$r2              : param, est, se, est_se, pval [+ Group/LatentClass]
##   x$parameters$probability.scale : paramHeader "Probability.Scale",
##                                    param "U1.Cat.1", LatentClass
##   x$summaries                  : one row; ChiSqM_Value, CFI, RMSEA_Estimate,
##                                  ... ; attr "Observations" for groups
##   x$class_counts$modelEstimated: class, count, proportion
## Fixed parameters are printed by Mplus as se = 0, est_se = 999, pval = 999.
## MplusAutomation is not needed at run time: the objects are plain lists.

is_mplus <- function(x) inherits(x, "mplus.model")

is_mplus_list <- function(x) inherits(x, "mplus.model.list")

## A model run from the R console with MplusAutomation::mplusModeler() is an
## "mplusObject" whose $results holds what readModels() returns.
unwrap_mplus_object <- function(x) {
  if (!inherits(x, "mplusObject")) return(x)
  r <- x$results
  if (is.null(r) || !length(r)) {
    stop("This mplusObject has no results. Run it with mplusModeler(..., run = 1L), ",
         "or read its output with readModels().", call. = FALSE)
  }
  if (!is_mplus(r) && !is_mplus_list(r)) class(r) <- c("mplus.model", class(r))
  r
}

## The same, through plain lists (of models, or of conditions of models).
unwrap_mplus_objects <- function(x) {
  if (inherits(x, "mplusObject")) return(unwrap_mplus_object(x))
  if (is.list(x) && !inherits(x, c("lavaan", "mplus.model", "mplus.model.list")) &&
      is.null(attr(x, "class", exact = TRUE))) {
    nm <- names(x)
    x <- lapply(x, unwrap_mplus_objects)
    names(x) <- nm
  }
  x
}

mplus_param_headers <- c(
  Means = "means", Intercepts = "intercepts", Thresholds = "thresholds",
  Variances = "variances", Residual.Variances = "residual.variances",
  New.Additional.Parameters = "defined", Scales = "scales"
)

mplus_std_section <- c(std.all = "stdyx.standardized", std.lv = "std.standardized",
                       std.nox = "stdy.standardized")

check_mplus <- function(x, arg = "model") {
  pt <- x$parameters$unstandardized
  if (is.null(pt) || !nrow(pt)) {
    stop(sprintf(paste0("`%s` has no parameter estimates. Did the Mplus model ",
                        "terminate normally? Check its .out file and `$errors`."), arg),
         call. = FALSE)
  }
  if (length(x$errors)) {
    warning(sprintf("Mplus reported errors for `%s`; estimates may be untrustworthy.", arg),
            call. = FALSE)
  }
  if ("population" %in% names(pt) && !"est" %in% names(pt)) {
    stop(sprintf("`%s` is Mplus Monte Carlo output; use sim_semtable() for simulation results.", arg),
         call. = FALSE)
  }
  if ("BetweenWithin" %in% names(pt)) {
    stop("Multilevel (TWOLEVEL) Mplus models are not yet supported by semtabler.",
         call. = FALSE)
  }
  if ("posterior_sd" %in% names(pt)) {
    stop("Bayesian (ESTIMATOR = BAYES) Mplus models are not yet supported by semtabler.",
         call. = FALSE)
  }
  invisible(x)
}

# Block for each parameter row: Group, else LatentClass, else 1.
mplus_blocks <- function(df) {
  if ("Group" %in% names(df) && any(!is.na(df$Group))) {
    list(key = as.character(df$Group), kind = "group")
  } else if ("LatentClass" %in% names(df)) {
    list(key = as.character(df$LatentClass), kind = "class")
  } else {
    list(key = rep("1", nrow(df)), kind = "single")
  }
}

mplus_latents <- function(pt) {
  by <- grepl("\\.BY$", pt$paramHeader)
  unique(toupper(sub("\\.BY$", "", pt$paramHeader[by])))
}

# Convert one Mplus parameter table to semtabler's tidy columns.
mplus_tidy <- function(df, lv) {
  if (is.null(df) || !nrow(df)) return(NULL)
  hdr <- df$paramHeader
  par <- df$param
  n <- nrow(df)
  out <- data.frame(lhs = rep(NA_character_, n), op = NA_character_, rhs = NA_character_,
                    param_type = NA_character_, stringsAsFactors = FALSE)
  has_op <- grepl("\\.(BY|ON|WITH)$", hdr) & !grepl("\\|", hdr)
  base <- sub("\\.(BY|ON|WITH)$", "", hdr)
  kind <- ifelse(has_op, sub("^.*\\.", "", hdr), "")
  up_par <- toupper(par)
  up_base <- toupper(base)

  is_by <- has_op & kind == "BY"
  out$lhs[is_by] <- base[is_by]; out$rhs[is_by] <- par[is_by]
  out$op[is_by] <- "=~"; out$param_type[is_by] <- "loadings"

  is_on <- has_op & kind == "ON"
  out$lhs[is_on] <- base[is_on]; out$rhs[is_on] <- par[is_on]
  out$op[is_on] <- "~"; out$param_type[is_on] <- "regressions"

  is_with <- has_op & kind == "WITH"
  out$lhs[is_with] <- base[is_with]; out$rhs[is_with] <- par[is_with]
  out$op[is_with] <- "~~"
  both_lv <- up_base %in% lv & up_par %in% lv
  out$param_type[is_with] <- ifelse(both_lv[is_with], "latent_covariances",
                                    "residual_covariances")

  key <- mplus_param_headers[hdr]
  key[has_op] <- NA
  par_lv <- up_par %in% lv

  # Mplus prints "Means" for latent variables and for observed variables
  # whose means are estimated (e.g. class-specific means in a mixture);
  # "Intercepts" for endogenous variables.
  m <- !is.na(key) & key %in% c("means", "intercepts")
  out$lhs[m] <- par[m]; out$op[m] <- "~1"
  out$param_type[m] <- ifelse(par_lv[m] | key[m] == "means", "means", "intercepts")

  th <- !is.na(key) & key == "thresholds"
  out$lhs[th] <- sub("\\$\\d+$", "", par[th])
  out$rhs[th] <- paste0("t", sub("^.*\\$", "", par[th]))
  out$op[th] <- "|"; out$param_type[th] <- "thresholds"

  v <- !is.na(key) & key %in% c("variances", "residual.variances")
  out$lhs[v] <- par[v]; out$rhs[v] <- par[v]; out$op[v] <- "~~"
  # Mplus prints "Variances" (not "Residual Variances") for exogenous observed
  # variables, and "Means" for their means
  out$param_type[v] <- ifelse(par_lv[v], "latent_variances",
                              ifelse(key[v] == "variances", "variances", "residual_variances"))
  vx <- unique(up_par[v & !par_lv & key == "variances"])
  out$param_type[is_with & up_base %in% vx & up_par %in% vx] <- "covariances"

  d <- !is.na(key) & key == "defined"
  out$lhs[d] <- par[d]; out$op[d] <- ":="; out$param_type[d] <- "defined"

  s <- !is.na(key) & key == "scales"
  out$lhs[s] <- par[s]; out$op[s] <- "~*~"; out$param_type[s] <- "scales"

  pr <- hdr == "Probability.Scale"
  out$lhs[pr] <- sub("\\.Cat\\.\\d+$", "", par[pr])
  out$rhs[pr] <- paste("Category", sub("^.*\\.Cat\\.", "", par[pr]))
  out$op[pr] <- "prob"; out$param_type[pr] <- "probabilities"

  num <- function(col) if (col %in% names(df)) suppressWarnings(as.numeric(df[[col]])) else rep(NA_real_, n)
  est <- num("est"); se <- num("se"); z <- num("est_se"); p <- num("pval")
  fixed <- !is.na(se) & se == 0 & (is.na(z) | z == 999)
  # Mplus prints 999 for a value it cannot compute (for example the
  # standardized residual variance of a variable with a negative variance)
  undefined <- !is.na(est) & est == 999 & !is.na(se) & se == 999
  est[undefined] <- NA; se[undefined] <- NA
  z[!is.na(z) & z == 999] <- NA
  p[!is.na(p) & p == 999] <- NA
  se[fixed] <- NA
  out$est <- est; out$se <- se; out$z <- z; out$pvalue <- p; out$fixed <- fixed
  out$.row <- seq_len(n)
  out
}

#' @noRd
mplus_parts <- function(x, standardized = "none", level = 0.95) {
  check_mplus(x)
  pt <- x$parameters$unstandardized
  lv <- mplus_latents(pt)
  blk <- mplus_blocks(pt)

  tidy <- mplus_tidy(pt, lv)
  tidy$block_key <- blk$key
  # drop categorical-latent-variable rows (class logits); class sizes are
  # reported from class_counts instead
  tidy <- tidy[!(tidy$block_key %in% "Categorical.Latent.Variables"), , drop = FALSE]

  # Wald confidence interval, as lavaan reports by default
  q <- stats::qnorm(1 - (1 - level) / 2)
  tidy$ci_lower <- ifelse(tidy$fixed, NA, tidy$est - q * tidy$se)
  tidy$ci_upper <- ifelse(tidy$fixed, NA, tidy$est + q * tidy$se)

  # standardized
  stdyx <- x$parameters$stdyx.standardized
  key_of <- function(d, b) paste(b, d$paramHeader, d$param, sep = "\r")
  tidy$std_all <- NA_real_
  if (!is.null(stdyx) && nrow(stdyx)) {
    sb <- mplus_blocks(stdyx)
    m <- match(key_of(pt, blk$key)[tidy$.row], key_of(stdyx, sb$key))
    tidy$std_all <- suppressWarnings(as.numeric(stdyx$est[m]))
  }
  if (standardized != "none") {
    sec <- mplus_std_section[[standardized]]
    sd <- x$parameters[[sec]]
    if (is.null(sd) || !nrow(sd)) {
      stop(sprintf(paste0("This Mplus output has no %s solution. Add STANDARDIZED ",
                          "(or STDYX/STDY/STD) to the OUTPUT command and rerun."), sec),
           call. = FALSE)
    }
    sb <- mplus_blocks(sd)
    st <- mplus_tidy(sd, lv)
    m <- match(key_of(pt, blk$key)[tidy$.row], key_of(sd, sb$key))
    has <- !is.na(m)
    tidy$est[has] <- st$est[m[has]]
    tidy$se[has] <- st$se[m[has]]
    tidy$z[has] <- st$z[m[has]]
    tidy$pvalue[has] <- st$pvalue[m[has]]
    tidy$fixed[has] <- st$fixed[m[has]]
    tidy$est[!has] <- NA
    tidy$ci_lower <- ifelse(tidy$fixed, NA, tidy$est - q * tidy$se)
    tidy$ci_upper <- ifelse(tidy$fixed, NA, tidy$est + q * tidy$se)
  }

  # Mplus's own intervals (OUTPUT: CINTERVAL, also bootstrap) replace the
  # Wald interval when they are there for this solution and level
  sec <- if (standardized == "none") "unstandardized" else mplus_std_section[[standardized]]
  cid <- x$parameters[[paste0("ci.", sec)]]
  cols <- switch(as.character(level), "0.95" = c("low2.5", "up2.5"),
                 "0.9" = c("low5", "up5"), "0.99" = c("low.5", "up.5"), NULL)
  tidy$ci_mplus <- FALSE
  if (!is.null(cid) && nrow(cid) && !is.null(cols) && all(cols %in% names(cid))) {
    cb <- mplus_blocks(cid)
    m <- match(key_of(pt, blk$key)[tidy$.row], key_of(cid, cb$key))
    has <- !is.na(m) & !tidy$fixed
    lo <- suppressWarnings(as.numeric(cid[[cols[1]]][m[has]]))
    hi <- suppressWarnings(as.numeric(cid[[cols[2]]][m[has]]))
    undefined <- (!is.na(lo) & lo == 999 & !is.na(hi) & hi == 999) | is.na(tidy$est[has])
    lo[undefined] <- NA; hi[undefined] <- NA
    tidy$ci_lower[has] <- lo
    tidy$ci_upper[has] <- hi
    tidy$ci_mplus[has] <- TRUE
  }

  # R-squared
  r2 <- x$parameters$r2
  if (!is.null(r2) && nrow(r2) && "param" %in% names(r2)) {
    rb <- mplus_blocks(r2)
    # Mplus shortens names to 8 characters in the R-SQUARE section; use the
    # name from the parameter table when exactly one variable starts with it
    full <- unique(c(toupper(pt$param), toupper(sub("\\.(BY|ON|WITH)$", "", pt$paramHeader))))
    r2name <- vapply(r2$param, function(nm) {
      up <- toupper(nm)
      if (up %in% full) return(nm)
      hit <- full[startsWith(full, up)]
      if (length(hit) == 1L) hit else nm
    }, character(1), USE.NAMES = FALSE)
    r2t <- data.frame(lhs = r2name, op = "r2", rhs = r2name, param_type = "rsquare",
                      est = suppressWarnings(as.numeric(r2$est)), se = NA_real_,
                      z = NA_real_, pvalue = NA_real_, fixed = FALSE, .row = NA_integer_,
                      block_key = rb$key, ci_lower = NA_real_, ci_upper = NA_real_,
                      std_all = NA_real_, stringsAsFactors = FALSE)
    tidy <- rbind(tidy[, names(r2t)], r2t)
  }

  # item-response probabilities (mixtures with categorical indicators)
  ps <- x$parameters$probability.scale
  if (!is.null(ps) && nrow(ps)) {
    # MplusAutomation gives the variable in `param` and the category in its
    # own `category` column; older versions combine them as "U1.Cat.1".
    if ("category" %in% names(ps)) {
      ps$param <- paste0(ps$param, ".Cat.", ps$category)
    }
    ps$paramHeader <- "Probability.Scale"
    pb <- mplus_blocks(ps)
    pt2 <- mplus_tidy(ps, lv)
    pt2$block_key <- pb$key
    pt2$ci_lower <- NA_real_; pt2$ci_upper <- NA_real_; pt2$std_all <- NA_real_
    tidy <- rbind(tidy[, names(pt2)], pt2[, names(pt2)])
  }

  tidy <- tidy[!is.na(tidy$param_type), , drop = FALSE]
  tidy$path <- NA_character_

  # MODEL INDIRECT: specific indirect effects
  ind <- mplus_indirect(x, standardized, level)
  if (!is.null(ind) && nrow(ind)) {
    first_key <- unique(blk$key[blk$key != "Categorical.Latent.Variables"])[1]
    ind$block_key <- first_key
    tidy <- rbind(tidy[, names(ind)], ind)
  }

  ## blocks: labels and sizes
  keys <- unique(blk$key[blk$key != "Categorical.Latent.Variables"])
  kind <- blk$kind
  nobs <- rep(NA_real_, length(keys))
  prop <- rep(NA_real_, length(keys))
  total_n <- suppressWarnings(as.numeric(x$summaries$Observations))
  if (kind == "group") {
    obs <- attr(x$summaries, "Observations")
    if (!is.null(obs)) nobs <- unname(obs[match(toupper(keys), toupper(names(obs)))])
    labels <- keys
  } else if (kind == "class") {
    cc <- x$class_counts$modelEstimated
    if (!is.null(cc) && nrow(cc)) {
      m <- match(keys, as.character(cc$class))
      nobs <- cc$count[m]
      prop <- cc$proportion[m]
    }
    labels <- paste("Class", keys)
  } else {
    nobs <- total_n
    labels <- ""
  }
  blocks <- data.frame(block = seq_along(keys), key = keys, label = labels,
                       nobs = nobs, prop = prop, stringsAsFactors = FALSE)
  tidy$group <- match(tidy$block_key, keys)
  tidy$group_label <- labels[tidy$group]
  tidy <- tidy[!is.na(tidy$group), , drop = FALSE]
  tidy$label <- ""

  params <- tibble::as_tibble(tidy[, c("group", "group_label", "param_type", "lhs", "op",
                                       "rhs", "label", "est", "se", "z", "pvalue",
                                       "ci_lower", "ci_upper", "std_all", "fixed", "path")])
  est <- x$summaries$Estimator
  list(params = params, blocks = blocks, kind = kind,
       info = list(estimator = if (is.null(est)) NA_character_ else toupper(est),
                   se_note = mplus_se_note(x),
                   nobs = total_n, source = "Mplus",
                   mixture = kind == "class"))
}

## ---- fit measures -------------------------------------------------------------

mplus_fit_map <- list(
  nobs = "Observations", cfi = "CFI", tli = "TLI", srmr = "SRMR", wrmr = "WRMR",
  aic = "AIC", bic = "BIC", bic2 = "aBIC", abic = "aBIC", logl = "LL", ll = "LL",
  npar = "Parameters", parameters = "Parameters", entropy = "Entropy",
  vlmr = "T11_VLMR_PValue", lmr = "T11_LMR_PValue", blrt = "BLRT_PValue"
)

mplus_robust_estimators <- c("MLR", "MLM", "MLMV", "MLF", "WLSM", "WLSMV", "ULSMV",
                             "WLSMVS")

#' @noRd
mplus_fit_measures <- function(x, indices) {
  s <- x$summaries
  get <- function(col) {
    if (!is.null(s) && col %in% names(s)) suppressWarnings(as.numeric(s[[col]][1])) else NA_real_
  }
  rows <- lapply(indices, function(idx) {
    key <- tolower(idx)
    if (key %in% c("n", "ntotal")) key <- "nobs"
    if (key %in% c("chi2", "chisquare")) key <- "chisq"
    res <- list(index = key, value = NA_real_, source = NA_character_, df = NA_real_,
                pvalue = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_)
    if (key == "chisq") {
      res$value <- get("ChiSqM_Value"); res$df <- get("ChiSqM_DF")
      res$pvalue <- get("ChiSqM_PValue"); res$source <- "ChiSqM_Value"
    } else if (key == "rmsea") {
      res$value <- get("RMSEA_Estimate"); res$source <- "RMSEA_Estimate"
      res$ci_lower <- get("RMSEA_90CI_LB"); res$ci_upper <- get("RMSEA_90CI_UB")
    } else if (key == "min_class") {
      cc <- x$class_counts$modelEstimated
      if (!is.null(cc) && nrow(cc)) {
        res$value <- min(cc$proportion); res$source <- "class_counts"
      }
    } else if (key %in% names(mplus_fit_map)) {
      res$source <- mplus_fit_map[[key]]; res$value <- get(res$source)
    } else {
      res$index <- idx; res$source <- idx; res$value <- get(idx)
    }
    if (is.na(res$value)) res$source <- NA_character_
    as.data.frame(res, stringsAsFactors = FALSE)
  })
  out <- tibble::as_tibble(do.call(rbind, rows))
  est <- toupper(if (is.null(s$Estimator)) "" else s$Estimator)
  attr(out, "scaled") <- est %in% mplus_robust_estimators
  out
}

## ---- chi-square difference tests ---------------------------------------------

# Models are already ordered from least to most restricted (fewest to most df).
# ML: plain difference. MLR/MLM/MLMV: Satorra-Bentler scaled difference from
# the scaling correction factors that Mplus prints. WLSMV/ULSMV: the DIFFTEST
# result stored in the more restricted model's output, if it was requested.
mplus_lrt <- function(models) {
  n <- length(models)
  out <- data.frame(chisq_diff = rep(NA_real_, n), df_diff = NA_real_, p = NA_real_,
                    method = NA_character_, stringsAsFactors = FALSE)
  g <- function(m, col) {
    s <- m$summaries
    if (!is.null(s) && col %in% names(s)) suppressWarnings(as.numeric(s[[col]][1])) else NA_real_
  }
  for (i in seq_len(n)[-1]) {
    m1 <- models[[i - 1L]]; m0 <- models[[i]]       # m0 = more restricted
    est <- toupper(m0$summaries$Estimator)
    T0 <- g(m0, "ChiSqM_Value"); T1 <- g(m1, "ChiSqM_Value")
    d0 <- g(m0, "ChiSqM_DF");    d1 <- g(m1, "ChiSqM_DF")
    if (est %in% c("WLSMV", "ULSMV", "WLSM", "WLSMVS", "MLMV")) {
      out$chisq_diff[i] <- g(m0, "ChiSqDiffTest_Value")
      out$df_diff[i] <- g(m0, "ChiSqDiffTest_DF")
      out$p[i] <- g(m0, "ChiSqDiffTest_PValue")
      out$method[i] <- if (is.na(out$chisq_diff[i])) "difftest_missing" else "DIFFTEST"
    } else if (est %in% c("MLR", "MLM")) {
      c0 <- g(m0, "ChiSqM_ScalingCorrection"); c1 <- g(m1, "ChiSqM_ScalingCorrection")
      cd <- (d0 * c0 - d1 * c1) / (d0 - d1)
      td <- (T0 * c0 - T1 * c1) / cd
      if (is.finite(td) && cd > 0 && td >= 0) {
        out$chisq_diff[i] <- td; out$df_diff[i] <- d0 - d1
        out$p[i] <- stats::pchisq(td, d0 - d1, lower.tail = FALSE)
      }
      out$method[i] <- "satorra.bentler.2001"
    } else {
      out$chisq_diff[i] <- T0 - T1; out$df_diff[i] <- d0 - d1
      if (is.finite(out$chisq_diff[i]) && out$df_diff[i] > 0) {
        out$p[i] <- stats::pchisq(out$chisq_diff[i], out$df_diff[i], lower.tail = FALSE)
      }
      out$method[i] <- "standard"
    }
  }
  out
}

# Splice mplus.model.list objects into individual models, naming them by
# their Title (or file name) when the user gave no name.
expand_model_list <- function(models) {
  out <- list()
  nms <- character()
  given <- names(models)
  if (is.null(given)) given <- rep("", length(models))
  for (i in seq_along(models)) {
    x <- models[[i]]
    if (is_mplus_list(x)) {
      inner <- unclass(x)
      inm <- vapply(seq_along(inner), function(j) {
        t <- inner[[j]]$summaries$Title
        if (!is.null(t) && !is.na(t) && nzchar(trimws(t))) trimws(t)
        else sub("\\.out$", "", basename(names(inner)[j] %||% paste("Model", j)))
      }, character(1))
      for (j in seq_along(inner)) {
        cls <- class(inner[[j]])
        if (!"mplus.model" %in% cls) class(inner[[j]]) <- c("mplus.model", cls)
        out[[length(out) + 1L]] <- inner[[j]]
        nms <- c(nms, inm[j])
      }
    } else {
      out[[length(out) + 1L]] <- x
      nms <- c(nms, given[i])
    }
  }
  names(out) <- nms
  out
}

`%||%` <- function(a, b) if (is.null(a)) b else a


## ---- MODEL INDIRECT ---------------------------------------------------------

## The IND statements of the input, as lists of variables from the predictor
## to the outcome ("y3 IND y1 x1" is x1 -> y1 -> y3). VIA statements are
## skipped: they cover every path through a mediator.
mplus_ind_statements <- function(x) {
  txt <- x$input$model.indirect
  if (is.null(txt)) return(list())
  st <- unlist(strsplit(paste(txt, collapse = " "), ";", fixed = TRUE))
  st <- trimws(gsub("[[:space:]]+", " ", st))
  st <- st[grepl("^[^ ]+ IND ", st, ignore.case = TRUE)]
  lapply(st, function(z) {
    w <- strsplit(z, " ", fixed = TRUE)[[1]]
    w <- w[!tolower(w) %in% "ind"]
    toupper(rev(w))
  })
}

## Which confidence intervals the Mplus output has for indirect effects.
mplus_ci_kind <- function(x) {
  out <- toupper(paste(x$input$output, collapse = " "))
  b <- suppressWarnings(as.numeric(x$input$analysis$bootstrap))
  draws <- if (length(b) && !is.na(b)) b else NA_real_
  kind <- if (grepl("CINTERVAL[[:space:]]*\\([[:space:]]*BCBOOTSTRAP", out)) "bcboot"
          else if (grepl("CINTERVAL[[:space:]]*\\([[:space:]]*BOOTSTRAP", out)) "boot"
          else if (grepl("CINTERVAL", out)) "symmetric"
          else "none"
  list(kind = kind, draws = draws)
}

mplus_indirect <- function(x, standardized = "none", level = 0.95) {
  ie <- x$indirect
  if (is.null(ie) || is.null(ie$unstandardized)) return(NULL)
  sec <- if (standardized == "none") "unstandardized" else mplus_std_section[[standardized]]
  tab <- ie[[sec]]
  if (is.null(tab)) {
    warning(sprintf("This Mplus output has no %s indirect effects; they are left out.", sec),
            call. = FALSE)
    return(NULL)
  }
  cis <- ie[[paste0("ci.", sec)]]
  num <- function(v) suppressWarnings(as.numeric(v))
  stmts <- mplus_ind_statements(x)
  rows <- list()
  add <- function(d, ci, mediators) {
    for (i in seq_len(nrow(d))) {
      pred <- toupper(d$pred[i]); outc <- toupper(d$outcome[i])
      med <- mediators(d, i)
      path <- if (is.null(med)) NA_character_ else paste(c(pred, med, outc), collapse = "\t")
      est <- num(d$est[i]); se <- num(d$se[i])
      lo <- hi <- NA_real_
      cols <- switch(as.character(level), "0.95" = c("low2.5", "up2.5"),
                     "0.9" = c("low5", "up5"), "0.99" = c("low.5", "up.5"), NULL)
      # the CI table lists the same effects in the same order
      if (!is.null(ci) && nrow(ci) == nrow(d) && !is.null(cols) && all(cols %in% names(ci)) &&
          toupper(ci$pred[i]) == pred && toupper(ci$outcome[i]) == outc) {
        lo <- num(ci[[cols[1]]][i]); hi <- num(ci[[cols[2]]][i])
      }
      if (is.na(lo) && !is.na(se)) {
        q <- stats::qnorm(1 - (1 - level) / 2)
        lo <- est - q * se; hi <- est + q * se
      }
      rows[[length(rows) + 1L]] <<- data.frame(
        lhs = if (is.na(path)) paste(pred, "to", outc) else outc, op = "ind", rhs = pred,
        param_type = "indirect", est = est, se = se, z = num(d$est_se[i]),
        pvalue = num(d$pval[i]), fixed = FALSE, .row = NA_integer_,
        ci_lower = lo, ci_upper = hi, std_all = NA_real_, path = path,
        stringsAsFactors = FALSE)
    }
  }
  sp <- tab$specific
  if (!is.null(sp) && nrow(sp)) {
    add(sp, cis$specific, function(d, i) {
      v <- toupper(trimws(unlist(strsplit(d$intervening[i], "[[:space:].]+"))))
      v[nzchar(v)]
    })
  }
  ov <- tab$overall
  if (!is.null(ov) && nrow(ov)) {
    # with a single path Mplus prints only "Indirect" (no mediators): take
    # them from the IND statement
    is_one <- function(t) tolower(trimws(t$summary)) == "indirect"
    one <- ov[is_one(ov), , drop = FALSE]
    ci_one <- if (!is.null(cis$overall) && nrow(cis$overall)) cis$overall[is_one(cis$overall), , drop = FALSE]
    if (nrow(one)) {
      add(one, ci_one, function(d, i) {
        hit <- Filter(function(s) length(s) > 2L && s[1] == toupper(d$pred[i]) &&
                        s[length(s)] == toupper(d$outcome[i]), stmts)
        if (length(hit) == 1L) hit[[1]][-c(1L, length(hit[[1]]))] else NULL
      })
    }
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}


## Bootstrap standard errors (ANALYSIS: BOOTSTRAP = n) for the note.
mplus_se_note <- function(x) {
  b <- suppressWarnings(as.numeric(x$input$analysis$bootstrap))
  if (length(b) && !is.na(b[1])) sprintf("bootstrap standard errors (%s draws)", format(b[1], big.mark = ","))
  else NULL
}
