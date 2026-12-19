## Monte Carlo simulation tables (Mplus TYPE = MONTECARLO output read with
## MplusAutomation::readModels()). Columns follow MplusAutomation:
## population, average, population_sd (SD of the estimates across
## replications), average_se, mse, cover_95, pct_sig_coef.

is_mplus_mc <- function(x) {
  is_mplus(x) && "population" %in% names(x$parameters$unstandardized)
}

sim_stat_labels <- c(population = "Pop.", average = "Avg.", bias = "Bias",
                     rel_bias = "Rel. bias", sd = "SD", se = "SE avg.",
                     se_sd = "SE/SD", mse = "MSE", coverage = "95% cov.",
                     power = "% sig.")

sim_default_stats <- c("population", "average", "rel_bias", "sd", "se", "se_sd",
                       "mse", "coverage", "power")

sim_default_params <- c("loadings", "regressions", "latent_covariances",
                        "covariances", "residual_covariances", "latent_variances",
                        "variances", "residual_variances", "means", "intercepts",
                        "thresholds")

#' Tidy Monte Carlo results from one Mplus simulation
#'
#' One row per parameter with the population value, the average estimate
#' across replications and the usual performance measures.
#'
#' * `bias` = average - population
#' * `rel_bias` = bias / population (`NA` when the population value is 0)
#' * `sd` = standard deviation of the estimates across replications
#' * `se` = average standard error
#' * `se_sd` = se / sd (near 1 when standard errors are accurate)
#' * `mse` = mean squared error, as printed by Mplus
#' * `coverage` = proportion of 95% intervals containing the population value
#' * `power` = proportion of replications significant at .05 (the Type I
#'   error rate when the population value is 0)
#'
#' @param model An Mplus Monte Carlo model (`TYPE = MONTECARLO` or a
#'   `MONTECARLO:` command) read with `MplusAutomation::readModels()`.
#' @param exclude Replication numbers to leave out, e.g. the improper ones
#'   from [sim_problems()]. When given, every statistic is recomputed from
#'   the saved results file (`SAVEDATA: RESULTS = file.res` in Mplus).
#' @param res_file Path to that results file; by default found next to the
#'   output file.
#' @param population Where the population values come from. `NULL`
#'   (default): the values Mplus printed, which for an external Monte Carlo
#'   study are the analysis model's starting values. `"auto"`: the input
#'   file in the model's folder that has a `MODEL POPULATION` command (the
#'   generating run, such as `gen.inp`). Or the path of that input file; a
#'   file name alone is looked up in the model's folder. Values are matched
#'   to parameters by name (factor, operator and variable), so a factor
#'   named differently in the analysis model gets no match and keeps the
#'   Mplus value. When any value changes, bias, relative bias, MSE and
#'   coverage are recomputed from the saved results file; without that file
#'   coverage is left blank for the changed rows and MSE is recomputed from
#'   the printed SD.
#' @return A tibble, one row per parameter. Column `pop_source` says where
#'   the population value came from: `"population file"` (the generating
#'   input), `"analysis model"` (given with `*` or `@`), `"Mplus default"` (a
#'   default starting value, so bias, relative bias, MSE and coverage are not
#'   interpretable) or `NA` when the input is not available. Column
#'   `pop_defined` is `FALSE` for `"Mplus default"`, `TRUE` for the other
#'   two. With `exclude`, attribute `"n"` is the number of replications used;
#'   with `population`, attribute `"population_file"` is the file read.
#' @export
sim_params <- function(model, exclude = NULL, res_file = NULL, population = NULL) {
  model <- unwrap_mplus_object(model)
  if (!is_mplus_mc(model)) {
    stop("`model` must be Mplus Monte Carlo output read with MplusAutomation::readModels().",
         call. = FALSE)
  }
  pt <- model$parameters$unstandardized
  if ("BetweenWithin" %in% names(pt)) {
    stop("Multilevel (TWOLEVEL) Monte Carlo output is not yet supported.", call. = FALSE)
  }
  lv <- mplus_latents(pt)
  df <- pt
  df$est <- df$average; df$se <- df$average_se; df$est_se <- NA; df$pval <- NA
  tidy <- mplus_tidy(df, lv)
  blk <- mplus_blocks(pt)
  num <- function(col) if (col %in% names(pt)) suppressWarnings(as.numeric(pt[[col]])) else NA_real_
  pop <- num("population"); avg <- num("average"); sdv <- num("population_sd")
  se <- num("average_se"); mse <- num("mse"); cov <- num("cover_95"); pow <- num("pct_sig_coef")
  defined <- mplus_pop_defined(model, pt)
  src <- ifelse(is.na(defined), NA_character_,
                ifelse(defined, "analysis model", "Mplus default"))
  pop_file <- resolve_population_file(population, model)
  changed <- rep(FALSE, nrow(pt))
  if (!is.null(pop_file)) {
    pv <- mplus_population_lookup(pop_file, pt)
    hit <- !is.na(pv)
    changed <- hit & (is.na(pop) | abs(pv - pop) > 1e-12)
    pop[hit] <- pv[hit]
    src[hit] <- "population file"
    defined[hit] <- TRUE
  }
  rr <- NULL
  if (!is.null(exclude) || any(changed)) {
    rr <- tryCatch(mc_from_res(model, exclude = if (is.null(exclude)) integer() else exclude,
                               res_file = res_file, pop = pop),
                   error = function(e) if (!is.null(exclude)) stop(e) else e)
    if (inherits(rr, "error")) {
      warning(sprintf(paste0("%s Bias and MSE use the new population values with the printed ",
                             "averages and SDs; coverage is left blank where the population ",
                             "value changed."), conditionMessage(rr)), call. = FALSE)
      n <- mc_reps(model)
      mse[changed] <- sdv[changed]^2 * (n - 1) / n + (avg[changed] - pop[changed])^2
      cov[changed] <- NA_real_
      rr <- NULL
    } else {
      avg <- rr$params[, "average"]; sdv <- rr$params[, "sd"]; se <- rr$params[, "se"]
      mse <- rr$params[, "mse"]; cov <- rr$params[, "coverage"]; pow <- rr$params[, "power"]
    }
  }
  out <- data.frame(
    group = blk$key, param_type = tidy$param_type, lhs = tidy$lhs, op = tidy$op,
    rhs = tidy$rhs, population = pop, average = avg, bias = avg - pop,
    rel_bias = ifelse(abs(pop) > 0, (avg - pop) / pop, NA_real_),
    sd = sdv, se = se, se_sd = ifelse(sdv > 0, se / sdv, NA_real_),
    mse = mse, coverage = cov, power = pow,
    fixed = !is.na(sdv) & sdv == 0 & !is.na(se) & se == 0,
    pop_defined = defined, pop_source = src,
    stringsAsFactors = FALSE)
  out <- out[!is.na(out$param_type) & out$group != "Categorical.Latent.Variables", , drop = FALSE]
  rownames(out) <- NULL
  res <- tibble::as_tibble(out)
  if (!is.null(rr)) {
    attr(res, "n") <- rr$n
    attr(res, "fit") <- rr$fit
  }
  if (!is.null(pop_file)) {
    attr(res, "population_file") <- pop_file
    attr(res, "population_changed") <- any(changed)
    attr(res, "population_recomputed") <- any(changed) && !is.null(rr)
  }
  res
}

## Number of completed replications Mplus reports for a Monte Carlo model.
mc_reps <- function(model) {
  for (col in c("ChiSqM_NumComputations", "LL_NumComputations", "CFI_NumComputations")) {
    val <- suppressWarnings(as.numeric(model$summaries[[col]]))
    if (length(val) && is.finite(val[1])) return(val[1])
  }
  NA_real_
}

mc_fit_value <- function(model, key) {
  s <- model$summaries
  g <- function(col) if (!is.null(s) && col %in% names(s)) suppressWarnings(as.numeric(s[[col]][1])) else NA_real_
  col <- switch(key, chisq = "ChiSqM", cfi = "CFI", tli = "TLI", rmsea = "RMSEA",
                srmr = "SRMR", aic = "AIC", bic = "BIC", bic2 = "aBIC", logl = "LL",
                key)
  if (key == "reps") {
    for (c in c("ChiSqM_NumComputations", "LL_NumComputations", "CFI_NumComputations")) {
      v <- g(c)
      if (!is.na(v)) return(list(mean = v, sd = NA_real_, df = NA_real_))
    }
    return(list(mean = NA_real_, sd = NA_real_, df = NA_real_))
  }
  list(mean = g(paste0(col, "_Mean")), sd = g(paste0(col, "_SD")),
       df = if (key == "chisq") g("ChiSqM_DF") else NA_real_)
}

# Organize input into list(condition = list(model = mplus.model, ...), ...)
## Condition (folder) and model (file) of each model in a readModels() list.
## The file path is the model's "filename" attribute when present; the list
## names are the paths with "/" made "." (as make.names() does), so they are
## split at the dots when no path is available.
mplus_locations <- function(lst) {
  nm <- names(lst)
  if (is.null(nm)) nm <- rep("", length(lst))
  paths <- vapply(seq_along(lst), function(i) {
    f <- attr(lst[[i]], "filename")
    if (is.character(f) && length(f) && nzchar(f[1])) f[1] else nm[i]
  }, character(1))
  cond <- mod <- character(length(paths))
  for (i in seq_along(paths)) {
    p <- sub("\\.out$", "", paths[i], ignore.case = TRUE)
    if (grepl("[/\\\\]", p)) {
      mod[i] <- basename(p)
      cond[i] <- basename(dirname(p))
    } else {
      parts <- strsplit(p, ".", fixed = TRUE)[[1]]
      parts <- parts[nzchar(parts)]
      mod[i] <- if (length(parts)) parts[length(parts)] else ""
      cond[i] <- if (length(parts) > 1L) parts[length(parts) - 1L] else ""
    }
    fn <- lst[[i]]$summaries$Filename
    if (is.character(fn) && length(fn) && nzchar(fn[1])) {
      mod[i] <- sub("\\.out$", "", basename(fn[1]), ignore.case = TRUE)
    }
    if (!nzchar(mod[i])) mod[i] <- paste("Model", i)
  }
  cond[cond %in% c("", ".")] <- "All"
  list(condition = cond, model = mod)
}

sim_structure <- function(x) {
  x <- unwrap_mplus_objects(x)
  if (is_mplus(x)) x <- list(x)
  if (is_mplus_list(x)) {
    inner <- unclass(x)
    where <- mplus_locations(inner)
    cond <- where$condition
    mod <- where$model
    out <- list()
    for (i in seq_along(inner)) {
      m <- inner[[i]]
      if (!"mplus.model" %in% class(m)) class(m) <- c("mplus.model", class(m))
      out[[cond[i]]][[mod[i]]] <- m
    }
    return(out)
  }
  if (!is.list(x) || !length(x)) {
    stop("`x` must be Mplus Monte Carlo output: an mplus.model, an mplus.model.list, ",
         "or a named list of conditions, each a named list of models.", call. = FALSE)
  }
  if (all(vapply(x, is_mplus, logical(1)))) {
    if (is.null(names(x))) names(x) <- paste0("m", seq_along(x))
    return(list(All = x))
  }
  out <- lapply(x, function(cnd) {
    if (is_mplus_list(cnd)) {
      cnd <- unclass(cnd)
      names(cnd) <- mplus_locations(cnd)$model
      cnd <- lapply(cnd, function(m) { if (!is_mplus(m)) class(m) <- c("mplus.model", class(m)); m })
    } else if (is_mplus(cnd)) {
      cnd <- list(cnd)
    }
    if (is.null(names(cnd))) names(cnd) <- paste0("m", seq_along(cnd))
    cnd
  })
  if (is.null(names(out))) names(out) <- paste("Condition", seq_along(out))
  out
}

#' Table of Monte Carlo simulation results
#'
#' Summarizes Mplus Monte Carlo studies: conditions as row blocks, models as
#' column blocks, and for each parameter the population value, average
#' estimate, relative bias, empirical SD, average SE, SE/SD ratio, MSE, 95%
#' coverage and proportion significant (see [sim_params()] for definitions).
#' Mean fit statistics (with their SD across replications) close each
#' condition.
#'
#' @param x Monte Carlo output read with `MplusAutomation::readModels()`.
#'   Either a named list of conditions, each a named list of models
#'   (`list(cond_a = list(m1 = ..., m2 = ...), cond_b = ...)`), or an
#'   `mplus.model.list` read recursively from a folder per condition
#'   (`readModels("sims", recursive = TRUE)`), in which case conditions are
#'   the folder names and models the file names. A single model or a flat
#'   list of models is one condition.
#' @param models,conditions Optional character vectors selecting and
#'   ordering models and conditions, by name.
#' @param model_labels,condition_labels Optional named character vectors
#'   relabeling models and conditions for display.
#' @param condition_factors Label conditions from the factors in their names
#'   (see [sim_conditions()])? `TRUE` turns `r80_s00_n1000_low_aligned` into
#'   "r = .80, s = .00, n = 1000, low, aligned"; or pass the data frame
#'   returned by [sim_conditions()] to use its `label` column. Labels in
#'   `condition_labels` take precedence.
#' @param word_factors Names for the word pieces of the condition names
#'   (`low`, `aligned`), matched from the right; passed to
#'   [sim_conditions()].
#' @param sort_by,group_by Condition factors (from the names, see
#'   [sim_conditions()]) to sort and group the conditions by, e.g.
#'   `sort_by = c("n", "s")`, `group_by = "loading"`. A leading `-` sorts
#'   descending (`"-n"`). Numbers sort numerically and words alphabetically;
#'   for another order of words, pass a [sim_conditions()] table to
#'   `condition_factors` with that column as a factor. Each group gets a
#'   heading ("loading = high") above its conditions (in the `"conditions"`
#'   layout, a header row above their columns), and the grouping factor is
#'   dropped from the condition labels. Groups are kept whole when a wide
#'   table is split. With only one group there is no heading, and the labels
#'   keep the grouping factor.
#' @param params Parameter types to show; see [param_types].
#' @param stats Statistics per model: any of `"population"`, `"average"`,
#'   `"bias"`, `"rel_bias"`, `"sd"`, `"se"`, `"se_sd"`, `"mse"`,
#'   `"coverage"`, `"power"`.
#' @param layout `"models"` (default): conditions as row blocks, models as
#'   column blocks. `"conditions"`: models as row blocks, conditions as
#'   column blocks. `"grid"`: one statistic (set `stats` to a single
#'   statistic) on a grid with a row block per parameter, a row per
#'   condition inside it, and a column per model.
#' @param fit Mean fit statistics per condition: any of `"reps"`
#'   (successful replications), `"chisq"`, `"cfi"`, `"tli"`, `"rmsea"`,
#'   `"srmr"`, `"aic"`, `"bic"`, `"bic2"`, `"logl"`; `NULL` for none.
#' @param improper Problem types that make a replication improper; see
#'   [sim_problems()]. Default: latent or residual covariance matrix not
#'   positive definite.
#' @param show_improper Add a row per condition with the number (and
#'   percentage) of improper solutions for each model? Needs `TECH9` output.
#' @param exclude_improper Recompute every statistic without the improper
#'   replications? Needs the saved results files (`SAVEDATA: RESULTS`).
#' @param res_files Optional paths to the results files when they are not
#'   next to the output files: a function of `(condition, model)` returning a
#'   path, or a nested list `res_files[[condition]][[model]]`.
#' @param population Where the population values come from (see
#'   [sim_params()]). `NULL` (default): as Mplus printed them. `"auto"`: in
#'   each model's folder, the input file with a `MODEL POPULATION` command
#'   (the generating run, such as `gen.inp`), so each condition gets its own
#'   values. A file name (`"gen.inp"`) is looked up in each model's folder;
#'   a full path is used for every model. Also a function of
#'   `(condition, model)` returning a path, or a nested list
#'   `population[[condition]][[model]]`. Bias, relative bias, MSE and
#'   coverage are then recomputed from the saved results files.
#' @param fixed Show fixed parameters (SD and SE of 0)?
#' @param digits Decimal places.
#' @param labels Named character vector relabeling variables and factors.
#' @param title,notes,auto_notes As in [semtable()].
#' @return An object of class `semtabler`, printed and exported like
#'   [semtable()] output.
#' @examples
#' \dontrun{
#' library(MplusAutomation)
#' sims <- readModels("cmb_sim", recursive = TRUE)   # one folder per condition
#' sim_semtable(sims, params = "loadings",
#'              stats = c("population", "average", "rel_bias", "coverage", "power"))
#' }
#' @export
sim_semtable <- function(x,
                         models = NULL,
                         conditions = NULL,
                         model_labels = NULL,
                         condition_labels = NULL,
                         condition_factors = FALSE,
                         word_factors = NULL,
                         sort_by = NULL,
                         group_by = NULL,
                         params = sim_default_params,
                         stats = sim_default_stats,
                         fit = c("reps", "chisq", "cfi", "rmsea", "srmr"),
                         layout = c("models", "conditions", "grid"),
                         improper = c("psi", "theta"),
                         show_improper = TRUE,
                         exclude_improper = FALSE,
                         res_files = NULL,
                         population = NULL,
                         fixed = FALSE,
                         digits = 3,
                         labels = NULL,
                         title = NULL,
                         notes = NULL,
                         auto_notes = TRUE) {
  layout <- match.arg(layout)
  stats <- match.arg(stats, names(sim_stat_labels), several.ok = TRUE)
  if (layout == "grid" && length(stats) != 1L) {
    stop("layout = \"grid\" shows one statistic; choose it with `stats`, e.g. stats = \"coverage\".",
         call. = FALSE)
  }
  col <- sim_collect(x, models = models, conditions = conditions, params = params,
                     fit = fit, improper = improper, show_improper = show_improper,
                     exclude_improper = exclude_improper, res_files = res_files,
                     fixed = fixed, population = population)
  col$mlab <- relabel(col$models, model_labels)
  col$clab <- col$conditions
  if (is.data.frame(condition_factors) || isTRUE(condition_factors)) {
    cf <- if (is.data.frame(condition_factors)) condition_factors
          else sim_conditions(col$conditions, word_factors = word_factors)
    if (!all(c("condition", "label") %in% names(cf))) {
      stop("`condition_factors` must be TRUE or a data frame from sim_conditions().", call. = FALSE)
    }
    hit <- match(col$conditions, cf$condition)
    col$clab[!is.na(hit)] <- cf$label[hit[!is.na(hit)]]
  } else if (!isFALSE(condition_factors)) {
    stop("`condition_factors` must be TRUE, FALSE or a data frame from sim_conditions().", call. = FALSE)
  }
  if (!is.null(condition_labels)) {
    hit <- col$conditions %in% names(condition_labels)
    col$clab[hit] <- unname(condition_labels[col$conditions[hit]])
  }
  if (length(sort_by) || length(group_by)) {
    cf <- if (is.data.frame(condition_factors)) condition_factors
          else sim_conditions(col$conditions, word_factors = word_factors)
    # factor labels when grouping (the grouping factor is dropped from them)
    if (length(group_by) && isFALSE(condition_factors)) {
      hit <- match(col$conditions, cf$condition)
      keep <- !is.na(hit) & !col$conditions %in% names(condition_labels)
      col$clab[keep] <- cf$label[hit[keep]]
    }
    arr <- sim_arrange(col$conditions, col$clab, cf, sort_by = sort_by, group_by = group_by,
                       fixed_labels = names(condition_labels))
    o <- arr$order
    col$conditions <- col$conditions[o]
    col$clab <- arr$label
    col$cgroup <- arr$group
    if (!is.null(col$params)) col$params$cond <- match(col$params$cond, o)
    if (!is.null(col$fit)) col$fit$cond <- match(col$fit$cond, o)
  }
  col$labels <- labels
  col$digits <- digits
  col$stats <- stats

  built <- switch(layout,
    models = sim_build_blocks(col, rows = "condition"),
    conditions = sim_build_blocks(col, rows = "model"),
    grid = sim_build_grid(col))

  note_vec <- character()
  if (auto_notes) {
    pop_def <- if (length(col$pop_files)) {
      files <- paste_and(unique(basename(col$pop_files)))
      miss <- intersect(col$conditions, col$pop_missing)
      miss_txt <- if (!length(miss)) "" else {
        lab <- col$clab[match(miss, col$conditions)]
        paste0("; for ", if (length(miss) <= 3L) paste_and(lab) else paste(length(miss), "conditions"),
               if (length(miss) == 1L) ", which has" else ", which have",
               " no generating input, the value Mplus printed")
      }
      paste0("Pop. = population value from MODEL POPULATION in ", files,
             if (isTRUE(col$pop_mixed)) "; for parameters not named there, the value given in the analysis model" else "",
             miss_txt)
    } else "Pop. = population value given in the analysis model (Mplus starting values)"
    defs <- c(population = pop_def,
              average = "Avg. = average estimate",
              bias = "Bias = Avg. - Pop.",
              rel_bias = "Rel. bias = (Avg. - Pop.) / Pop., blank when Pop. = 0",
              sd = "SD = standard deviation of the estimates across replications",
              se = "SE avg. = average standard error", se_sd = "SE/SD = SE avg. / SD",
              mse = "MSE = mean squared error",
              coverage = "95% cov. = proportion of 95% confidence intervals containing Pop.",
              power = "% sig. = proportion significant at .05 (power; Type I error rate when Pop. = 0)")
    d <- paste(defs[stats], collapse = "; ")
    if (layout == "grid") d <- paste0("Cells show ", d)
    note_vec <- c(note_vec, if (grepl("\\.$", d)) d else paste0(d, "."))
    if (!fixed) note_vec <- c(note_vec, "Fixed parameters omitted.")
    ms <- sim_mark_stat(stats)
    if (!is.null(ms) && isTRUE(col$any_undefined_pop)) {
      shown <- c(population = "Pop.", bias = "Bias", rel_bias = "Rel. bias", mse = "MSE",
                 coverage = "95% cov.")[intersect(pop_stats, stats)]
      dep <- setdiff(shown, "Pop.")
      tail_txt <- if (length(dep)) paste0(", so ", paste_and(dep),
                                          if (length(dep) > 1L) " are" else " is", " not interpretable") else ""
      where <- if (length(col$pop_files)) "in the generating input or the analysis model" else "in the analysis model"
      note_vec <- c(note_vec, paste0("{dag} No population value given ", where, "; ",
                                     "Pop. is the Mplus default starting value", tail_txt, "."))
    }
    if (show_improper && col$any_problems) {
      types <- paste(unname(improper_types[improper]), collapse = " or ")
      note_vec <- c(note_vec, paste0("Improper solutions: completed replications with a ", types,
                                     " (from TECH9); percentage of completed replications."))
    }
    if (exclude_improper) {
      note_vec <- c(note_vec, paste0("Improper solutions excluded: all statistics recomputed from the ",
                                     "saved results files; coverage and MSE use the population values ",
                                     if (length(col$pop_files)) "above." else "as printed by Mplus."))
    }
    if (!exclude_improper && isTRUE(col$pop_changed)) {
      note_vec <- c(note_vec, paste0("Bias, MSE and coverage recomputed from the saved results files ",
                                     "with these population values",
                                     if (isTRUE(col$pop_fallback)) "; coverage is blank where a results file was missing" else "",
                                     "."))
    } else if (!exclude_improper) {
      note_vec <- c(note_vec, "Monte Carlo results as printed by Mplus.")
    }
  }
  note_vec <- c(note_vec, notes)

  structure(list(
    title = title,
    ncol = 1L + built$ncol_data,
    header = built$header,
    body = built$body,
    notes = note_vec,
    align = c("l", rep("c", built$ncol_data)),
    meta = list(models = col$models, conditions = col$conditions, stats = stats,
                layout = layout, split_unit = built$unit)
  ), class = c("semtabler", "semtabler_sim"))
}

## ---- collect every number once ----------------------------------------------

sim_collect <- function(x, models = NULL, conditions = NULL, params = sim_default_params,
                        fit = c("reps", "chisq", "cfi", "rmsea", "srmr"),
                        improper = c("psi", "theta"), show_improper = TRUE,
                        exclude_improper = FALSE, res_files = NULL, fixed = FALSE,
                        population = NULL) {
  sims <- sim_structure(x)
  improper <- match.arg(improper, names(improper_types), several.ok = TRUE)
  bad <- setdiff(params, param_types)
  if (length(bad)) stop("Unknown parameter type(s): ", paste(bad, collapse = ", "), call. = FALSE)
  if (!is.null(conditions)) {
    miss <- setdiff(conditions, names(sims))
    if (length(miss)) stop("Unknown condition(s): ", paste(miss, collapse = ", "), call. = FALSE)
    sims <- sims[conditions]
  }
  all_models <- unique(unlist(lapply(sims, names)))
  if (!is.null(models)) {
    miss <- setdiff(models, all_models)
    if (length(miss)) stop("Unknown model(s): ", paste(miss, collapse = ", "), call. = FALSE)
    all_models <- models
  }
  for (cn in names(sims)) for (mn in intersect(names(sims[[cn]]), all_models)) {
    if (!is_mplus_mc(sims[[cn]][[mn]])) {
      stop(sprintf("Model '%s' in condition '%s' is not Monte Carlo output; use semtable() instead.",
                   mn, cn), call. = FALSE)
    }
  }
  res_path <- function(cn, mn) {
    if (is.null(res_files)) return(NULL)
    if (is.function(res_files)) return(res_files(cn, mn))
    res_files[[cn]][[mn]]
  }
  pop_path <- function(cn, mn) {
    if (is.null(population)) return(NULL)
    if (is.function(population)) return(population(cn, mn))
    if (is.list(population)) return(population[[cn]][[mn]])
    population
  }
  fit <- tolower(fit)

  plong <- list(); flong <- list(); any_problems <- FALSE
  pop_files <- character(); pop_changed <- FALSE; pop_fallback <- FALSE
  pop_missing <- character()
  for (ci in seq_along(sims)) {
    cn <- names(sims)[ci]
    for (mj in seq_along(all_models)) {
      mn <- all_models[mj]
      m <- sims[[ci]][[mn]]
      if (is.null(m)) next
      pr <- NULL
      if (show_improper || exclude_improper) {
        has_t9 <- !is.null(m$tech9) && length(m$tech9)
        out <- mplus_out_path(m)
        if (has_t9 || (!is.null(out) && file.exists(out))) {
          pr <- tryCatch(sim_problems(m, improper = improper), error = function(e) NULL)
        }
        if (is.null(pr)) {
          if (exclude_improper) {
            stop(sprintf("Model '%s' in condition '%s' has no TECH9 messages to identify improper solutions.",
                         mn, cn), call. = FALSE)
          }
        } else {
          any_problems <- TRUE
        }
      }
      # nothing to exclude: keep the values Mplus printed
      drop_reps <- if (exclude_improper) pr$rep[pr$improper] else integer()
      pp <- pop_path(cn, mn)
      sp <- if (exclude_improper && length(drop_reps)) {
        sim_params(m, exclude = drop_reps, res_file = res_path(cn, mn), population = pp)
      } else {
        sim_params(m, res_file = res_path(cn, mn), population = pp)
      }
      pf <- attr(sp, "population_file")
      if (!is.null(pp) && is.null(pf)) pop_missing <- c(pop_missing, cn)
      if (!is.null(pf)) {
        pop_files <- c(pop_files, pf)
        if (isTRUE(attr(sp, "population_changed"))) {
          pop_changed <- TRUE
          if (!isTRUE(attr(sp, "population_recomputed"))) pop_fallback <- TRUE
        }
      }
      p <- sp[sp$param_type %in% params, , drop = FALSE]
      if (!fixed) p <- p[!p$fixed, , drop = FALSE]
      if (nrow(p)) {
        rk <- row_keys(p)
        plong[[length(plong) + 1L]] <- data.frame(
          cond = ci, model = mj, p, pop_file_used = !is.null(pf), subhead = rk$subhead, item = rk$item,
          seq = seq_len(nrow(p)), stringsAsFactors = FALSE)
      }
      # fit: mean and SD per index, replications, improper solutions
      rfit <- attr(sp, "fit")
      for (key in fit) {
        v <- mc_fit_value(m, key)
        if (exclude_improper && !is.null(rfit)) {
          v <- if (key == "reps") list(mean = attr(sp, "n"), sd = NA_real_)
               else if (!is.null(rfit[[key]])) list(mean = rfit[[key]][["mean"]], sd = rfit[[key]][["sd"]])
               else list(mean = NA_real_, sd = NA_real_)
        }
        flong[[length(flong) + 1L]] <- data.frame(cond = ci, model = mj, index = key,
                                                  mean = v$mean, sd = v$sd, stringsAsFactors = FALSE)
      }
      if (show_improper && !is.null(pr)) {
        sm <- attr(pr, "summary")
        flong[[length(flong) + 1L]] <- data.frame(cond = ci, model = mj, index = "improper",
                                                  mean = sm$improper, sd = sm$proportion,
                                                  stringsAsFactors = FALSE)
      }
    }
  }
  pop_missing <- unique(pop_missing)
  if (length(pop_missing) && length(pop_files)) {
    warning(sprintf(paste0("No input file with MODEL POPULATION found for %d condition(s) (%s); ",
                           "their population values are as Mplus printed them."),
                    length(pop_missing),
                    paste0(paste(utils::head(pop_missing, 3), collapse = ", "),
                           if (length(pop_missing) > 3) ", ..." else "")), call. = FALSE)
  } else if (length(pop_missing)) {
    warning("No input file with MODEL POPULATION found; population values are as Mplus printed them.",
            call. = FALSE)
  }
  pl <- if (length(plong)) do.call(rbind, plong) else NULL
  if (!is.null(pl)) {
    multi_group <- length(unique(pl$group)) > 1L
    pl$key <- paste(pl$group, pl$param_type, pl$subhead, pl$item, sep = "\r")
    pl$type_order <- match(pl$param_type, params)
  }
  fl <- if (length(flong)) do.call(rbind, flong) else NULL
  list(params = pl, fit = fl, fit_keys = fit, models = all_models, conditions = names(sims),
       param_order = params, exclude_improper = exclude_improper,
       show_improper = show_improper, any_problems = any_problems,
       any_undefined_pop = !is.null(pl) && any(pl$pop_defined %in% FALSE),
       pop_files = unique(pop_files), pop_missing = pop_missing, pop_changed = pop_changed, pop_fallback = pop_fallback,
       pop_mixed = !is.null(pl) && length(pop_files) &&
         any(pl$pop_source[pl$pop_file_used] %in% c("analysis model", "Mplus default")))
}

## "a", "a and b", "a, b, and c"
paste_and <- function(x) {
  if (length(x) <= 1L) return(paste(x, collapse = ""))
  if (length(x) == 2L) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}

## ---- shared cell formatting --------------------------------------------------------

sim_cell <- function(row, s, digits, mark_stat = NULL) {
  if (is.null(row) || !nrow(row)) return("")
  v <- row[[s]][1]
  txt <- if (is.null(v) || is.na(v)) "" else fmt_num(v, digits)
  # population value not given in the analysis model: mark the first
  # population-based statistic shown
  if (!is.null(mark_stat) && identical(s, mark_stat) && nzchar(txt) &&
      "pop_defined" %in% names(row) && isFALSE(row$pop_defined[1])) {
    txt <- paste0(txt, "{dag}")
  }
  txt
}

## Statistics that depend on the population value; the first one shown
## carries the mark for an undefined population value.
pop_stats <- c("population", "bias", "rel_bias", "mse", "coverage")
sim_mark_stat <- function(stats) {
  hit <- stats[stats %in% pop_stats]
  if (length(hit)) hit[1] else NULL
}

sim_fit_text <- function(fl, key, digits) {
  if (is.null(fl) || !nrow(fl) || is.na(fl$mean[1])) return("")
  if (key == "reps") return(format(round(fl$mean[1])))
  if (key == "improper") {
    return(paste0(round(fl$mean[1]), " (", formatC(100 * fl$sd[1], format = "f", digits = 1), "%)"))
  }
  d <- if (key %in% c("chisq", "aic", "bic", "bic2", "logl")) 2 else digits
  paste0(fmt_num(fl$mean[1], d), if (!is.na(fl$sd[1])) paste0(" (", fmt_num(fl$sd[1], d), ")") else "")
}

sim_fit_label <- function(key, excluded) {
  switch(key, reps = if (excluded) "Replications used" else "Replications",
         improper = "Improper solutions", chisq = "Mean {chi2} (SD)",
         cfi = "Mean CFI (SD)", tli = "Mean TLI (SD)", rmsea = "Mean RMSEA (SD)",
         srmr = "Mean SRMR (SD)", aic = "Mean AIC (SD)", bic = "Mean BIC (SD)",
         bic2 = "Mean adj. BIC (SD)", logl = "Mean log-likelihood (SD)",
         paste("Mean", toupper(key), "(SD)"))
}

# Fit keys in display order: improper solutions right after replications.
sim_fit_order <- function(col) {
  keys <- col$fit_keys
  if (col$show_improper && !is.null(col$fit) && any(col$fit$index == "improper")) {
    pos <- match("reps", keys)
    keys <- if (is.na(pos)) c("improper", keys) else append(keys, "improper", after = pos)
  }
  keys
}

sim_param_heading <- function(tp, subhead, group, multi_group, labels) {
  g <- if (multi_group) paste0(" (", group, ")") else ""
  if (nzchar(subhead)) paste0(default_param_labels[[tp]], ": ", relabel(subhead, labels), g)
  else paste0(default_param_labels[[tp]], g)
}

## ---- layouts "models" and "conditions" ------------------------------------------
## rows = "condition": condition sections, model column blocks (the default).
## rows = "model":     model sections, condition column blocks.

sim_build_blocks <- function(col, rows = c("condition", "model")) {
  rows <- match.arg(rows)
  pl <- col$params; fl <- col$fit
  stats <- col$stats; nstat <- length(stats); digits <- col$digits
  sec_ids <- if (rows == "condition") seq_along(col$conditions) else seq_along(col$models)
  sec_lab <- if (rows == "condition") col$clab else col$mlab
  blk_ids <- if (rows == "condition") seq_along(col$models) else seq_along(col$conditions)
  blk_lab <- if (rows == "condition") col$mlab else col$clab
  sec_col <- if (rows == "condition") "cond" else "model"
  blk_col <- if (rows == "condition") "model" else "cond"
  multi_group <- !is.null(pl) && length(unique(pl$group)) > 1L

  body <- list()
  # groups of conditions: a heading above them, everything below one level in
  grp <- if (rows == "condition") col$cgroup else NULL
  off <- if (is.null(grp)) 0L else 1L
  last_grp <- NULL
  for (si in sec_ids) {
    if (!is.null(grp) && !identical(grp[si], last_grp)) {
      body[[length(body) + 1L]] <- list(type = "section", label = grp[si], indent = 0L)
      last_grp <- grp[si]
    }
    body[[length(body) + 1L]] <- list(type = "section", label = sec_lab[si], indent = off)
    sub <- if (is.null(pl)) NULL else pl[pl[[sec_col]] == si, , drop = FALSE]
    if (!is.null(sub) && nrow(sub)) {
      # order: parameter type, then first appearance (by block, then position)
      first <- stats::ave(sub[[blk_col]] * 1e6 + sub$seq, sub$key, FUN = min)
      keys <- unique(sub[order(sub$type_order, first), c("group", "param_type", "subhead", "item", "key")])
      last_head <- ""
      for (r in seq_len(nrow(keys))) {
        head <- sim_param_heading(keys$param_type[r], keys$subhead[r], keys$group[r],
                                  multi_group, col$labels)
        if (!identical(head, last_head)) {
          body[[length(body) + 1L]] <- list(type = "subhead", label = head, indent = 1L + off)
          last_head <- head
        }
        cells <- list()
        for (b in blk_ids) {
          hit <- sub[sub[[blk_col]] == b & sub$key == keys$key[r], , drop = FALSE]
          for (s in stats) cells[[length(cells) + 1L]] <- list(text = sim_cell(hit, s, digits, sim_mark_stat(stats)), span = 1L)
        }
        body[[length(body) + 1L]] <- list(type = "data",
                                          label = item_label(keys$item[r], keys$param_type[r], col$labels),
                                          indent = 2L + off, cells = cells)
      }
    }
    fit_rows <- list()
    for (key in sim_fit_order(col)) {
      cells <- lapply(blk_ids, function(b) {
        hit <- if (is.null(fl)) NULL else fl[fl[[sec_col]] == si & fl[[blk_col]] == b & fl$index == key, , drop = FALSE]
        list(text = sim_fit_text(hit, key, digits), span = nstat)
      })
      if (all(vapply(cells, function(cl) !nzchar(cl$text), logical(1)))) next
      fit_rows[[length(fit_rows) + 1L]] <- list(type = "fit", label = sim_fit_label(key, col$exclude_improper),
                                                indent = 2L + off, cells = cells)
    }
    if (length(fit_rows)) {
      body[[length(body) + 1L]] <- list(type = "subhead", label = "Model fit", indent = 1L + off)
      body <- c(body, fit_rows)
    }
  }
  header <- list()
  cg <- if (rows == "model") col$cgroup else NULL
  if (!is.null(cg)) {
    r <- rle(cg)
    header[[length(header) + 1L]] <- list(
      cells = unname(Map(function(t, n) list(text = t, span = nstat * n), r$values, r$lengths)),
      rule = TRUE)
  }
  if (length(blk_ids) > 1L || nstat > 1L || !is.null(cg)) {
    header[[length(header) + 1L]] <- list(cells = lapply(blk_lab, function(t) list(text = t, span = nstat)),
                                          rule = TRUE)
  }
  header[[length(header) + 1L]] <- list(
    cells = rep(lapply(unname(sim_stat_labels[stats]), function(t) list(text = t, span = 1L)), length(blk_ids)),
    rule = FALSE, italic = TRUE)
  list(body = body, header = header, ncol_data = nstat * length(blk_ids), unit = nstat)
}

## ---- layout "grid": one statistic, parameters x conditions, models across ------

## Grid rows of one parameter (or fit index), with a group heading where the
## group of conditions changes; rows under a heading move one level in.
sim_grid_grouped <- function(rows, groups) {
  if (is.null(groups)) return(lapply(rows, `[[`, "row"))
  out <- list(); last <- NULL
  for (x in rows) {
    g <- groups[x$ci]
    if (!identical(g, last)) {
      out[[length(out) + 1L]] <- list(type = "subhead", label = g, indent = 2L)
      last <- g
    }
    r <- x$row; r$indent <- r$indent + 1L
    out[[length(out) + 1L]] <- r
  }
  out
}

sim_build_grid <- function(col) {
  pl <- col$params; fl <- col$fit; s <- col$stats; digits <- col$digits
  nmod <- length(col$models)
  multi_group <- !is.null(pl) && length(unique(pl$group)) > 1L
  body <- list()
  if (!is.null(pl) && nrow(pl)) {
    first <- stats::ave(pl$cond * 1e9 + pl$model * 1e6 + pl$seq, pl$key, FUN = min)
    keys <- unique(pl[order(pl$type_order, first), c("group", "param_type", "subhead", "item", "key")])
    last_head <- ""
    for (r in seq_len(nrow(keys))) {
      head <- sim_param_heading(keys$param_type[r], keys$subhead[r], keys$group[r],
                                multi_group, col$labels)
      if (!identical(head, last_head)) {
        body[[length(body) + 1L]] <- list(type = "section", label = head, indent = 0L)
        last_head <- head
      }
      body[[length(body) + 1L]] <- list(type = "subhead",
                                        label = item_label(keys$item[r], keys$param_type[r], col$labels),
                                        indent = 1L)
      rows_r <- list()
      for (ci in seq_along(col$conditions)) {
        cells <- lapply(seq_len(nmod), function(mj) {
          hit <- pl[pl$cond == ci & pl$model == mj & pl$key == keys$key[r], , drop = FALSE]
          list(text = sim_cell(hit, s, digits, sim_mark_stat(col$stats)), span = 1L)
        })
        if (all(vapply(cells, function(cl) !nzchar(cl$text), logical(1)))) next
        rows_r[[length(rows_r) + 1L]] <- list(ci = ci, row = list(type = "data", label = col$clab[ci],
                                                                  indent = 2L, cells = cells))
      }
      body <- c(body, sim_grid_grouped(rows_r, col$cgroup))
    }
  }
  fkeys <- sim_fit_order(col)
  if (length(fkeys) && !is.null(fl)) {
    fit_body <- list()
    for (key in fkeys) {
      rows <- list()
      for (ci in seq_along(col$conditions)) {
        cells <- lapply(seq_len(nmod), function(mj) {
          hit <- fl[fl$cond == ci & fl$model == mj & fl$index == key, , drop = FALSE]
          list(text = sim_fit_text(hit, key, digits), span = 1L)
        })
        if (all(vapply(cells, function(cl) !nzchar(cl$text), logical(1)))) next
        rows[[length(rows) + 1L]] <- list(ci = ci, row = list(type = "fit", label = col$clab[ci],
                                                              indent = 2L, cells = cells))
      }
      rows <- sim_grid_grouped(rows, col$cgroup)
      if (length(rows)) {
        fit_body <- c(fit_body, list(list(type = "subhead", label = sim_fit_label(key, col$exclude_improper),
                                          indent = 1L)), rows)
      }
    }
    if (length(fit_body)) {
      body <- c(body, list(list(type = "section", label = "Model fit", indent = 0L)), fit_body)
    }
  }
  header <- list(list(cells = lapply(col$mlab, function(t) list(text = t, span = 1L)),
                      rule = FALSE, italic = FALSE))
  list(body = body, header = header, ncol_data = nmod, unit = 1L)
}

## ---- long format ----------------------------------------------------------------------

#' Monte Carlo results in long format, for plotting
#'
#' The numbers behind [sim_semtable()], one row per condition, model,
#' parameter and statistic (or, with `what = "fit"`, per condition, model
#' and fit index). Takes the same inputs and selection arguments as
#' [sim_semtable()].
#'
#' @inheritParams sim_semtable
#' @param what `"params"` for parameter statistics, `"fit"` for mean fit
#'   indices, replications and improper solutions.
#' @return A tibble. For `"params"`: `condition`, `model`, `group`,
#'   `param_type`, `lhs`, `op`, `rhs`, `stat`, `value`, `pop_defined` (whether
#'   a population value was given) and `pop_source` (see [sim_params()]).
#'   For `"fit"`:
#'   `condition`, `model`, `index`, `mean`, `sd` (for `"improper"`, `mean` is
#'   the count and `sd` the proportion).
#' @examples
#' \dontrun{
#' long <- sim_long(sims, params = "loadings", stats = c("rel_bias", "coverage"))
#' ggplot2::ggplot(long, ggplot2::aes(condition, value, colour = model)) +
#'   ggplot2::geom_point() + ggplot2::facet_wrap(~ stat, scales = "free_y")
#' }
#' @export
sim_long <- function(x,
                     models = NULL,
                     conditions = NULL,
                     params = sim_default_params,
                     stats = sim_default_stats,
                     fit = c("reps", "chisq", "cfi", "rmsea", "srmr"),
                     what = c("params", "fit"),
                     improper = c("psi", "theta"),
                     exclude_improper = FALSE,
                     res_files = NULL,
                     population = NULL,
                     fixed = FALSE) {
  what <- match.arg(what)
  stats <- match.arg(stats, names(sim_stat_labels), several.ok = TRUE)
  col <- sim_collect(x, models = models, conditions = conditions, params = params,
                     fit = fit, improper = improper, show_improper = TRUE,
                     exclude_improper = exclude_improper, res_files = res_files, fixed = fixed,
                     population = population)
  if (what == "fit") {
    fl <- col$fit
    if (is.null(fl)) return(tibble::tibble())
    return(tibble::tibble(condition = col$conditions[fl$cond], model = col$models[fl$model],
                          index = fl$index, mean = fl$mean, sd = fl$sd))
  }
  pl <- col$params
  if (is.null(pl)) return(tibble::tibble())
  out <- do.call(rbind, lapply(stats, function(s) {
    data.frame(condition = col$conditions[pl$cond], model = col$models[pl$model],
               group = pl$group, param_type = pl$param_type, lhs = pl$lhs, op = pl$op,
               rhs = pl$rhs, stat = s, value = pl[[s]], pop_defined = pl$pop_defined,
               pop_source = pl$pop_source, stringsAsFactors = FALSE)
  }))
  out$condition <- factor(out$condition, levels = col$conditions)
  out$model <- factor(out$model, levels = col$models)
  out$stat <- factor(out$stat, levels = stats)
  rownames(out) <- NULL
  tibble::as_tibble(out)
}
