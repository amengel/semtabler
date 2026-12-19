## Improper solutions in Mplus Monte Carlo studies.
##
## Counts come from the per-replication TECH9 messages that
## MplusAutomation::readModels() stores in `$tech9` (Mplus OUTPUT: TECH9).
## Summaries that exclude improper replications are recomputed from the
## per-replication results file (SAVEDATA: RESULTS = file.res).

improper_types <- c(psi = "latent covariance matrix (PSI) not positive definite",
                    theta = "residual covariance matrix (THETA) not positive definite",
                    se_untrustworthy = "standard errors may not be trustworthy")

classify_tech9 <- function(msg) {
  msg <- toupper(gsub("\\s+", " ", msg))
  data.frame(
    psi = grepl("\\(PSI\\) IS NOT POSITIVE", msg),
    theta = grepl("\\(THETA\\) IS NOT POSITIVE", msg),
    se_untrustworthy = grepl("MAY NOT BE TRUSTWORTHY", msg),
    se_not_computed = grepl("COULD NOT BE COMPUTED", msg),
    nonconverged = grepl("NO CONVERGENCE|DID NOT CONVERGE|DID NOT TERMINATE NORMALLY", msg),
    stringsAsFactors = FALSE)
}

## Replication number of one TECH9 entry. Field names differ between
## MplusAutomation versions, so look at a file field, the entry's text
## ("... data file rep12.dat"), a rep field, then the entry's name.
rep_number <- function(entry, name = NULL, index = NA_integer_) {
  last_num <- function(z) {
    num <- regmatches(z, gregexpr("[0-9]+", z))[[1]]
    if (length(num)) as.integer(num[length(num)]) else NA_integer_
  }
  if (is.list(entry)) {
    for (fld in c("file", "filename", "datafile")) {
      f <- entry[[fld]]
      if (is.character(f) && length(f) && nzchar(f[1])) {
        r <- last_num(sub("\\.[A-Za-z]+$", "", basename(f[1])))
        if (!is.na(r)) return(r)
      }
    }
  }
  txt <- tech9_text(entry)
  hit <- regmatches(txt, regexpr("(?i)data file [^ :]+", txt, perl = TRUE))
  if (length(hit)) {
    r <- last_num(sub("\\.[A-Za-z]+$", "", basename(sub("(?i)^data file ", "", hit, perl = TRUE))))
    if (!is.na(r)) return(r)
  }
  hit <- regmatches(txt, regexpr("(?i)replication [0-9]+", txt, perl = TRUE))
  if (length(hit)) return(last_num(hit))
  if (is.list(entry) && !is.null(entry$rep)) {
    r <- suppressWarnings(as.integer(entry$rep[1]))
    if (!is.na(r)) return(r)
  }
  if (!is.null(name) && nzchar(name)) {
    r <- last_num(name)
    if (!is.na(r)) return(r)
  }
  as.integer(index)
}

## TECH9 read from the .out file itself. Used when readModels() kept no
## message text (it misses the "Errors for replication with data file
## rep1.dat:" layout of external Monte Carlo runs). Handles that layout and
## the "REPLICATION 1:" layout of internal ones.
tech9_from_out <- function(path) {
  if (is.null(path) || !length(path) || !nzchar(path[1]) || !file.exists(path[1])) return(NULL)
  x <- sub("\r$", "", readLines(path[1], warn = FALSE))
  i <- grep("^\\s*TECHNICAL 9 OUTPUT\\s*$", x)
  if (!length(i)) return(NULL)
  sec <- x[(i[1] + 1L):length(x)]
  # the section ends where Mplus starts the next one (an unindented capital
  # heading other than the per-replication lines), or at the timing lines
  stop_at <- grep("^\\s*(Beginning Time:|SAVEDATA INFORMATION|TECHNICAL [0-9]+ OUTPUT|DIAGRAM INFORMATION)", sec)
  if (length(stop_at)) sec <- sec[seq_len(stop_at[1] - 1L)]
  pat <- "^\\s*(Errors for replication with data file ([^:]+):|REPLICATION ([0-9]+):)"
  starts <- grep(pat, sec, perl = TRUE)
  if (!length(starts)) return(list())
  lapply(seq_along(starts), function(l) {
    end <- if (l < length(starts)) starts[l + 1L] - 1L else length(sec)
    head <- sec[starts[l]]
    body <- if (end > starts[l]) sec[(starts[l] + 1L):end] else character()
    file <- sub("^\\s*Errors for replication with data file ([^:]+):.*$", "\\1", head)
    if (identical(file, head)) file <- ""
    list(rep = rep_number(list(file = file, heading = head), index = l), file = file,
         error = trimws(gsub("\\s+", " ", paste(body, collapse = " "))))
  })
}

## Where a model's .out file is: its "filename" attribute from readModels().
mplus_out_path <- function(model) {
  f <- attr(model, "filename")
  if (is.character(f) && length(f) && nzchar(f[1])) return(f[1])
  NULL
}

## All the text in one TECH9 entry, whatever its fields are called.
tech9_text <- function(entry) {
  paste(as.character(unlist(entry, use.names = FALSE)), collapse = " ")
}

#' Problems in each replication of an Mplus Monte Carlo study
#'
#' Classifies the per-replication messages Mplus writes with `OUTPUT: TECH9`
#' (read by `MplusAutomation::readModels()` into `$tech9`). A replication is
#' *improper* when it converged but has a problem listed in `improper`:
#'
#' * `"psi"`: the latent covariance matrix is not positive definite (a latent
#'   correlation of 1 or more, or a negative latent variance)
#' * `"theta"`: the residual covariance matrix is not positive definite (a
#'   negative residual variance, i.e. a Heywood case)
#' * `"se_untrustworthy"`: standard errors may not be trustworthy
#'
#' Replications that did not converge or whose standard errors could not be
#' computed are flagged too; Mplus already leaves them out of its summaries.
#'
#' @param model An Mplus Monte Carlo model read with
#'   `MplusAutomation::readModels()` (with `TECH9` requested in Mplus).
#' @param improper Problem types that make a replication improper.
#' @param out_file Path to the model's `.out` file. When the file is there,
#'   TECH9 is read from it, because `readModels()` can drop or truncate the
#'   messages of external Monte Carlo runs ("Errors for replication with data
#'   file rep1.dat"); otherwise `$tech9` is used. Default: the path
#'   `readModels()` stored with the model.
#' @return A tibble with one row per replication that has a TECH9 message:
#'   `rep`, the problem flags, `completed` and `improper`. Attribute
#'   `"summary"` holds counts.
#' @export
sim_problems <- function(model, improper = c("psi", "theta"), out_file = NULL) {
  model <- unwrap_mplus_object(model)
  if (!is_mplus_mc(model)) {
    stop("`model` must be Mplus Monte Carlo output read with MplusAutomation::readModels().",
         call. = FALSE)
  }
  improper <- match.arg(improper, names(improper_types), several.ok = TRUE)
  t9 <- model$tech9
  if (!is.null(t9)) t9 <- Filter(Negate(is.null), unclass(t9))
  # readModels() can keep the replications but drop their messages; then read
  # the .out file directly
  no_text <- function(t) all(vapply(t, function(e) {
    if (is.list(e) && "error" %in% names(e)) !nzchar(trimws(paste(e$error, collapse = " ")))
    else !nzchar(trimws(tech9_text(e)))
  }, logical(1)))
  # The .out file is the complete record: readModels() can keep the
  # replications but drop or truncate their messages (external Monte Carlo
  # runs), so read TECH9 from the file whenever it is there.
  from_out <- tech9_from_out(if (is.null(out_file)) mplus_out_path(model) else out_file)
  if (!is.null(from_out) && length(from_out)) {
    t9 <- from_out
  } else if (!is.null(t9) && length(t9) && no_text(t9)) {
    t9 <- list()
  }
  if (is.null(t9) || !length(t9)) {
    stop(paste0("This model has no TECH9 messages. Request OUTPUT: TECH9 in Mplus and read ",
                "the output with readModels() including 'tech9' in `what` (the default)."),
         call. = FALSE)
  }
  t9 <- unclass(t9)
  if (!is.list(t9)) t9 <- as.list(t9)
  msgs <- vapply(t9, tech9_text, character(1))
  flags <- classify_tech9(msgs)
  nm <- names(t9); if (is.null(nm)) nm <- rep("", length(t9))
  reps <- vapply(seq_along(t9), function(i) rep_number(t9[[i]], nm[i], i), integer(1))
  out <- data.frame(rep = reps, flags, stringsAsFactors = FALSE)
  out$completed <- !(out$nonconverged | out$se_not_computed)
  out$improper <- out$completed & Reduce(`|`, out[improper])
  rownames(out) <- NULL
  s <- model$summaries
  n_completed <- NA_real_
  for (col in c("ChiSqM_NumComputations", "LL_NumComputations", "CFI_NumComputations")) {
    if (!is.null(s) && col %in% names(s) && !is.na(s[[col]][1])) {
      n_completed <- as.numeric(s[[col]][1]); break
    }
  }
  if (is.na(n_completed)) n_completed <- sum(out$completed)
  n_improper <- sum(out$improper)
  res <- tibble::as_tibble(out)
  attr(res, "summary") <- list(completed = n_completed, improper = n_improper,
                               proportion = if (n_completed > 0) n_improper / n_completed else NA_real_,
                               types = improper)
  res
}

## ---- per-replication results file --------------------------------------------

fit_order_map <- c("H0 Loglikelihood" = "logl", "Akaike (AIC)" = "aic",
                   "Bayesian (BIC)" = "bic", "Sample-Size Adjusted BIC" = "bic2",
                   "Chi-square : Value" = "chisq", "CFI" = "cfi", "TLI" = "tli",
                   "RMSEA : Estimate" = "rmsea", "SRMR" = "srmr")

# Read the "Order of data" list Mplus prints under RESULTS SAVING INFORMATION.
res_order <- function(out_lines) {
  out_lines <- sub("\r$", "", out_lines)
  i <- grep("^\\s*Order of data\\s*$", out_lines)[1]
  if (is.na(i)) return(NULL)
  rest <- out_lines[(i + 1):length(out_lines)]
  j <- grep("^\\s*Save file\\s*$", rest)[1]
  if (!is.na(j)) rest <- rest[seq_len(j - 1)]
  items <- trimws(rest)
  items <- items[nzchar(items) & !grepl("^\\(", items)]
  items
}

locate_mc_files <- function(model, res_file = NULL) {
  # the full path readModels() stores with the model; summaries$Filename is
  # often only the file name
  out <- mplus_out_path(model)
  if (is.null(out)) {
    out <- model$summaries$Filename
    if (is.null(out) || !length(out) || is.na(out[1])) out <- NA_character_ else out <- out[1]
  }
  if (is.null(res_file)) {
    rf <- savedata_results(model)
    if (!is.null(rf) && !is.na(out)) {
      res_file <- if (grepl("^(/|~|[A-Za-z]:)", rf)) rf else file.path(dirname(out), rf)
    } else if (!is.na(out)) {
      res_file <- sub("\\.out$", ".res", out, ignore.case = TRUE)
    }
  }
  list(out = out, res = res_file)
}

## The RESULTS file named in SAVEDATA: readModels() stores SAVEDATA either as
## a list with $results or as the command's lines of text.
savedata_results <- function(model) {
  sv <- model$input$savedata
  if (is.null(sv)) return(NULL)
  if (is.list(sv) && !is.null(sv$results)) {
    return(gsub("^\\s*|\\s*;?\\s*$", "", paste(sv$results, collapse = " ")))
  }
  txt <- paste(unlist(sv), collapse = " ")
  m <- regmatches(txt, regexpr("(?i)RESULTS\\s*(=|ARE|IS)\\s*[^;[:space:]]+", txt, perl = TRUE))
  if (!length(m)) return(NULL)
  sub("(?i)^RESULTS\\s*(=|ARE|IS)\\s*", "", m, perl = TRUE)
}

#' Recompute Monte Carlo summaries from the saved results file
#'
#' Reads the per-replication results file that Mplus writes with
#' `SAVEDATA: RESULTS = file.res`, matches its columns to the parameters in
#' the output (checking that the recomputed averages, SDs and average SEs
#' reproduce the ones Mplus printed), and recomputes the summaries for the
#' replications kept.
#'
#' @param model An Mplus Monte Carlo model read with
#'   `MplusAutomation::readModels()`.
#' @param exclude Replication numbers to leave out.
#' @param res_file Path to the results file; by default found next to the
#'   output file named in `model$summaries$Filename`.
#' @param out_file Path to the `.out` file, if it has moved since it was read.
#' @param pop Population values per parameter row, replacing the ones Mplus
#'   printed (for example from the generating input); `NULL` keeps Mplus's.
#' @return A list with `params` (one row per parameter row of
#'   `sim_params()`), `fit` (mean and SD of each fit index) and `n` (number of
#'   replications used).
#' @keywords internal
#' @noRd
mc_from_res <- function(model, exclude = integer(), res_file = NULL, out_file = NULL, pop = NULL) {
  f <- locate_mc_files(model, res_file)
  if (!is.null(out_file)) f$out <- out_file
  if (is.null(f$res) || is.na(f$res) || !file.exists(f$res)) {
    stop(sprintf(paste0("Cannot find the results file for '%s'. Excluding improper solutions ",
                        "and recomputing with new population values need SAVEDATA: RESULTS ",
                        "in Mplus; pass its path with `res_files`."),
                 if (is.na(f$out)) "this model" else basename(f$out)), call. = FALSE)
  }
  if (is.na(f$out) || !file.exists(f$out)) {
    stop(sprintf("Cannot find the output file '%s' (needed for the results-file layout).",
                 f$out), call. = FALSE)
  }
  order <- res_order(readLines(f$out, warn = FALSE))
  if (is.null(order)) stop("The output file has no RESULTS SAVING INFORMATION section.", call. = FALSE)
  fit_names <- setdiff(order, c("Replication number", "Parameter estimates", "Standard errors"))
  has_se <- "Standard errors" %in% order
  v <- scan(f$res, quiet = TRUE)
  k <- suppressWarnings(as.numeric(model$summaries$Parameters))
  if (length(k) != 1L || !is.finite(k)) {
    # infer the number of free parameters from the number of replications
    n <- NA_real_
    for (col in c("ChiSqM_NumComputations", "LL_NumComputations", "CFI_NumComputations")) {
      val <- model$summaries[[col]]
      if (!is.null(val) && is.finite(as.numeric(val[1]))) { n <- as.numeric(val[1]); break }
    }
    k <- (length(v) / n - 1 - length(fit_names)) / (1 + has_se)
  }
  w <- 1 + k * (1 + has_se) + length(fit_names)
  if (!is.finite(k) || k < 1 || k != round(k) || length(v) %% w != 0) {
    stop("The results file does not match the layout described in the output file.", call. = FALSE)
  }
  m <- matrix(v, ncol = w, byrow = TRUE)
  reps <- as.integer(m[, 1])
  est <- m[, 1 + seq_len(k), drop = FALSE]
  se <- if (has_se) m[, 1 + k + seq_len(k), drop = FALSE] else NULL
  fitm <- m[, 1 + k * (1 + has_se) + seq_along(fit_names), drop = FALSE]
  colnames(fitm) <- fit_names

  # match printed parameters to columns using all replications
  pt <- model$parameters$unstandardized
  num <- function(col) suppressWarnings(as.numeric(pt[[col]]))
  avg <- num("average"); sdv <- num("population_sd"); sea <- num("average_se")
  free <- which((!is.na(sdv) & sdv > 0) | (!is.na(sea) & sea > 0))
  cm <- colMeans(est); csd <- apply(est, 2, stats::sd)
  cs <- if (!is.null(se)) colMeans(se) else rep(0, k)
  col <- rep(NA_integer_, nrow(pt))
  for (i in free) {
    d <- abs(cm - avg[i]) + abs(csd - sdv[i]) + abs(cs - sea[i])
    col[i] <- which.min(d)
    ok <- abs(cm[col[i]] - avg[i]) < 6e-4 && abs(csd[col[i]] - sdv[i]) < 6e-4 &&
      (is.null(se) || abs(cs[col[i]] - sea[i]) < 6e-4)
    if (!ok) {
      stop(sprintf(paste0("Could not match parameter %s %s to the results file; ",
                          "the recomputed summaries would not be trustworthy."),
                   pt$paramHeader[i], pt$param[i]), call. = FALSE)
    }
  }

  keep <- !(reps %in% exclude)
  if (is.null(pop)) pop <- num("population")
  q <- 1.96   # Mplus uses +/- 1.96 standard errors
  stat <- function(i) {
    if (is.na(col[i])) {
      return(c(average = avg[i], sd = sdv[i], se = sea[i], mse = num("mse")[i],
               coverage = num("cover_95")[i], power = num("pct_sig_coef")[i]))
    }
    e <- est[keep, col[i]]
    s <- if (!is.null(se)) se[keep, col[i]] else rep(NA_real_, sum(keep))
    c(average = mean(e), sd = stats::sd(e), se = mean(s), mse = mean((e - pop[i])^2),
      coverage = mean(abs(e - pop[i]) <= q * s), power = mean(abs(e / s) > q))
  }
  ps <- t(vapply(seq_len(nrow(pt)), stat, numeric(6)))
  fit <- lapply(fit_names, function(nm) {
    x <- fitm[keep, nm]
    # Mplus divides by n (not n - 1) for the SD of fit statistics
    c(mean = mean(x), sd = if (length(x) > 1L) stats::sd(x) * sqrt((length(x) - 1) / length(x)) else NA_real_)
  })
  names(fit) <- unname(ifelse(fit_names %in% names(fit_order_map),
                              fit_order_map[fit_names], fit_names))
  list(params = ps, fit = fit, n = sum(keep), n_all = length(reps))
}
