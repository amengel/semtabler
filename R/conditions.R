#' Condition factors from simulation folder names
#'
#' Splits condition names such as `r80_s00_n1000_low_aligned` into the
#' design factors they encode, so conditions can be labeled, sorted and
#' grouped. Names are split at underscores. A piece made of letters followed
#' by digits names itself: `r80` is factor `r` with value .80 and `n1000` is
#' factor `n` with value 1000. Pieces that are words only (`low`, `aligned`)
#' are named by `word_factors`, matched from the right, so a name with fewer
#' words leaves the leading word factors missing: with
#' `word_factors = c("structure", "loading", "keying")`,
#' `one_s60_n1000_high_balanced` has structure "one", while
#' `r80_s00_n1000_low_aligned` has no structure word (use `fill` to supply
#' one, for example `fill = list(structure = "two")`).
#'
#' @param x Condition names: a character vector, or simulation output as
#'   accepted by [sim_semtable()] (its condition names are used).
#' @param word_factors Names for the word-only pieces, matched from the
#'   right. Default: `word1`, `word2`, ... counted from the left of the
#'   longest name.
#' @param fill Optional named list of values for factors a name does not
#'   contain, e.g. `list(structure = "two")`. Filled values are not added to
#'   the label.
#' @param decimal_digits Codes with exactly this many digits are read as
#'   decimals (`r80` = .80, `s00` = .00); others as whole numbers
#'   (`n1000` = 1000). `NULL` reads every code as a whole number.
#' @return A tibble with one row per condition: `condition` (the name),
#'   `label` (e.g. "r = .80, s = .00, n = 1000, low, aligned"), then one
#'   column per factor (numbers for coded pieces, characters for words).
#' @examples
#' sim_conditions(c("r80_s00_n1000_low_aligned", "one_s60_n1000_high_balanced"),
#'                word_factors = c("structure", "loading", "keying"),
#'                fill = list(structure = "two"))
#' @export
sim_conditions <- function(x, word_factors = NULL, fill = NULL, decimal_digits = 2) {
  nm <- if (is.character(x)) x else names(sim_structure(x))
  if (!length(nm)) stop("No condition names found.", call. = FALSE)
  pieces <- strsplit(nm, "_", fixed = TRUE)
  coded <- function(t) grepl("^[A-Za-z]+[0-9]+$", t)
  n_words <- vapply(pieces, function(p) sum(!coded(p)), integer(1))
  if (is.null(word_factors)) {
    word_factors <- if (max(n_words) > 0) paste0("word", seq_len(max(n_words))) else character()
  }
  too_many <- n_words > length(word_factors)
  if (any(too_many)) {
    stop(sprintf("Condition '%s' has %d word piece(s) but `word_factors` names %d.",
                 nm[which(too_many)[1]], n_words[which(too_many)[1]], length(word_factors)),
         call. = FALSE)
  }
  num_text <- function(d) {
    if (!is.null(decimal_digits) && nchar(d) == decimal_digits) {
      v <- as.numeric(d) / 10^decimal_digits
      list(value = v, text = sub("^0\\.", ".", formatC(v, format = "f", digits = decimal_digits)))
    } else {
      list(value = as.numeric(d), text = d)
    }
  }
  rows <- vector("list", length(nm))
  labels <- character(length(nm))
  parts <- vector("list", length(nm))
  order_key <- list()
  for (i in seq_along(nm)) {
    p <- pieces[[i]]
    is_c <- coded(p)
    words <- p[!is_c]
    wnames <- if (length(words)) utils::tail(word_factors, length(words)) else character()
    vals <- list(); lab <- character(); labf <- character(); wi <- 0L
    for (j in seq_along(p)) {
      if (is_c[j]) {
        f <- sub("[0-9]+$", "", p[j])
        nt <- num_text(sub("^[A-Za-z]+", "", p[j]))
        if (!is.null(vals[[f]])) {
          stop(sprintf("Condition '%s' has factor '%s' twice.", nm[i], f), call. = FALSE)
        }
        vals[[f]] <- nt$value
        lab <- c(lab, paste(f, "=", nt$text)); labf <- c(labf, f)
      } else {
        wi <- wi + 1L
        f <- wnames[wi]
        vals[[f]] <- p[j]
        lab <- c(lab, p[j]); labf <- c(labf, f)
      }
      order_key[[f]] <- min(order_key[[f]] %||% Inf, j)
    }
    rows[[i]] <- vals
    labels[i] <- paste(lab, collapse = ", ")
    parts[[i]] <- stats::setNames(lab, labf)
  }
  fac <- names(order_key)[order(unlist(order_key), match(names(order_key), names(order_key)))]
  out <- tibble::tibble(condition = nm, label = labels)
  for (f in fac) {
    v <- lapply(rows, function(r) r[[f]])
    is_num <- all(vapply(v, function(z) is.null(z) || is.numeric(z), logical(1)))
    filled <- fill[[f]]
    col <- vapply(v, function(z) {
      if (is.null(z)) { if (is.null(filled)) NA_character_ else as.character(filled) }
      else as.character(z)
    }, character(1))
    out[[f]] <- if (is_num && (is.null(filled) || is.numeric(filled))) as.numeric(col) else col
  }
  unused <- setdiff(names(fill), fac)
  for (f in unused) out[[f]] <- rep(fill[[f]], length(nm))
  attr(out, "parts") <- stats::setNames(parts, nm)   # label pieces, by factor
  out
}

## ---- Sorting and grouping conditions in sim_semtable() ---------------------

## Order, group headings and labels for the conditions of a collected study.
## `cf` is a sim_conditions() table; `sort_by`/`group_by` name its factors,
## "-n" for descending. Returns list(order, group, label).
sim_arrange <- function(conditions, labels, cf, sort_by = NULL, group_by = NULL,
                        fixed_labels = character()) {
  facs <- setdiff(names(cf), c("condition", "label"))
  strip <- function(v) sub("^-", "", v)
  bad <- setdiff(strip(c(group_by, sort_by)), facs)
  if (length(bad)) {
    stop(sprintf("Unknown condition factor%s: %s. Factors read from the names: %s.",
                 if (length(bad) > 1L) "s" else "", paste(bad, collapse = ", "),
                 if (length(facs)) paste(facs, collapse = ", ") else "none"), call. = FALSE)
  }
  hit <- match(conditions, cf$condition)
  if (anyNA(hit)) {
    stop("No factors for condition(s): ", paste(conditions[is.na(hit)], collapse = ", "),
         call. = FALSE)
  }
  row <- cf[hit, , drop = FALSE]
  key <- function(spec) {
    f <- strip(spec); v <- row[[f]]
    k <- if (is.factor(v)) as.integer(v) else if (is.numeric(v)) v
         else match(v, sort(unique(v[!is.na(v)])))
    if (startsWith(spec, "-")) -k else k
  }
  specs <- c(group_by, sort_by[!strip(sort_by) %in% strip(group_by)])
  ord <- if (length(specs)) do.call(order, c(lapply(specs, key), list(na.last = TRUE)))
         else seq_along(conditions)

  parts <- attr(cf, "parts")
  piece <- function(i, f) {
    pp <- if (!is.null(parts)) parts[[row$condition[i]]] else NULL
    if (!is.null(pp) && f %in% names(pp)) {
      txt <- unname(pp[f])
      if (grepl(" = ", txt, fixed = TRUE)) txt else paste(f, "=", txt)
    } else {
      v <- row[[f]][i]
      if (is.na(v)) NA_character_ else paste(f, "=", v)
    }
  }
  group <- NULL
  out_lab <- labels
  if (length(group_by)) {
    g <- strip(group_by)
    group <- vapply(seq_along(conditions), function(i) {
      bits <- vapply(g, function(f) piece(i, f), character(1))
      bits <- bits[!is.na(bits)]
      if (length(bits)) paste(bits, collapse = ", ") else ""
    }, character(1))
    # a single group gets no heading, and its conditions keep full labels
    if (length(unique(group)) < 2L) group <- NULL
    # labels without the grouping factors (not for labels given by hand)
    if (!is.null(group) && !is.null(parts)) {
      for (i in seq_along(conditions)) {
        if (conditions[i] %in% fixed_labels) next
        pp <- parts[[row$condition[i]]]
        if (is.null(pp)) next
        rest <- pp[!names(pp) %in% g]
        if (length(rest)) out_lab[i] <- paste(rest, collapse = ", ")
      }
    }
  }
  list(order = ord, group = if (is.null(group)) NULL else group[ord], label = out_lab[ord])
}
