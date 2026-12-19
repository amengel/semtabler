## Fitting tables to a printed page: width estimate, orientation choice and
## splitting by column block (e.g. one model per part).

paper_sizes <- list(letter = c(8.5, 11), a4 = c(8.27, 11.69))

# Approximate printed width (inches) of a table at a given font size.
table_width_in <- function(x, font_pt = 10) {
  ncol_data <- x$ncol - 1L
  chars <- rep(1, ncol_data)
  rows <- c(lapply(x$header, `[[`, "cells"),
            lapply(Filter(function(r) !is.null(r$cells), x$body), `[[`, "cells"))
  nch <- function(s) nchar(mk(s, "text"), type = "width")
  for (cells in rows) {                      # single-column cells first
    j <- 1L
    for (cl in cells) {
      if (cl$span == 1L) chars[j] <- max(chars[j], nch(cl$text))
      j <- j + cl$span
    }
  }
  for (cells in rows) {                      # widen for spanning cells
    j <- 1L
    for (cl in cells) {
      if (cl$span > 1L) {
        idx <- j:(j + cl$span - 1L)
        need <- nch(cl$text) - sum(chars[idx])
        if (need > 0) chars[idx] <- chars[idx] + need / cl$span
      }
      j <- j + cl$span
    }
  }
  lab <- max(c(1, vapply(x$body, function(r) nch(r$label) + 2 * r$indent, numeric(1)),
               vapply(x$header, function(r) nch(if (is.null(r$stub)) "" else r$stub), numeric(1))))
  # Calibrated against LaTeX (booktabs, Computer Modern): glyphs average
  # about 0.42-0.52 em, digits 0.5 em. Column
  # padding is \tabcolsep (6pt) on each side and does not shrink with the font.
  # smaller sizes of Computer Modern are relatively wider (optical sizes)
  char_in <- 0.5 * font_pt / 72 * max(1, (10 / font_pt)^0.4)
  pad_in <- 12 / 72.27
  (lab + sum(chars)) * char_in + (ncol_data + 1) * pad_in
}

# Column blocks a table may be split between: the top header row's spans.
column_blocks <- function(x) {
  ncol_data <- x$ncol - 1L
  if (length(x$header) > 1L) {
    spans <- vapply(x$header[[1]]$cells, function(cl) as.integer(cl$span), integer(1))
    if (sum(spans) == ncol_data) {
      ends <- cumsum(spans)
      return(Map(function(a, b) a:b, ends - spans + 1L, ends))
    }
  }
  as.list(seq_len(ncol_data))
}

subset_cells <- function(cells, cols) {
  out <- list(); j <- 1L
  for (cl in cells) {
    idx <- j:(j + cl$span - 1L)
    keep <- intersect(idx, cols)
    if (length(keep)) out[[length(out) + 1L]] <- list(text = cl$text, span = length(keep))
    j <- j + cl$span
  }
  out
}

# One part of a table holding only the given data columns.
table_part <- function(x, cols) {
  part <- x
  part$ncol <- 1L + length(cols)
  part$align <- c(x$align[1], x$align[1L + cols])
  part$header <- lapply(x$header, function(r) { r$cells <- subset_cells(r$cells, cols); r })
  body <- lapply(x$body, function(r) {
    if (!is.null(r$cells)) r$cells <- subset_cells(r$cells, cols)
    r
  })
  empty <- function(r) !is.null(r$cells) && all(vapply(r$cells, function(cl) !nzchar(cl$text), logical(1)))
  body <- Filter(Negate(empty), body)
  # drop sub-headings and sections left with nothing under them
  keep <- rep(TRUE, length(body))
  level <- function(r) if (r$type == "section") 0L else if (r$type == "subhead") r$indent else 99L
  for (i in rev(seq_along(body))) {
    r <- body[[i]]
    if (r$type %in% c("section", "subhead")) {
      nxt <- which(keep & seq_along(body) > i)
      has_child <- length(nxt) && level(body[[nxt[1]]]) > level(r)
      if (!has_child) keep[i] <- FALSE
    }
  }
  part$body <- body[keep]
  part
}

#' Split a wide table into parts that fit the page
#'
#' Divides a table between its top-level column blocks (models in the
#' default [sim_semtable()] layout, conditions in `layout = "conditions"`,
#' models or groups in [semtable()]), so each part fits `max_width` inches at
#' `font_pt`. Rows that are empty in a part are dropped from it. Each part
#' keeps the title, marked "(continued)" after the first; notes go on the
#' last part.
#'
#' @param x A `semtabler` object.
#' @param max_width Available width in inches.
#' @param font_pt Font size in points used for the width estimate.
#' @param blocks_per_part Optional fixed number of column blocks per part,
#'   instead of fitting to `max_width`.
#' @return A list of `semtabler` objects.
#' @export
split_semtable <- function(x, max_width = 9, font_pt = 8, blocks_per_part = NULL) {
  stopifnot(inherits(x, "semtabler"))
  blocks <- column_blocks(x)
  groups <- list()
  if (!is.null(blocks_per_part)) {
    idx <- split(seq_along(blocks), ceiling(seq_along(blocks) / blocks_per_part))
    groups <- lapply(idx, function(i) unlist(blocks[i]))
  } else {
    cur <- integer()
    for (b in blocks) {
      trial <- c(cur, b)
      if (length(cur) && table_width_in(table_part(x, trial), font_pt) > max_width) {
        groups[[length(groups) + 1L]] <- cur
        cur <- b
      } else cur <- trial
    }
    if (length(cur)) groups[[length(groups) + 1L]] <- cur
  }
  parts <- lapply(seq_along(groups), function(i) {
    p <- table_part(x, groups[[i]])
    if (i > 1L && !is.null(p$title)) p$title <- paste(p$title, "(continued)")
    if (i < length(groups)) p$notes <- character()
    p
  })
  parts
}

# Decide how a table goes on the page: orientation, font step and parts.
plan_page <- function(x, paper = "letter", margin = 1, sizes = c(10, 9, 8),
                      landscape = TRUE, split = TRUE) {
  pg <- paper_sizes[[paper]]
  # 5% slack for templates with wider margins than `margin`
  portrait_w <- 0.95 * (pg[1] - 2 * margin)
  landscape_w <- 0.95 * (pg[2] - 2 * margin)
  # a portrait page at any of the font sizes beats turning the page
  for (f in sizes) {
    if (table_width_in(x, f) <= portrait_w) {
      return(list(landscape = FALSE, font = f, parts = list(x)))
    }
  }
  # a near miss stays portrait at the smallest size; the shrink-only guard in
  # the LaTeX output scales it to the line width
  f_min <- sizes[length(sizes)]
  if (table_width_in(x, f_min) <= 1.1 * portrait_w) {
    return(list(landscape = FALSE, font = f_min, parts = list(x)))
  }
  if (landscape) {
    for (f in sizes) {
      if (table_width_in(x, f) <= landscape_w) return(list(landscape = TRUE, font = f, parts = list(x)))
    }
  }
  if (!split) {
    f <- sizes[length(sizes)]
    return(list(landscape = landscape, font = f, parts = list(x)))
  }
  # Splitting is needed: compare orientations and font sizes; fewest parts
  # first, then the largest font, then portrait.
  best <- NULL
  for (orient in c(FALSE, if (landscape) TRUE)) {
    w <- if (orient) landscape_w else portrait_w
    for (f in sizes) {
      parts <- split_semtable(x, max_width = w, font_pt = f)
      fits <- all(vapply(parts, function(p) table_width_in(p, f) <= w, logical(1)))
      cand <- list(landscape = orient, font = f, parts = parts, n = length(parts), fits = fits)
      better <- is.null(best) ||
        (cand$fits && !best$fits) ||
        (cand$fits == best$fits && (cand$n < best$n ||
          (cand$n == best$n && (cand$font > best$font ||
            (cand$font == best$font && !cand$landscape && best$landscape)))))
      if (better) best <- cand
    }
  }
  best[c("landscape", "font", "parts")]
}
