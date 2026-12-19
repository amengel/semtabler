## ---- Which population values the analysis model defines -------------------
##
## Mplus takes Monte Carlo population values from the analysis MODEL command:
## a value given with * (starting value) or @ (fixed) is the population value.
## A parameter given no value gets an Mplus default starting value (for
## example, intercepts from the data), which is printed as "Population" all
## the same. These helpers read the MODEL command and say, for each row of
## the Mplus parameter table, whether its population value was given.

## "y2-y4" -> Y2 Y3 Y4; other names unchanged (upper case).
expand_mplus_range <- function(tok) {
  tok <- toupper(tok)
  m <- regmatches(tok, regexec("^([A-Z_]*[A-Z_.])([0-9]+)-([A-Z_]*[A-Z_.])?([0-9]+)$", tok))[[1]]
  if (length(m) == 5L && (m[4] == "" || m[4] == m[2])) {
    a <- as.integer(m[3]); b <- as.integer(m[5])
    if (!is.na(a) && !is.na(b) && b >= a && b - a < 1000) return(paste0(m[2], a:b))
  }
  tok
}

## One list of items ("y1@1 y2-y4*1 x1") -> data frame of name and whether a
## value (* or @ with a number) was given.
mplus_items <- function(txt) {
  txt <- gsub("\\([^)]*\\)", " ", txt)                      # labels: (lm)
  txt <- gsub("([*@])\\s+", "\\1", txt)                     # "y1* 0.5"
  toks <- strsplit(trimws(txt), "\\s+")[[1]]
  toks <- toks[nzchar(toks)]
  out <- lapply(toks, function(t) {
    name <- sub("[*@].*$", "", t)
    val <- if (grepl("[*@]", t)) sub("^[^*@]*[*@]", "", t) else ""
    given <- grepl("^[-+]?([0-9]*\\.)?[0-9]+([eE][-+]?[0-9]+)?$", val)
    if (!nzchar(name)) return(NULL)
    data.frame(name = expand_mplus_range(name), given = given,
               value = if (given) as.numeric(val) else NA_real_, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) data.frame(name = character(), given = logical(), value = numeric()) else out
}

## The (paramHeader, param) pairs the MODEL command gives a value, as keys
## "HEADER|PARAM" in Mplus's upper-case naming. NULL when there is no MODEL
## text to read.
mplus_defined_params <- function(model_text) {
  v <- mplus_model_values(model_text)
  if (is.null(v)) NULL else unique(v$key)
}

## The values the MODEL text gives (with * or @), one row per
## "HEADER|PARAM" key in Mplus's upper-case naming: data frame of key and
## value. With `overall_only`, statements after the first %...% section
## label (class- or group-specific parts) are ignored. NULL when there is no
## text to read.
mplus_model_values <- function(model_text, overall_only = FALSE) {
  if (is.null(model_text) || !length(model_text)) return(NULL)
  txt <- paste(model_text, collapse = "\n")
  txt <- gsub("![^\n]*", "", txt)                           # comments
  if (overall_only) txt <- sub("%.*$", "", txt)
  txt <- gsub("%[^%]*%", ";", txt)                          # %WITHIN%, %c#1%
  st <- trimws(gsub("[[:space:]]+", " ", strsplit(txt, ";", fixed = TRUE)[[1]]))
  st <- st[nzchar(st)]
  keys <- character(); vals <- numeric()
  add <- function(header, items) {
    it <- items[items$given, , drop = FALSE]
    if (nrow(it)) {
      keys <<- c(keys, paste(toupper(header), it$name, sep = "|"))
      vals <<- c(vals, it$value)
    }
  }
  for (s in st) {
    up <- toupper(s)
    if (grepl(" BY ", up, fixed = TRUE)) {
      parts <- regmatches(s, regexpr("(?i) by ", s, perl = TRUE), invert = TRUE)[[1]]
      for (f in strsplit(trimws(parts[1]), " ")[[1]]) add(paste0(f, ".BY"), mplus_items(parts[2]))
    } else if (grepl(" ON ", up, fixed = TRUE)) {
      parts <- regmatches(s, regexpr("(?i) on ", s, perl = TRUE), invert = TRUE)[[1]]
      for (y in mplus_items(parts[1])$name) add(paste0(y, ".ON"), mplus_items(parts[2]))
    } else if (grepl(" WITH ", up, fixed = TRUE)) {
      parts <- regmatches(s, regexpr("(?i) with ", s, perl = TRUE), invert = TRUE)[[1]]
      rhs <- mplus_items(parts[2])
      for (a in mplus_items(parts[1])$name) {
        add(paste0(a, ".WITH"), rhs)
        if (any(rhs$given)) {                                # Mplus may print either order
          keys <- c(keys, paste0(rhs$name[rhs$given], ".WITH|", a))
          vals <- c(vals, rhs$value[rhs$given])
        }
      }
    } else if (grepl("|", s, fixed = TRUE)) {
      parts <- strsplit(s, "|", fixed = TRUE)[[1]]          # growth: i s | y1@0 y2@1
      for (f in strsplit(trimws(parts[1]), " ")[[1]]) {
        if (nzchar(f)) {
          it <- mplus_items(parts[2])
          keys <- c(keys, paste0(toupper(f), ".||", it$name))
          vals <- c(vals, it$value)
        }
      }
    } else if (grepl("^\\[", s)) {
      it <- mplus_items(gsub("[][]", " ", s))
      thr <- grepl("\\$", it$name)
      add("Thresholds", it[thr, , drop = FALSE])
      for (h in c("Intercepts", "Means")) add(h, it[!thr, , drop = FALSE])
    } else {
      it <- mplus_items(s)
      for (h in c("Variances", "Residual.Variances")) add(h, it)
    }
  }
  if (!length(keys)) return(data.frame(key = character(), value = numeric()))
  out <- data.frame(key = keys, value = vals, stringsAsFactors = FALSE)
  # a later statement overrides an earlier one, as in Mplus
  out <- out[!duplicated(out$key, fromLast = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

## Logical per row of an Mplus parameter table: TRUE when the analysis MODEL
## gave its population value, FALSE when Mplus used a default, NA when the
## MODEL text is not available.
mplus_pop_defined <- function(model, pt = model$parameters$unstandardized) {
  # exact match: $model would also find "model.population"
  keys <- mplus_defined_params(model$input[["model", exact = TRUE]])
  if (is.null(keys)) return(rep(NA, nrow(pt)))
  paste(toupper(pt$paramHeader), toupper(pt$param), sep = "|") %in% keys
}

## ---- Population values from a generating input --------------------------------
##
## For an external Monte Carlo study, the data are generated by a separate
## Mplus run (for example gen.inp) whose MODEL POPULATION command holds the
## true values; the analysis inputs only carry starting values. These
## helpers read that command and match its values to the analysis model's
## parameter table by name.

## Mplus command names that start a new command (and so end the one before).
mplus_command_re <- paste0("^\\s*(TITLE|DATA|VARIABLE|DEFINE|ANALYSIS|MODEL|OUTPUT|",
                           "SAVEDATA|PLOT|MONTECARLO)\\b[^:;]*:")

## Lines of the MODEL POPULATION command of an input file (text after the
## colon included), or NULL when the file has none. Group-specific
## MODEL POPULATION-label commands are not read.
read_model_population <- function(path) {
  lines <- sub("\r$", "", readLines(path, warn = FALSE))
  lines <- sub("!.*$", "", lines)
  starts <- grep(mplus_command_re, lines, ignore.case = TRUE, perl = TRUE)
  hit <- grep("^\\s*MODEL\\s+POPULATION\\s*:", lines, ignore.case = TRUE, perl = TRUE)
  if (!length(hit)) return(NULL)
  i <- hit[1]
  nxt <- starts[starts > i]
  j <- if (length(nxt)) nxt[1] - 1L else length(lines)
  body <- lines[i:j]
  body[1] <- sub("^\\s*MODEL\\s+POPULATION\\s*:", "", body[1], ignore.case = TRUE, perl = TRUE)
  if (length(grep("^\\s*MODEL\\s+POPULATION-", lines, ignore.case = TRUE, perl = TRUE))) {
    warning(sprintf(paste0("'%s' has group-specific MODEL POPULATION commands; only the ",
                           "overall MODEL POPULATION is used."), basename(path)), call. = FALSE)
  }
  body
}

## The input file in `dir` with a MODEL POPULATION command, or NULL when
## there is none. Several such files is an error: name the one to use.
find_population_inp <- function(dir) {
  if (is.null(dir) || is.na(dir) || !dir.exists(dir)) return(NULL)
  inps <- list.files(dir, pattern = "\\.inp$", ignore.case = TRUE, full.names = TRUE)
  has <- vapply(inps, function(f) !is.null(read_model_population(f)), logical(1))
  inps <- inps[has]
  if (length(inps) > 1L) {
    stop(sprintf(paste0("Several input files in '%s' have MODEL POPULATION (%s); ",
                        "name the one to use, e.g. population = \"%s\"."),
                 dir, paste(basename(inps), collapse = ", "), basename(inps[1])), call. = FALSE)
  }
  if (length(inps)) unname(inps) else NULL
}

## Resolve `population` for one model to a file path, or NULL:
## NULL -> none; "auto" -> the one input in the model's folder with MODEL
## POPULATION; a relative path -> looked up in the model's folder first; an
## absolute or existing path -> used as is.
resolve_population_file <- function(population, model) {
  if (is.null(population) || isFALSE(population)) return(NULL)
  if (!is.character(population) || length(population) != 1L || is.na(population)) {
    stop("`population` must be NULL, \"auto\", or the path of an Mplus input file.", call. = FALSE)
  }
  out <- locate_mc_files(model)$out
  dir <- if (!is.null(out) && !is.na(out)) dirname(out) else NULL
  if (identical(tolower(population), "auto")) return(find_population_inp(dir))
  cand <- c(if (!is.null(dir) && !grepl("^(/|~|[A-Za-z]:)", population)) file.path(dir, population),
            population)
  cand <- cand[file.exists(cand)]
  if (!length(cand)) {
    stop(sprintf("Cannot find the population input '%s'%s.", population,
                 if (!is.null(dir)) sprintf(" (looked in '%s')", dir) else ""), call. = FALSE)
  }
  normalizePath(cand[1], winslash = "/", mustWork = TRUE)
}

## Population values from `file` matched to the rows of an Mplus parameter
## table by (paramHeader, param); NA where the file gives no value.
mplus_population_lookup <- function(file, pt) {
  body <- read_model_population(file)
  if (is.null(body)) {
    stop(sprintf("'%s' has no MODEL POPULATION command.", basename(file)), call. = FALSE)
  }
  v <- mplus_model_values(body, overall_only = TRUE)
  key <- paste(toupper(pt$paramHeader), toupper(pt$param), sep = "|")
  v$value[match(key, v$key)]
}
