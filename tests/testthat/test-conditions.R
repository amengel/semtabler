nm <- c("r80_s00_n1000_low_aligned", "one_s60_n1000_high_balanced")

test_that("sim_conditions splits coded and word pieces", {
  cf <- sim_conditions(nm, word_factors = c("structure", "loading", "keying"),
                       fill = list(structure = "two"))
  expect_s3_class(cf, "tbl_df")
  expect_equal(cf$condition, nm)
  expect_equal(cf$label, c("r = .80, s = .00, n = 1000, low, aligned",
                           "one, s = .60, n = 1000, high, balanced"))
  expect_equal(cf$r, c(0.8, NA))
  expect_equal(cf$s, c(0, 0.6))
  expect_equal(cf$n, c(1000, 1000))
  expect_equal(cf$structure, c("two", "one"))
  expect_equal(cf$loading, c("low", "high"))
  expect_equal(cf$keying, c("aligned", "balanced"))
})

test_that("sim_conditions defaults, whole numbers and errors", {
  cf <- sim_conditions(c("n250_aligned", "n500_balanced"))
  expect_equal(names(cf), c("condition", "label", "n", "word1"))
  expect_equal(cf$n, c(250, 500))
  expect_equal(sim_conditions("r80", decimal_digits = NULL)$r, 80)
  expect_equal(sim_conditions("r80", decimal_digits = NULL)$label, "r = 80")
  expect_true(is.na(sim_conditions(nm, word_factors = c("structure", "loading", "keying"))$structure[1]))
  expect_error(sim_conditions(nm, word_factors = c("loading", "keying")), "word piece")
  expect_error(sim_conditions("n250_n500"), "twice")
})

test_that("sim_semtable labels conditions from their factors", {
  mc <- readRDS(test_path("fixtures", "mplus_montecarlo.rds"))$ex12_1
  sims <- list(n500_low = list(A = mc), n250_high = list(A = mc))
  heads <- function(tab) vapply(Filter(function(r) r$type == "section", tab$body), `[[`, "", "label")
  expect_equal(heads(sim_semtable(sims, params = "loadings", stats = "average", fit = NULL)),
               c("n500_low", "n250_high"))
  tab <- sim_semtable(sims, params = "loadings", stats = "average", fit = NULL,
                      condition_factors = TRUE)
  expect_equal(heads(tab), c("n = 500, low", "n = 250, high"))
  cf <- sim_conditions(names(sims))
  cf$label[2] <- "Small N"
  tab2 <- sim_semtable(sims, params = "loadings", stats = "average", fit = NULL,
                       condition_factors = cf, condition_labels = c(n500_low = "Large N"))
  expect_equal(heads(tab2), c("Large N", "Small N"))
  g <- sim_semtable(sims, layout = "conditions", params = "loadings", stats = "average",
                    fit = NULL, condition_factors = TRUE)
  expect_equal(vapply(g$header[[1]]$cells, `[[`, "", "text"), c("n = 500, low", "n = 250, high"))
  expect_error(sim_semtable(sims, condition_factors = "yes"), "condition_factors")
})

mc12 <- readRDS(test_path("fixtures", "mplus_montecarlo.rds"))$ex12_1
shift12 <- function(by) { m <- mc12; m$parameters$unstandardized$average <- m$parameters$unstandardized$average + by; m }
sims4 <- list(n500_low = list(A = shift12(0), B = shift12(.01)),
              n250_low = list(A = shift12(.02), B = shift12(.03)),
              n500_high = list(A = shift12(.04), B = shift12(.05)),
              n250_high = list(A = shift12(.06), B = shift12(.07)))
sections <- function(tab) vapply(Filter(function(r) r$type == "section", tab$body),
                                 function(r) paste0(r$indent, ":", r$label), "")

test_that("sort_by orders conditions, numbers numerically and '-' for descending", {
  t1 <- sim_semtable(sims4, params = "loadings", stats = "average", fit = NULL, sort_by = "n")
  expect_equal(sections(t1), c("0:n250_low", "0:n250_high", "0:n500_low", "0:n500_high"))
  t2 <- sim_semtable(sims4, params = "loadings", stats = "average", fit = NULL,
                     sort_by = c("-n", "word1"))
  expect_equal(sections(t2), c("0:n500_high", "0:n500_low", "0:n250_high", "0:n250_low"))
  # values follow their conditions after sorting
  df <- as.data.frame(t1)
  expect_equal(df[which(trimws(df[[1]]) == "Y2")[1], 2], formatC(1.0028 + .02, format = "f", digits = 3))
  expect_error(sim_semtable(sims4, sort_by = "size"), "Unknown condition factor: size.*n, word1")
})

test_that("group_by puts a heading above each group and drops the factor from labels", {
  t3 <- sim_semtable(sims4, params = "loadings", stats = "average", fit = "reps",
                     word_factors = "loading", group_by = "loading", sort_by = "n")
  expect_equal(sections(t3), c("0:loading = high", "1:n = 250", "1:n = 500",
                               "0:loading = low", "1:n = 250", "1:n = 500"))
  sub <- Filter(function(r) r$type == "subhead", t3$body)
  expect_true(all(vapply(sub, `[[`, 0L, "indent") == 2L))
  # hand labels win and keep their text
  t4 <- sim_semtable(sims4, params = "loadings", stats = "average", fit = NULL,
                     word_factors = "loading", group_by = "loading",
                     condition_labels = c(n500_low = "Large sample"))
  expect_true("1:Large sample" %in% sections(t4))
  # numeric grouping factor
  t5 <- sim_semtable(sims4, params = "loadings", stats = "average", fit = NULL,
                     word_factors = "loading", group_by = "-n")
  expect_equal(sections(t5)[c(1, 4)], c("0:n = 500", "0:n = 250"))
  expect_equal(sections(t5)[2:3], c("1:low", "1:high"))
})

test_that("groups in the conditions and grid layouts; factors order words", {
  tc <- sim_semtable(sims4, layout = "conditions", params = "loadings", stats = "average", fit = NULL,
                     word_factors = "loading", group_by = "loading", sort_by = "n")
  top <- tc$header[[1]]$cells
  expect_equal(vapply(top, `[[`, "", "text"), c("loading = high", "loading = low"))
  expect_equal(vapply(top, `[[`, 0L, "span"), c(2L, 2L))
  expect_equal(vapply(tc$header[[2]]$cells, `[[`, "", "text"), c("n = 250", "n = 500", "n = 250", "n = 500"))
  parts <- split_semtable(tc, blocks_per_part = 1)
  expect_length(parts, 2)                                     # whole groups per part
  tg <- sim_semtable(sims4, layout = "grid", params = "loadings", stats = "average", fit = "reps",
                     word_factors = "loading", group_by = "loading", sort_by = "n")
  sub <- vapply(Filter(function(r) r$type == "subhead" && r$indent == 2L, tg$body), `[[`, "", "label")
  expect_true(all(sub %in% c("loading = high", "loading = low")))
  dat <- Filter(function(r) r$type %in% c("data", "fit"), tg$body)
  expect_true(all(vapply(dat, `[[`, 0L, "indent") == 3L))
  # a factor column in a sim_conditions() table sets the order of words
  cf <- sim_conditions(names(sims4), word_factors = "loading")
  cf$loading <- factor(cf$loading, levels = c("low", "high"))
  attr(cf, "parts") <- attr(sim_conditions(names(sims4), word_factors = "loading"), "parts")
  tf <- sim_semtable(sims4, params = "loadings", stats = "average", fit = NULL,
                     condition_factors = cf, group_by = "loading")
  expect_equal(sections(tf)[c(1, 4)], c("0:loading = low", "0:loading = high"))
})

test_that("a single group gets no heading and keeps full labels", {
  one <- sims4[c("n500_low", "n250_low")]
  t1 <- sim_semtable(one, params = "loadings", stats = "average", fit = "reps",
                     word_factors = "loading", group_by = "loading", sort_by = "n")
  expect_equal(sections(t1), c("0:n = 250, low", "0:n = 500, low"))
  tg <- sim_semtable(one, layout = "grid", params = "loadings", stats = "average", fit = "reps",
                     word_factors = "loading", group_by = "loading")
  expect_false(any(vapply(tg$body, function(r) identical(r$label, "loading = low"), logical(1))))
  tc <- sim_semtable(one, layout = "conditions", params = "loadings", stats = "average", fit = NULL,
                     word_factors = "loading", group_by = "loading")
  expect_length(tc$header, 2L)                     # condition labels and statistic names only
})
