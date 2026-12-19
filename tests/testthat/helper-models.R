# Shared fitted models. No random numbers are used in the tests; if any are
# added, call set.seed(1693) first.
HS <- "visual  =~ x1 + x2 + x3
       textual =~ x4 + x5 + x6
       speed   =~ x7 + x8 + x9"
hs <- lavaan::HolzingerSwineford1939

fit_ml <- lavaan::cfa(HS, data = hs)
fit_mlr <- lavaan::cfa(HS, data = hs, estimator = "MLR")
fit_cfg <- lavaan::cfa(HS, data = hs, group = "school")
fit_met <- lavaan::cfa(HS, data = hs, group = "school", group.equal = "loadings")
fit_sca <- lavaan::cfa(HS, data = hs, group = "school",
                       group.equal = c("loadings", "intercepts"))

hs_ord <- hs
for (v in paste0("x", 1:9)) {
  hs_ord[[v]] <- cut(hs_ord[[v]], stats::quantile(hs_ord[[v]], c(0, 1/3, 2/3, 1)),
                     include.lowest = TRUE, labels = FALSE)
}
ord <- paste0("x", 1:9)
fit_cat <- suppressWarnings(lavaan::cfa(HS, data = hs_ord, ordered = ord, group = "school"))
fit_cat2 <- suppressWarnings(lavaan::cfa(HS, data = hs_ord, ordered = ord, group = "school",
                                         group.equal = c("loadings", "thresholds")))

fit_sem <- lavaan::sem("ind60 =~ x1 + x2 + x3
                        dem60 =~ y1 + y2 + y3 + y4
                        dem60 ~ ind60
                        y1 ~~ y3",
                       data = lavaan::PoliticalDemocracy)
