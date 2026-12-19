mae <- readRDS(test_path("fixtures", "mplusautomation_examples.rds"))

test_that("Mplus estimation warnings go in the note; input notices do not", {
  tab <- semtable(mae$cfares, fit = NULL)
  expect_true(paste("Mplus warning: The residual covariance matrix (THETA) is not positive",
                    "definite (variable PETAL_LENG).") %in% tab$notes)
  expect_false(any(grepl("8 characters|INPUT INSTRUCTIONS", tab$notes, ignore.case = TRUE)))
  # cont4 has only an input notice (MEANSTRUCTURE default): no warning line
  expect_false(any(grepl("warning", semtable(mae$cfares2)$notes, ignore.case = TRUE)))
  # off
  expect_false(any(grepl("warning", semtable(mae$cfares, include_warnings = FALSE)$notes)))
  # several models: named
  two <- semtable(list(A = mae$cfares, B = mae$cfares2), fit = NULL)
  expect_true(any(grepl("^Mplus warning \\(A\\): The residual covariance matrix", two$notes)))
  expect_false(any(grepl("\\(B\\)", two$notes)))
  # compare_fit too
  cf <- compare_fit(A = mae$cfares, B = mae$cfares2, nested = FALSE)
  expect_true(any(grepl("^Mplus warning \\(A\\)", cf$notes)))
  expect_false(any(grepl("warning", compare_fit(A = mae$cfares, B = mae$cfares2, nested = FALSE,
                                                include_warnings = FALSE)$notes)))
})

test_that("Mplus errors and parameter-specific warnings are shortened", {
  m <- mae$cfares
  m$errors <- list(c("*** ERROR", "THE MODEL ESTIMATION DID NOT TERMINATE NORMALLY DUE TO AN ERROR IN THE",
                     "COMPUTATION.  CHANGE YOUR MODEL AND/OR STARTING VALUES."))
  m$warnings <- list(c("THE STANDARD ERRORS OF THE MODEL PARAMETER ESTIMATES MAY NOT BE",
                       "TRUSTWORTHY FOR SOME PARAMETERS DUE TO A NON-POSITIVE DEFINITE",
                       "FIRST-ORDER DERIVATIVE PRODUCT MATRIX.  THIS MAY BE DUE TO THE STARTING",
                       "VALUES.  PROBLEM INVOLVING THE FOLLOWING PARAMETER:", "Parameter 15, F2 BY Y8"))
  w <- semtabler:::mplus_warnings(m)
  expect_equal(w[1], "Error: The model estimation did not terminate normally due to an error in the computation")
  expect_match(w[2], "^The standard errors of the model parameter estimates may not be trustworthy")
  expect_match(w[2], "\\(parameter 15, F2 BY Y8\\)$")
})

test_that("lavaan: negative variances and non-convergence are noted", {
  fit <- suppressWarnings(lavaan::cfa("F =~ Sepal.Length + Sepal.Width + Petal.Length + Petal.Width",
                                      data = iris))
  tab <- semtable(fit, fit = NULL)
  expect_true("lavaan warning: Negative variance estimate (Petal.Length)." %in% tab$notes)
  ok <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  expect_false(any(grepl("warning", semtable(ok)$notes)))
  nc <- suppressWarnings(lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939,
                                     control = list(iter.max = 1)))
  if (!lavaan::lavInspect(nc, "converged")) {
    expect_true(any(grepl("did not converge", semtabler:::lavaan_warnings(nc))))
  }
})
