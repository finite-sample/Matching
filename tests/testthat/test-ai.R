test_that("Skipped strata do not enter the Abadie-Imbens variance", {
  tr <- c(1, 1, 1, 0, 0, 0, 0, 1)
  x <- c(0, 1, 2, 0, 1, 2, 3, 1)
  y <- x + 5 * tr
  fit <- Matchby(y, tr, x, by=c(rep(1, 7), 2), ties=TRUE,
                 AI=TRUE, print.level=0)
  # All three treated observations have distinct controls and the same effect.
  expect_equal(fit$est, 5)
  expect_equal(fit$se, 0)
})

test_that("Unmatched treated rows in a retained group do not affect AI variance", {
  tr <- c(1, 1, 1, 0, 0, 0, 0)
  x <- c(0, 1, 100, 0, 1, 2, 3)
  fit <- function(y, ...) Matchby(y, tr, x, rep(1, 7), ties=TRUE,
                                  AI=TRUE, print.level=0, ...)
  equal <- fit(x + 5 * tr, exact=TRUE)
  expect_equal(equal$ndrops, 1)
  expect_equal(equal$est, 5)
  expect_equal(equal$se, 0)

  # Effects 3 and 7, each with a distinct control. The denominator is 2^2.
  unequal <- fit(c(3, 8, 105, 0, 1, 2, 3), caliper=0.001)
  expect_equal(unequal$est, 5)
  expect_equal(unequal$se, sqrt(2))
})

test_that("A treated row with tied controls contributes once to AI variance", {
  tr <- c(1, 1, 0, 0, 0, 0)
  x <- c(0, 1, 0, 0, 1, 2)
  fit <- Matchby(c(3, 8, 0, 0, 1, 2), tr, x, rep(1, 6), ties=TRUE,
                 AI=TRUE, print.level=0)
  expect_equal(length(fit$index.treated), 3)
  expect_equal(fit$se, sqrt(2))
})

test_that("Control reuse also uses the matched denominator", {
  tr <- c(1, 1, 1, 0, 0, 0, 0)
  x <- c(0, 0, 100, 0, 1, 2, 3)
  fit <- Matchby(c(3, 7, 105, 0, 1, 2, 3), tr, x, rep(1, 7),
                 exact=TRUE, ties=TRUE, AI=TRUE, print.level=0)
  expect_equal(fit$index.control, c(4, 4))
  # Effects 3 and 7 contribute 8/4. Reusing control 4 adds 2*(4-2)/4.
  expect_equal(fit$se, sqrt(3))
})
