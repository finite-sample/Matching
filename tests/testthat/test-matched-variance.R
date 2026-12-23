test_that("unmatched focal rows have no contribution to the variance", {
  x <- c(0, 2, 4, 0, 2, 6)
  tr <- rep(1:0, each = 3)
  y <- c(5, 7, 9, 0, 2, 1)
  for (target in c("ATT", "ATC", "ATE")) {
    fit <- Match(y, tr, x, exact = TRUE, estimand = target)
    # Both matched differences are 5, with no control reuse.
    expect_equal(as.numeric(fit$est), 5)
    expect_equal(fit$se, 0)
  }
})

test_that("weighted exact-match SE agrees with the overlapping profiles", {
  data(lalonde)
  x <- with(lalonde, cbind(black, age, educ))
  tr <- lalonde$treat
  key <- interaction(x[, 1], x[, 2], x[, 3])
  overlap <- key %in% intersect(key[tr == 1], key[tr == 0])
  w <- seq_along(tr) %% 3 + 1
  for (target in c("ATT", "ATC", "ATE")) {
    fit <- function(i) Match(lalonde$re78[i], tr[i], x[i, ], weights = w[i],
                             exact = TRUE, estimand = target)
    expect_equal(fit(seq_along(tr))$se, fit(overlap)$se)
  }
})

test_that("ATE reuse does not imply a focal match", {
  # At x = 0 only the control can find two matches. At x = 2 all four can.
  fit <- Match(c(5, 9, 0, 5, 5, 0, 0), c(1, 1, 0, 1, 1, 0, 0),
               c(0, 0, 0, 2, 2, 2, 2), M = 2, exact = TRUE, estimand = "ATE")
  # Focal effects are 7, 5, 5, 5, 5. The ten equally weighted pair
  # differences are one 9 and nine 5s. Only the last four rows contribute
  # both as focal rows and as two half-weight matches.
  dispersion <- sum((c(7, 5, 5, 5, 5) - 5.4)^2)
  sigma2 <- mean((c(9, rep(5, 9)) - 5.4)^2) / 2
  expect_equal(fit$se, sqrt(dispersion + 4 * (1 + 2 - .5) * sigma2) / 5)
})
