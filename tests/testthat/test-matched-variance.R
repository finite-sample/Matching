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
