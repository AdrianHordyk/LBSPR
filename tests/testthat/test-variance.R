test_that("delta method SPR variance matches Monte Carlo draws", {
  p <- make_pars()
  MLEs <- c(log(50 / 100), log(10 / 100), log(1))
  sds <- c(0.03, 0.08, 0.1)
  cor <- matrix(c(1, 0.3, 0.5, 0.3, 1, 0.2, 0.5, 0.2, 1), 3)
  varcov <- cor * outer(sds, sds)

  sd_delta <- sqrt(LBSPR:::varSPR(MLEs, varcov, p))

  set.seed(101)
  draws <- matrix(rnorm(2000 * 3), ncol = 3) %*% chol(varcov)
  draws <- sweep(draws, 2, MLEs, "+")
  spr <- apply(draws, 1, function(d)
    LBSPR:::dSPR(d[1], p, MLEs = d, var = "lSL50"))
  expect_equal(sd_delta, sd(spr), tolerance = 0.05)
})

test_that("confidence intervals stay inside valid bounds", {
  ests <- cbind(SL50 = c(50, 52), SL95 = c(60, 63), FM = c(0.2, 3),
                SPR = c(0.05, 0.95))
  vars <- cbind(c(4, 4), c(9, 9), c(0.1, 4), c(0.01, 0.01))
  ci <- LBSPR:::calcCIs(ests, vars)
  expect_true(all(ci$lower[, "FM"] > 0))
  expect_true(all(ci$lower[, "SPR"] >= 0 & ci$upper[, "SPR"] <= 1))
  expect_true(all(ci$lower <= ests & ci$upper >= ests))
})
