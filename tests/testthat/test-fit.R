test_that("bundled datasets fit without problems", {
  p <- make_pars()
  for (f in c("LFreq_SingYr.csv", "LFreq_MultiYr.csv")) {
    fit <- LBSPRfit(p, read_lengths(p, f), verbose = FALSE)
    expect_true(all(fit@fitLog == 0), info = f)
    expect_true(all(fit@SPR > 0 & fit@SPR < 1), info = f)
    expect_false(anyNA(fit@Vars), info = f)
  }
  raw <- read_lengths(p, "LRaw_MultiYr.csv", dataType = "raw")
  fit <- LBSPRfit(p, raw, verbose = FALSE)
  expect_true(all(fit@fitLog == 0))
})

test_that("absel model fits", {
  p <- make_pars()
  fit <- LBSPRfit(p, read_lengths(p, "LFreq_SingYr.csv"),
                  Control = list(modtype = "absel"), verbose = FALSE)
  expect_true(all(fit@SPR > 0 & fit@SPR < 1))
  expect_false(anyNA(fit@Vars))
})

test_that("estimates do not change when the counts are rescaled", {
  p <- make_pars()
  len <- read_lengths(p, "LFreq_SingYr.csv")
  fit1 <- LBSPRfit(p, len, verbose = FALSE)
  len@LData <- len@LData * 10
  fit2 <- LBSPRfit(p, len, verbose = FALSE)
  expect_equal(fit1@Ests, fit2@Ests, tolerance = 0.01)
})

test_that("BFGS and Nelder-Mead give the same estimates (#20)", {
  p <- make_pars()
  len <- read_lengths(p, "LFreq_SingYr.csv")
  f1 <- LBSPRfit(p, len, Control = list(method = "BFGS"), verbose = FALSE)
  f2 <- LBSPRfit(p, len, Control = list(method = "Nelder-Mead"), verbose = FALSE)
  expect_equal(f1@SPR, f2@SPR, tolerance = 0.02)
})
