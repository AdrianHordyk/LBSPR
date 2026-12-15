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

test_that("known parameters are recovered for different length bins", {
  # catch below the smallest bin must be negligible: LBSPRfit() assumes that no
  # fish were observed in the length classes below the data
  bins <- list(c(5, 0, 130), c(5, 12, 132), c(1, 0, 130), c(5, 0, 100))
  for (mod in c("GTG", "absel")) {
    for (b in bins) {
      con <- list(modtype = mod)
      p <- make_pars(SL50 = 50, SL95 = 60, FM = 1.5,
                     BinWidth = b[1], BinMin = b[2], BinMax = b[3])
      sim <- LBSPRsim(p, Control = con, verbose = FALSE)
      len <- new("LB_lengths", verbose = FALSE)
      len@LMids <- sim@LMids
      len@LData <- sim@pLCatch * 5000
      len@Years <- 1
      len@NYears <- 1
      fit <- LBSPRfit(make_pars(), len, Control = con, verbose = FALSE)
      lab <- paste(mod, paste(b, collapse = " "))
      expect_equal(c(fit@SL50, fit@SL95, fit@FM), c(50, 60, 1.5),
                   tolerance = 5e-4, info = lab)
      expect_equal(fit@SPR, sim@SPR, tolerance = 2e-3, info = lab)
    }
  }
})

test_that("pen is used by both models", {
  p <- make_pars()
  len <- read_lengths(p, "LFreq_SingYr.csv")
  # data with only large fish, so that the penalty on SL50 has an effect
  len@LData[len@LMids < 85, ] <- 0
  for (mod in c("GTG", "absel")) {
    nll <- sapply(c(TRUE, FALSE), function(pen)
      suppressWarnings(LBSPRfit(p, len, Control = list(modtype = mod),
                                pen = pen, verbose = FALSE))@NLL)
    expect_false(isTRUE(all.equal(nll[1], nll[2])), info = mod)
  }
})
