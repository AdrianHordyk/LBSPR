for (mod in c("GTG", "absel")) {
  test_that(paste("curves match the reported values for", mod), {
    p <- make_pars(SL50 = 50, SL95 = 60, FM = 1)
    sim <- LBSPRsim(p, Control = list(modtype = mod, maxsd = 3), verbose = FALSE)
    cc <- calcCurves(sim)
    expect_equal(cc$SPR[which.min(abs(cc$FM - 1))], sim@SPR)
  })

  test_that(paste("fitted and simulated curves are the same for", mod), {
    p <- make_pars(BinWidth = numeric())
    len <- read_lengths(p, "LFreq_SingYr.csv")
    con <- list(modtype = mod)
    fit <- LBSPRfit(p, len, Control = con, verbose = FALSE)
    by <- diff(len@LMids[1:2])
    expect_equal(fit@BinWidth, by)
    expect_equal(fit@BinMin, min(len@LMids) - by / 2)
    expect_equal(fit@BinMax, max(len@LMids) + by / 2)

    p2 <- make_pars(SL50 = fit@SL50, SL95 = fit@SL95, FM = fit@FM,
                    BinMin = fit@BinMin, BinMax = fit@BinMax, BinWidth = by)
    sim <- LBSPRsim(p2, Control = con, verbose = FALSE)
    expect_equal(calcCurves(fit), calcCurves(sim))
    # estimates are rounded to 2 decimal places in the fitted object
    expect_equal(sim@SPR, fit@SPR, tolerance = 0.01)
  })
}

test_that("curves work for LB_pars and objects without a Control slot", {
  p <- make_pars(SL50 = 50, SL95 = 60, FM = 1)
  sim <- LBSPRsim(p, verbose = FALSE)
  expected <- calcCurves(sim)
  expect_equal(calcCurves(p), expected)
  attr(sim, "Control") <- NULL # as saved by earlier versions
  expect_false(methods::.hasSlot(sim, "Control"))
  expect_equal(calcCurves(sim), expected)
})

test_that("curves use the last year of a multi-year fit", {
  p <- make_pars()
  fit <- LBSPRfit(p, read_lengths(p), verbose = FALSE)
  last <- fit
  n <- length(fit@SL50)
  last@SL50 <- fit@SL50[n]
  last@SL95 <- fit@SL95[n]
  expect_message(cc <- calcCurves(fit), "last")
  expect_equal(cc, calcCurves(last))
})
