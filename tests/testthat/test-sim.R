test_that("simulated SPR does not depend on bin width (#21)", {
  spr <- sapply(c(1, 5, 10), function(bw) {
    p <- make_pars(BinWidth = bw, SL50 = 60, SL95 = 65, FM = 1)
    LBSPRsim(p, verbose = FALSE)@SPR
  })
  expect_lt(diff(range(spr)), 0.01)
})

test_that("simulated SPR with a legal length does not depend on bin width", {
  spr <- sapply(c(1, 5, 10), function(bw) {
    p <- make_pars(BinWidth = bw, SL50 = 40, SL95 = 45, FM = 1, MLL = 60,
                   sdLegal = 1, fDisc = 0.5)
    LBSPRsim(p, verbose = FALSE)@SPR
  })
  expect_lt(diff(range(spr)), 0.01)
})

test_that("absel model simulates and returns selectivity", {
  p <- make_pars(SL50 = 50, SL95 = 55, SPR = 0.4)
  sim <- LBSPRsim(p, Control = list(modtype = "absel"), verbose = FALSE)
  expect_true(is.finite(sim@FM))
  expect_gt(nrow(sim@Select), 0)
  expect_equal(sim@SPR, 0.4, tolerance = 0.01)
})

test_that("YPR is zero at F = 0 and increases at low F/M", {
  for (mod in c("GTG", "absel")) {
    ypr <- sapply(c(0, 0.25, 0.5, 1), function(f) {
      p <- make_pars(SL50 = 50, SL95 = 55, FM = f)
      LBSPRsim(p, Control = list(modtype = mod), verbose = FALSE)@YPR
    })
    expect_equal(ypr[1], 0)
    expect_true(all(diff(ypr) > 0), info = mod)
  }
})

test_that("discarding below a legal length lowers YPR", {
  p <- make_pars(SL50 = 50, SL95 = 55, FM = 1)
  y1 <- LBSPRsim(p, verbose = FALSE)@YPR
  p@MLL <- 60; p@sdLegal <- 1; p@fDisc <- 1
  y2 <- LBSPRsim(p, verbose = FALSE)@YPR
  expect_lt(y2, y1)
})
