samples <- function(g) g$data$PLength[g$data$PopType == "Sample"]
target <- function(g) g$data$PLength[g$data$PopType == "pLCatch"]
targ_pars <- function(...) make_pars(SPR = 0.4, SL50 = 50, SL95 = 60, ...)

test_that("plotTarg uses the selected years", {
  p <- targ_pars()
  len <- read_lengths(p, "LFreq_MultiYrHead.csv", header = TRUE)
  g <- plotTarg(p, len, yr = 3)
  expect_equal(samples(g), unname(len@LData[, 3]))
  expect_equal(levels(g$data$Year), as.character(len@Years[3]))
  g <- plotTarg(p, len, yr = c(2, 4))
  expect_equal(samples(g), c(unname(len@LData[, 2]), unname(len@LData[, 4])))
  expect_equal(levels(g$data$Year), as.character(len@Years[c(2, 4)]))
  expect_error(plotTarg(p, len, yr = 100), "yr must be")
})

test_that("plotTarg matches selectivity to years", {
  p <- targ_pars()
  len <- read_lengths(p, "LFreq_MultiYrHead.csv", header = TRUE)
  g1 <- plotTarg(make_pars(SPR = 0.4, SL50 = 53, SL95 = 63), len, yr = 3)
  n <- len@NYears
  all_yrs <- make_pars(SPR = 0.4, SL50 = 50 + seq_len(n), SL95 = 60 + seq_len(n))
  expect_equal(target(plotTarg(all_yrs, len, yr = 3)), target(g1))
  bad <- make_pars(SPR = 0.4, SL50 = c(50, 51), SL95 = c(60, 61))
  expect_error(plotTarg(bad, len, yr = 3), "SL50 must have length 1")
})

test_that("plotTarg uses the model in Control", {
  p <- targ_pars()
  len <- read_lengths(p, "LFreq_SingYr.csv")
  gtg <- target(plotTarg(p, len))
  absel <- target(plotTarg(p, len, Control = list(modtype = "absel")))
  expect_false(isTRUE(all.equal(gtg, absel)))
  # options stored in an LB_obj are used by default
  obj <- LBSPRsim(p, Control = list(modtype = "absel"), verbose = FALSE)
  obj@SPR <- 0.4
  expect_equal(target(suppressMessages(plotTarg(obj, len))), absel)
})
