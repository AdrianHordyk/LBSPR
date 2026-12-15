test_that("frequency data can be read from file, data frame and matrix (#14, #15)", {
  p <- make_pars()
  from_file <- read_lengths(p, "LFreq_MultiYrHead.csv", header = TRUE)
  df <- read.csv(data_file("LFreq_MultiYrHead.csv"))
  from_df <- new("LB_lengths", LB_pars = p, file = df, dataType = "freq",
                 header = TRUE, verbose = FALSE)
  from_mat <- new("LB_lengths", LB_pars = p, file = as.matrix(df),
                  dataType = "freq", header = TRUE, verbose = FALSE)
  expect_equal(from_df@LData, from_file@LData, ignore_attr = TRUE)
  expect_equal(from_mat@LData, from_file@LData, ignore_attr = TRUE)
  expect_equal(from_df@LMids, from_file@LMids)
  expect_equal(from_df@NYears, from_file@NYears)
})

test_that("semicolon CSV files read with sep and dec, and give a clear error otherwise", {
  p <- make_pars()
  df <- read.csv(data_file("LFreq_SingYr.csv"), header = FALSE)
  df[, 1] <- df[, 1] + 0.5
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  write.table(df, tmp, sep = ";", dec = ",", row.names = FALSE, col.names = FALSE)
  ok <- new("LB_lengths", LB_pars = p, file = tmp, dataType = "freq",
            verbose = FALSE, sep = ";", dec = ",")
  expect_equal(ok@LMids, df[, 1])
  expect_error(new("LB_lengths", LB_pars = p, file = tmp, dataType = "freq",
                   verbose = FALSE), "sep=")
})

test_that("reading data, fitting and plotting leave the warn option unchanged", {
  old <- options(warn = 1)
  on.exit(options(old))
  p <- make_pars()
  len <- read_lengths(p, "LFreq_SingYr.csv")
  fit <- LBSPRfit(p, len, verbose = FALSE)
  grDevices::pdf(NULL)
  print(plotSize(fit))
  plotEsts(fit)
  grDevices::dev.off()
  expect_equal(getOption("warn"), 1)
})
