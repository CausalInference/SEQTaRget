library(data.table)

ef_run <- function(...) {
  suppressWarnings(SEQuential(copy(SEQdata)[, one := 1L], "ID", "time", "eligible", "tx_init", "outcome",
                              list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                              options = SEQopts(km.curves = TRUE, seed = 1, data.return = TRUE, ...)))
}

test_that("excused.followup excuses switches from that follow-up on, and later switches too", {
  skip_on_cran()
  DT <- ef_run(excused.followup = c(NA, 6))@DT
  treated <- DT[tx_init_bas == "1"]
  # Stopping before follow-up 6 is still censored, from 6 on it is not
  expect_gt(treated[censored == 1, .N], 0)
  expect_equal(treated[censored == 1 & followup >= 6, .N], 0L)
  # Trials continue after a stop at follow-up 6 or later
  expect_gt(treated[tx_init == 0 & followup >= 6, .N], 0)
  # NA leaves the other arm's switches censored as before
  expect_equal(DT[tx_init_bas == "0", sum(censored)],
               ef_run()@DT[tx_init_bas == "0", sum(censored)])
})

test_that("excused.followup = 0 matches an excuse column that is always 1", {
  skip_on_cran()
  a <- ef_run(excused.followup = c(NA, 0), weighted = TRUE, weight.preexpansion = FALSE)
  b <- ef_run(excused.cols = c(NA, "one"), weighted = TRUE, weight.preexpansion = FALSE)
  expect_equal(coef(a@outcome.model[[1]][[1]]), coef(b@outcome.model[[1]][[1]]))
  expect_equal(km_data(a), km_data(b))
})

test_that("excused.followup combines with excused.cols", {
  skip_on_cran()
  both <- ef_run(excused.cols = c(NA, "excusedOne"), excused.followup = c(NA, 6))@DT
  col_only <- ef_run(excused.cols = c(NA, "excusedOne"))@DT
  fup_only <- ef_run(excused.followup = c(NA, 6))@DT
  n_cens <- function(DT) DT[tx_init_bas == "1", sum(censored)]
  expect_lte(n_cens(both), min(n_cens(col_only), n_cens(fup_only)))
})

test_that("excused.followup runs weighted with bootstraps and hazard ratios", {
  skip_on_cran()
  m <- ef_run(excused.followup = c(NA, 6), weighted = TRUE, weight.preexpansion = FALSE,
              bootstrap = TRUE, bootstrap.nboot = 2)
  expect_true(all(is.finite(km_data(m)$value)))
  h <- suppressWarnings(SEQuential(copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                   list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                   options = SEQopts(hazard = TRUE, excused.followup = c(NA, 6), weighted = TRUE,
                                                     weight.preexpansion = FALSE, seed = 1)))
  expect_true(is.finite(hazard_ratio(h)[["Hazard ratio"]]))
})

test_that("excused.followup is validated", {
  expect_error(SEQopts(excused.followup = c(NA, -1)), "excused.followup")
  expect_error(SEQopts(excused.followup = c("a", "b")), "excused.followup")
  run <- function(method, ...) SEQuential(copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                          list("N", "L", "P"), list("sex"), method = method, verbose = FALSE,
                                          options = SEQopts(excused.followup = c(NA, 6), ...))
  expect_error(run("censoring", weighted = TRUE), "weight.preexpansion = FALSE")
  expect_error(run("ITT"), "method = \"censoring\"")
})
