library(data.table)

ce_run <- function(method = "ITT", ...) {
  suppressWarnings(SEQuential(copy(SEQdata.LTFU), "ID", "time", "eligible", "tx_init", "outcome",
                              list("N", "L", "P"), list("sex"), method = method, verbose = FALSE,
                              options = SEQopts(compevent = "LTFU", weighted = method != "ITT", ...)))
}

test_that("The competing event model is fit on the outcome model's rows and matches pySEQTarget", {
  skip_on_cran()
  model <- ce_run(km.curves = TRUE)
  # pySEQTarget 6a9928e, the same analysis: model.outcome_model[0]["compevent"].params
  expected <- c(`(Intercept)` = -9.009629, tx_init_bas1 = -0.176885, followup = 0.003366,
                followup_sq = 0.000087, trial = 0.077813, trial_sq = -0.000642, sex = -0.221532,
                N_bas = -0.001023, L_bas = 0.075146, P_bas = 0.334465, `tx_init_bas1:followup` = 0.005414)
  expect_equal(coef(compevent(model)[[1]]), expected, tolerance = 1e-4)
  # Cumulative incidence at follow-up 60. pySEQTarget 6a9928e gives 0.021072 and
  # 0.023279, as it does not yet lag the event-free survival
  inc <- km_data(model)[followup == 60 & variable %like% "^inc_"]
  expect_equal(inc$value, c(0.021180, 0.023400), tolerance = 1e-4)
})

test_that("The weighted competing event cumulative incidence", {
  skip_on_cran()
  model <- ce_run("censoring", km.curves = TRUE)
  # pySEQTarget 6a9928e, without the lag: 0.003490 and 0.008983
  inc <- km_data(model)[followup == 60 & variable %like% "^inc_"]
  expect_equal(inc$value, c(0.003512, 0.009026), tolerance = 1e-3)
})

test_that("With no competing events the cumulative incidence equals the risk", {
  skip_on_cran()
  data <- copy(SEQdata)[, ce_zero := 0L]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                       options = SEQopts(km.curves = TRUE, compevent = "ce_zero")))
  km <- km_data(model)
  for (arm in c("0", "1")) {
    inc <- km[variable == paste0("inc_", arm)][order(followup)]$value
    risk <- km[variable == paste0("risk_", arm)][order(followup)]$value
    expect_false(anyNA(inc))
    expect_equal(inc, risk, tolerance = 1e-10)
  }
})

test_that("The competing event models are kept for hazard ratios and every bootstrap", {
  skip_on_cran()
  model <- ce_run(hazard = TRUE, bootstrap = TRUE, bootstrap.nboot = 2, seed = 1)
  hr <- hazard_ratio(model)
  expect_identical(dimnames(hr), list(c("Fine-Gray", "Cause-specific"), c("Hazard ratio", "LCI", "UCI")))
  expect_true(all(is.finite(hr)))
  ce <- compevent(model)
  expect_length(ce, 3)
  expect_true(all(vapply(ce, function(m) is.finite(coef(m)[["followup"]]), logical(1))))
})

test_that("The multinomial competing event model matches a hand calculation from glm()", {
  skip_on_cran()
  model <- ce_run(km.curves = TRUE, compevent.model = "multinomial", data.return = TRUE)
  DT <- copy(model@DT)[!is.na(outcome)]
  f <- outcome ~ tx_init_bas + followup + followup_sq + trial + trial_sq + sex + N_bas + L_bas + P_bas + tx_init_bas:followup
  # Baseline-category logits: each event against neither event
  g_y <- glm(f, quasibinomial(), DT[LTFU == 0])
  g_d <- glm(update(f, LTFU ~ .), quasibinomial(), DT[!(outcome == 1 & LTFU == 0)])
  expect_equal(coef(model@outcome.model[[1]][[1]]), coef(g_y), tolerance = 1e-8)
  expect_equal(coef(compevent(model)[[1]]), coef(g_d), tolerance = 1e-8)
  base <- DT[followup == 0]
  cif <- vapply(c("0", "1"), function(a) {
    nd <- base[rep(seq_len(.N), each = 60)][, followup := rep(0:59, nrow(base))
                                           ][, followup_sq := followup^2
                                             ][, tx_init_bas := factor(a, levels(DT$tx_init_bas))]
    e_y <- exp(predict(g_y, nd)); e_d <- exp(predict(g_d, nd))
    h_y <- matrix(e_y / (1 + e_y + e_d), 60); h_d <- matrix(e_d / (1 + e_y + e_d), 60)
    free <- rbind(1, apply(1 - h_y - h_d, 2, cumprod)[-60, , drop = FALSE])
    mean(colSums(h_y * free))
  }, numeric(1))
  inc <- km_data(model)[followup == 60 & variable %like% "^inc_"][order(variable)]$value
  expect_equal(inc, unname(cif), tolerance = 1e-8)
})

test_that("With no competing events the multinomial cumulative incidence equals the risk", {
  skip_on_cran()
  data <- copy(SEQdata)[, ce_zero := 0L]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                       options = SEQopts(km.curves = TRUE, compevent = "ce_zero",
                                                         compevent.model = "multinomial")))
  km <- km_data(model)
  for (arm in c("0", "1")) {
    inc <- km[variable == paste0("inc_", arm)][order(followup)]$value
    risk <- km[variable == paste0("risk_", arm)][order(followup)]$value
    expect_equal(inc, risk, tolerance = 1e-6)
  }
})

test_that("The multinomial competing event model runs weighted, with hazard ratios and bootstraps", {
  skip_on_cran()
  model <- ce_run("censoring", km.curves = TRUE, compevent.model = "multinomial", bootstrap = TRUE, bootstrap.nboot = 2, seed = 1)
  inc <- km_data(model)[followup == 60 & variable %like% "^inc_"]
  expect_true(all(is.finite(inc$value)) && all(inc$value > 0 & inc$value < 1))
  hr <- ce_run(hazard = TRUE, compevent.model = "multinomial", bootstrap = TRUE, bootstrap.nboot = 2, seed = 1)
  expect_true(all(is.finite(hr@hazard[[1]])))
  expect_length(compevent(hr), 3)
})

test_that("compevent.model is validated", {
  expect_error(SEQopts(compevent.model = "poisson"))
  suppressWarnings(expect_warning(SEQuential(copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                             list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                             options = SEQopts(compevent.model = "multinomial")),
                                  "'compevent.model' has no effect"))
})

test_that("With no competing events the Fine-Gray and cause-specific hazard ratios agree", {
  skip_on_cran()
  data <- copy(SEQdata)[, ce_zero := 0L]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                       options = SEQopts(hazard = TRUE, compevent = "ce_zero", seed = 1)))
  hr <- hazard_ratio(model)
  expect_equal(hr["Fine-Gray", "Hazard ratio"], hr["Cause-specific", "Hazard ratio"], tolerance = 1e-6)
})
