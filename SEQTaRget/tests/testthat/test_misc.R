library(data.table)

test_that("Expanded dataset contains no trials beyond the last eligible row per subject", {
  # max(trial) in the expanded data must equal the 0-based index of the last
  # eligible row across all subjects — trailing ineligible rows must not become trials.
  model <- suppressWarnings(SEQuential(copy(SEQdata),
    "ID", "time", "eligible", "tx_init", "outcome",
    list("N", "L", "P"), list("sex"), method = "ITT",
    options = SEQopts(data.return = TRUE)
  ))
  last_elig_idx <- SEQdata[, .(last_elig = max(which(eligible == 1L)) - 1L), by = ID]
  expect_equal(max(model@DT$trial), max(last_elig_idx$last_elig))
})

test_that("Expansion truncates trials at first outcome event - subject with early outcome not carried forward", {
  # Subject 1 has outcome=1 at time=0 (the only eligible period), then continues in the
  # dataset at times 1-3 with outcome=0. Without truncation they would appear in the
  # expanded data for all four periods with the later outcome=0 rows overwriting the event.
  # Subject 2 has no outcome and serves as a control.
  dt <- data.table::data.table(
    ID        = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
    time      = c(0L, 1L, 2L, 3L, 0L, 1L, 2L, 3L),
    eligible  = c(1L, 0L, 0L, 0L, 1L, 1L, 1L, 1L),
    treatment = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L),
    outcome   = c(1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
    N         = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L),
    sex       = c(0L, 0L, 0L, 0L, 1L, 1L, 1L, 1L)
  )
  model <- SEQuential(dt, "ID", "time", "eligible", "treatment", "outcome",
                      list("N"), list("sex"),
                      method = "ITT",
                      options = SEQopts(data.return = TRUE),
                      verbose = FALSE)
  # Subject 1's only trial (trial=0) should contain exactly one row (followup=0, outcome=1)
  s1_trial0 <- model@DT[ID == 1L & trial == 0L]
  expect_equal(nrow(s1_trial0), 1L)
  expect_equal(s1_trial0$outcome, 1L)
})

test_that("Expansion truncates trials at first outcome event - subject with early outcome not carried forward - test 2", {
  # Subject 1 has outcome=1 at time=0 (the only eligible period), then continues in the
  # dataset at times 1-3 with outcome=1. Without truncation they would appear in the
  # expanded data for all four periods with the later outcome=1 rows overwriting the event.
  # Subject 2 has no outcome and serves as a control.
  dt <- data.table::data.table(
    ID        = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L),
    time      = c(0L, 1L, 2L, 3L, 0L, 1L, 2L, 3L),
    eligible  = c(1L, 0L, 0L, 0L, 1L, 1L, 1L, 1L),
    treatment = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L),
    outcome   = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L),
    N         = c(1L, 1L, 1L, 1L, 0L, 0L, 0L, 0L),
    sex       = c(0L, 0L, 0L, 0L, 1L, 1L, 1L, 1L)
  )
  model <- SEQuential(dt, "ID", "time", "eligible", "treatment", "outcome",
                      list("N"), list("sex"),
                      method = "ITT",
                      options = SEQopts(data.return = TRUE),
                      verbose = FALSE)
  # Subject 1's only trial (trial=0) should contain exactly one row (followup=0, outcome=1)
  s1_trial0 <- model@DT[ID == 1L & trial == 0L]
  expect_equal(nrow(s1_trial0), 1L)
  expect_equal(s1_trial0$outcome, 1L)
})

test_that("Pre-Expansion Excused Censoring - No excusedOne given", {
  data <- copy(SEQdata)
  model <- SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
    list("N", "L", "P"), list("sex"),
    method = "censoring",
    options = SEQopts(
      weighted = TRUE, excused = TRUE,
      excused.cols = c("excusedZero")))
  expect_s4_class(model, "SEQoutput")
})

test_that("Pre-Expansion Excused Censoring - No excusedZero given", {
  data <- copy(SEQdata)
  model <- SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
    list("N", "L", "P"), list("sex"),
    method = "censoring",
    options = SEQopts(
      weighted = TRUE, excused = TRUE,
      excused.cols = c(NA, "excusedOne")))
  expect_s4_class(model, "SEQoutput")
})

test_that("Unweighted Censoring and Dose-Reponse", {
  data <- copy(SEQdata)
  model <- SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
             method = "censoring",
             options = SEQopts(weighted = FALSE))
  expect_s4_class(model, "SEQoutput")
})

test_that("ITT - Followup Class", {
  data <- copy(SEQdata)[time <= 5, ]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                      method = "ITT",
                      options = SEQopts(followup.class = TRUE, followup.include = FALSE)))
  expect_s4_class(model, "SEQoutput")
})

test_that("followup.class + km.curves produces survival curves without predict mismatch", {
  data <- copy(SEQdata)[time <= 5, ]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                      method = "ITT",
                      options = SEQopts(followup.class = TRUE, followup.include = FALSE, km.curves = TRUE)))
  expect_s4_class(model, "SEQoutput")
  expect_true(nrow(model@survival.data[[1]]) > 0)
})

test_that("followup.class + km.curves + compevent produces survival curves without predict mismatch", {
  set.seed(42)
  data <- copy(SEQdata)[time <= 5, ]
  data[, compevent := as.integer(runif(.N) < 0.05)]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                      method = "ITT",
                      options = SEQopts(followup.class = TRUE, followup.include = FALSE,
                                        km.curves = TRUE, compevent = "compevent")))
  expect_s4_class(model, "SEQoutput")
  expect_true(nrow(model@survival.data[[1]]) > 0)
})

test_that("ITT - Followup Spline", {
  data <- copy(SEQdata)
  model <- SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                      method = "ITT",
                      options = SEQopts(followup.spline = TRUE, followup.include = FALSE))
  expect_s4_class(model, "SEQoutput")
})

test_that("Error 107 - followup.include = FALSE failing to create covariates", {
  data <- copy(SEQdata)
  model <- SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                      method = "ITT",
                      options = SEQopts(followup.include = FALSE))
  expect_s4_class(model, "SEQoutput")
})

test_that("expand.only = TRUE returns expanded data.table and matches data.return DT", {
  # When expand.only = TRUE, SEQuential should short-circuit after expansion and
  # return the expanded data.table directly. The contents should match the DT slot
  # from a full run with data.return = TRUE.
  data <- copy(SEQdata)
  expanded <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                                          list("N", "L", "P"), list("sex"),
                                          method = "ITT",
                                          options = SEQopts(expand.only = TRUE),
                                          verbose = FALSE))
  expect_s3_class(expanded, "data.table")
  expect_true(nrow(expanded) > 0L)
  expect_true(all(c("ID", "trial", "period", "followup", "outcome") %in% names(expanded)))

  full <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                                      list("N", "L", "P"), list("sex"),
                                      method = "ITT",
                                      options = SEQopts(data.return = TRUE),
                                      verbose = FALSE))
  setkeyv(expanded, c("ID", "trial", "followup"))
  ref <- copy(full@DT)
  setkeyv(ref, c("ID", "trial", "followup"))
  expect_equal(nrow(expanded), nrow(ref))
  expect_equal(expanded$ID, ref$ID)
  expect_equal(expanded$trial, ref$trial)
  expect_equal(expanded$followup, ref$followup)
  expect_equal(expanded$outcome, ref$outcome)
})

test_that("info follow-up tables count intervals and unique subjects per treatment arm", {
  data <- copy(SEQdata)
  model <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"),
                                       method = "censoring",
                                       options = SEQopts(weighted = FALSE, data.return = TRUE),
                                       verbose = FALSE))
  fnn <- model@info$followup.nonunique
  fu <- model@info$followup.unique
  expect_type(fnn, "list")
  expect_length(fnn, 1L)
  nn <- fnn[[1]]; un <- fu[[1]]
  expect_true(all(c("tx_init_bas", "n") %in% names(nn)))
  expect_true(all(c("tx_init_bas", "n") %in% names(un)))
  expect_setequal(as.character(nn$tx_init_bas), c("0", "1"))

  # Non-unique: per-arm interval count == non-NA outcome rows in the analysis DT
  expected_nn <- model@DT[!is.na(outcome), .N, by = tx_init_bas]
  setkey(expected_nn, tx_init_bas); setkeyv(nn, "tx_init_bas")
  expect_equal(nn$n, expected_nn$N)
  expect_equal(sum(nn$n), model@DT[!is.na(outcome), .N])

  # Unique: per-arm distinct subject count
  expected_un <- model@DT[!is.na(outcome), uniqueN(ID), by = tx_init_bas]
  setkey(expected_un, tx_init_bas); setkeyv(un, "tx_init_bas")
  expect_equal(un$n, expected_un$V1)

  # Unique counts cannot exceed interval counts within an arm
  expect_true(all(un$n <= nn$n))
})

test_that("info follow-up tables are reported per subgroup", {
  data <- copy(SEQdata)
  model <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"),
                                       method = "ITT",
                                       options = SEQopts(subgroup = "sex"),
                                       verbose = FALSE))
  expect_named(model@info$followup.unique, c("sex_0", "sex_1"))
  expect_named(model@info$followup.nonunique, c("sex_0", "sex_1"))
  for (tbl in model@info$followup.nonunique) expect_true(all(c("tx_init_bas", "n") %in% names(tbl)))
})

test_that("info compevent tables count intervals and unique subjects per treatment arm", {
  set.seed(42)
  data <- copy(SEQdata)
  data[, compevent := as.integer(runif(.N) < 0.05)]
  model <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"),
                                       method = "ITT",
                                       options = SEQopts(compevent = "compevent", data.return = TRUE),
                                       verbose = FALSE))
  cnn <- model@info$compevent.nonunique
  cun <- model@info$compevent.unique
  expect_type(cnn, "list")
  expect_length(cnn, 1L)
  nn <- cnn[[1]]; un <- cun[[1]]
  expect_true(all(c("tx_init_bas", "compevent", "n") %in% names(nn)))
  expect_true(all(c("tx_init_bas", "compevent", "n") %in% names(un)))
  expect_setequal(as.character(nn$tx_init_bas), c("0", "1"))

  # Non-unique: per-arm interval count == compevent == 1 rows in the analysis DT
  expected_nn <- model@DT[compevent == 1L, .N, by = tx_init_bas]
  setkey(expected_nn, tx_init_bas); setkeyv(nn, "tx_init_bas")
  expect_equal(nn$n, expected_nn$N)

  # Unique: per-arm distinct subject count with compevent == 1
  expected_un <- model@DT[compevent == 1L, uniqueN(ID), by = tx_init_bas]
  setkey(expected_un, tx_init_bas); setkeyv(un, "tx_init_bas")
  expect_equal(un$n, expected_un$V1)

  # Unique counts cannot exceed interval counts within an arm
  expect_true(all(un$n <= nn$n))

  # compevent tables are NA when compevent not specified
  model_no_ce <- suppressWarnings(SEQuential(copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                             list("N", "L", "P"), list("sex"),
                                             method = "ITT", options = SEQopts(), verbose = FALSE))
  expect_true(is.na(model_no_ce@info$compevent.unique))
  expect_true(is.na(model_no_ce@info$compevent.nonunique))
})

test_that("custom indicator.squared works with pre-expansion weight models", {
  # The pre-expansion weight data previously created the squared-time column with
  # a hardcoded "_sq" suffix while the default weight formulas reference
  # paste0(time, indicator.squared), so any custom indicator.squared errored
  # with "column not found".
  data <- copy(SEQdata)[time <= 5, ]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                      list("N", "L", "P"), list("sex"),
                      method = "censoring",
                      options = SEQopts(weighted = TRUE, weight.preexpansion = TRUE,
                                        indicator.squared = "_squared"),
                      verbose = FALSE))
  expect_s4_class(model, "SEQoutput")
})

test_that("custom indicator.squared works with dose-response", {
  # Dose-response previously mixed conventions: SEQexpand created dose_sq/trial_sq
  # hardcoded (and excluded only the literal "dose_sq" from expansion variables)
  # while the default covariates referenced paste0("dose", indicator.squared), so
  # any custom indicator.squared errored in SEQexpand with
  # "Some items of .SDcols are not column names: [dose]".
  data <- copy(SEQdata)[time <= 5, ]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                      list("N", "L", "P"), list("sex"),
                      method = "dose-response",
                      options = SEQopts(weighted = TRUE, indicator.squared = "_squared",
                                        data.return = TRUE),
                      verbose = FALSE))
  expect_s4_class(model, "SEQoutput")
  # Generated squared columns follow the indicator, with no stray hardcoded ones
  expect_true(all(c("dose", "dose_squared", "trial_squared") %in% names(model@DT)))
  expect_false(any(c("dose_sq", "trial_sq") %in% names(model@DT)))

  # km.curves additionally exercises the dose interaction terms and the
  # dose columns rebuilt on the survival prediction grid
  model_km <- suppressWarnings(SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome",
                      list("N", "L", "P"), list("sex"),
                      method = "dose-response",
                      options = SEQopts(weighted = TRUE, indicator.squared = "_squared",
                                        km.curves = TRUE),
                      verbose = FALSE))
  expect_s4_class(model_km, "SEQoutput")
  expect_true(nrow(model_km@survival.data[[1]]) > 0)
})

test_that("bootstrap ID relabeling is injective for large numeric IDs", {
  # Small non-negative integer IDs keep the fast arithmetic relabeling
  small <- 1:50
  f <- SEQTaRget:::bootstrap_id_relabeler(small, 40L)
  ids <- f(rep(small, each = 2), seq_len(100))
  expect_true(is.numeric(ids))
  expect_equal(anyDuplicated(ids), 0L)

  # 10-digit IDs overflow the 2^53 exact-integer range under the arithmetic
  # scheme: consecutive copy indices round to the same double, silently merging
  # distinct bootstrap copies of a subject. These must fall back to strings.
  big <- 9e9 + 1:50
  g <- SEQTaRget:::bootstrap_id_relabeler(big, 40L)
  ids_big <- g(rep(big[1], 100), seq_len(100))
  expect_equal(anyDuplicated(ids_big), 0L)

  # The old arithmetic scheme demonstrably collides at this magnitude
  id_mult <- max(big) + 1
  old_ids <- as.numeric(big[1]) * id_mult + seq_len(100)
  expect_gt(anyDuplicated(old_ids), 0L)

  # Negative and non-integer numeric IDs also use the collision-proof path
  h <- SEQTaRget:::bootstrap_id_relabeler(c(-5, 1, 10), 3L)
  expect_true(is.character(h(c(-5, -5), 1:2)))
  k <- SEQTaRget:::bootstrap_id_relabeler(c(0.5, 1.5), 2L)
  expect_true(is.character(k(c(0.5, 0.5), 1:2)))
})

test_that("character time-varying covariates get a stable factor encoding", {
  # A character categorical among the time-varying covariates must be coerced to a
  # factor (levels fixed from the full data) so bootstrap resamples cannot realise
  # different level sets and trigger "newdata does not match fitted model".
  set.seed(1)
  data <- copy(SEQdata)
  data[, grp := sample(c("a", "b", "c"), .N, replace = TRUE)]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P", "grp"), list("sex"),
                                       method = "ITT",
                                       options = SEQopts(data.return = TRUE, bootstrap = TRUE,
                                                         bootstrap.nboot = 3),
                                       verbose = FALSE))
  expect_s4_class(model, "SEQoutput")
  # The baseline counterpart used in the ITT model must be a factor in the expanded data
  expect_true("grp_bas" %in% names(model@DT))
  expect_s3_class(model@DT$grp_bas, "factor")
  # Numeric time-varying covariates must remain numeric (not turned into factors)
  expect_true(is.numeric(model@DT$N_bas))
})

test_that("Treatment weights do not depend on the order of treat.level", {
  skip_on_cran()
  fit <- function(treat.level) {
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                         options = SEQopts(treat.level = treat.level, weighted = TRUE,
                                                           weight.preexpansion = FALSE, data.return = TRUE)))
    SEQ_data(model)[followup > 0, .(numerator = mean(numerator), denominator = mean(denominator)),
                    keyby = .(tx_init_bas, stay = tx_init == tx_init_bas)]
  }
  a <- fit(c(0, 1))
  expect_equal(fit(c(1, 0)), a)
  expect_true(all(a[stay == TRUE, denominator] > 0.5))

  # Pre-expansion: a subject's first row has no previous treatment and used to be
  # fitted as if it followed treat.level[[1]], so the estimates moved with the order
  coefs <- function(treat.level) {
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                         options = SEQopts(treat.level = treat.level, weighted = TRUE,
                                                           weight.preexpansion = TRUE)))
    coef(model@outcome.model[[1]][[1]])
  }
  expect_equal(coefs(c(1, 0)), coefs(c(0, 1)))
})

test_that("Pre-expansion weight models leave out each subject's first row", {
  skip_on_cran()
  model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                       options = SEQopts(weighted = TRUE, weight.preexpansion = TRUE)))
  fitted <- model@weight.statistics[[1]][[1]]$coef.denominator[[1]]

  # The same model fitted by hand on rows that do have a previous treatment
  data <- data.table::copy(SEQdata)[order(ID, time)][, lag := shift(tx_init), by = "ID"][, time_sq := time^2]
  by_hand <- glm(tx_init ~ sex + N + L + P + time + time_sq, family = binomial(), data = data[!is.na(lag) & lag == 0])
  expect_equal(unname(coef(fitted)), unname(coef(by_hand)), tolerance = 1e-4)
})

test_that("Column names containing the baseline or squared indicator mid-name are expanded", {
  data <- data.table::copy(SEQdata)
  set.seed(1)
  data[, bmi_baseline := round(rnorm(1), 1), by = ID][, bmi_sqrt := sqrt(abs(N))]
  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P", "bmi_sqrt"), list("sex", "bmi_baseline"),
                                       method = "censoring", verbose = FALSE, options = SEQopts(weighted = TRUE)))
  expect_true("bmi_baseline" %in% names(coef(model@outcome.model[[1]][[1]])))

  model <- suppressWarnings(SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P", "bmi_sqrt"), list("sex", "bmi_baseline"),
                                       method = "ITT", verbose = FALSE, options = SEQopts()))
  expect_true(all(c("bmi_baseline", "bmi_sqrt_bas") %in% names(coef(model@outcome.model[[1]][[1]]))))
})

test_that("verbose = FALSE prints nothing when creating survival curves", {
  for (subgroup in list(NA, "sex")) {
    expect_output(suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                              list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                              options = SEQopts(km.curves = TRUE, subgroup = subgroup))), NA)
  }
})

test_that("SEQuential does not convert or modify a data.frame supplied as data", {
  df <- as.data.frame(SEQdata)
  snapshot <- data.table::copy(df)
  suppressWarnings(SEQuential(df, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex"),
                              method = "ITT", verbose = FALSE, options = SEQopts()))
  expect_false(is.data.table(df))
  expect_identical(df, snapshot)
})

test_that("Post-expansion excused-censoring weights use the probability of remaining uncensored in every arm", {
  skip_on_cran()
  fit <- function(treat.level, excused.cols) {
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                         options = SEQopts(treat.level = treat.level, weighted = TRUE, excused = TRUE,
                                                           excused.cols = excused.cols, weight.preexpansion = FALSE,
                                                           data.return = TRUE)))
    SEQ_data(model)[followup > 0 & !is.na(outcome) & tx_init == tx_init_bas,
                    .(numerator = mean(numerator, na.rm = TRUE), denominator = mean(denominator, na.rm = TRUE),
                      max_weight = max(weight)), keyby = tx_init_bas]
  }
  a <- fit(c(0, 1), c("excusedZero", "excusedOne"))
  expect_true(all(a$numerator > 0.5 & a$denominator > 0.5))
  expect_true(all(a$max_weight < 10))
  expect_equal(fit(c(1, 0), c("excusedOne", "excusedZero")), a)
})

test_that("Each excused column excuses switches away from its own treatment level", {
  skip_on_cran()
  censored <- function(excused.cols) {
    opts <- if (all(is.na(excused.cols))) SEQopts(data.return = TRUE) else
      SEQopts(excused = TRUE, excused.cols = excused.cols, data.return = TRUE)
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                         options = opts))
    SEQ_data(model)[, .(censored = sum(censored)), keyby = tx_init_bas]$censored
  }
  none <- censored(c(NA, NA))
  # excusedZero excuses people on treatment 0 switching to 1, so only arm 0 loses censoring
  zero <- censored(c("excusedZero", NA))
  expect_lt(zero[1], none[1])
  expect_equal(zero[2], none[2])
  one <- censored(c(NA, "excusedOne"))
  expect_equal(one[1], none[1])
  expect_lt(one[2], none[2])
})

test_that("No switch after an excused switch is censored, even back to an arm with no excused column", {
  skip_on_cran()
  model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                       options = SEQopts(excused = TRUE, excused.cols = c(NA, "excusedOne"),
                                                         data.return = TRUE)))
  DT <- SEQ_data(model)[order(ID, trial, followup)]
  DT[, tx := as.integer(as.character(tx_init))]
  DT[, lag := shift(tx, fill = tx[1]), by = .(ID, trial)]
  # Stopping treatment while excusedOne = 1 is excused; count the excused stops so far
  DT[, excused_before := cumsum(lag == 1L & tx == 0L & excusedOne == 1), by = .(ID, trial)]
  # Some people restart treatment after an excused stop, and none of them is censored
  expect_gt(DT[excused_before > 0 & lag == 0L & tx == 1L, .N], 0L)
  expect_equal(DT[excused_before > 0, sum(censored)], 0)
})

test_that("Bootstrap results are matched to subgroups by name when a resample misses a subgroup", {
  skip_on_cran()
  data <- data.table::copy(SEQdata)
  ids <- sort(unique(data$ID))
  # Subgroup "b" has two subjects, so some resamples draw neither of them
  data[, grp := ifelse(ID %in% ids[1:2], "b", ifelse(ID %% 2 == 0, "a", "c"))]
  warnings <- character()
  model <- withCallingHandlers(
    SEQuential(data, "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), list("sex", "grp"),
               method = "ITT", verbose = FALSE,
               options = SEQopts(subgroup = "grp", bootstrap = TRUE, bootstrap.nboot = 10, seed = 1, km.curves = TRUE)),
    warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_true(any(grepl("bootstrap resamples contain no one from subgroup grp_b", warnings)))
  missing_b <- vapply(model@outcome.model$grp_b, is.null, logical(1))
  expect_true(any(missing_b))
  # The other subgroups have a model from every resample, including those that missed grp_b
  expect_false(any(vapply(model@outcome.model$grp_c, is.null, logical(1))))
  expect_true(all(c("95% LCI", "95% UCI") %in% names(risk_data(model)$grp_c)))
})

test_that("Subgroup risks and hazard ratios are standardized over the subgroup's own members", {
  skip_on_cran()
  run <- function(data, ..., fixed = list("sex")) suppressWarnings(
    SEQuential(copy(data), "ID", "time", "eligible", "tx_init", "outcome", list("N", "L", "P"), fixed,
               method = "ITT", options = SEQopts(seed = 1636, ...), verbose = FALSE))
  by_subgroup_km <- run(SEQdata, km.curves = TRUE, subgroup = "sex")
  by_subgroup_hr <- run(SEQdata, hazard = TRUE, subgroup = "sex")

  # Each subgroup must match an analysis of that subgroup's subjects alone
  for (s in 0:1) {
    label <- paste0("sex_", s)
    alone <- SEQdata[sex == s]
    expect_equal(by_subgroup_km@risk.data[[label]]$Risk,
                 run(alone, km.curves = TRUE, fixed = list())@risk.data[[1]]$Risk)
    expect_equal(unname(by_subgroup_hr@hazard[[label]][1]),
                 unname(run(alone, hazard = TRUE, fixed = list())@hazard[[1]][1]))
  }
})

test_that("Stored outcome and weight models keep no per-row vectors", {
  # fastglm stores n as a vector with one entry per row of the model's data;
  # every model kept per bootstrap iteration made memory grow with the expanded
  # data times bootstrap.nboot
  model <- suppressWarnings(SEQuential(copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
    list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
    options = SEQopts(weighted = TRUE, bootstrap = TRUE, bootstrap.nboot = 2)
  ))
  ws <- model@weight.statistics[[1]]
  stored <- c(model@outcome.model[[1]],
              unlist(lapply(ws, function(w) c(w$coef.numerator, w$coef.denominator)), recursive = FALSE))
  expect_length(stored, 3 * 5)
  longest <- max(vapply(stored, function(m) max(lengths(unclass(m))), numeric(1)))
  expect_lt(longest, 100)
})

test_that("rescale_boot() corrects the spread of an m-out-of-n bootstrap to the full sample size", {
  params <- SEQopts(bootstrap.sample = 0.5)
  set.seed(1)
  x <- rnorm(4000)
  # Bootstrap the mean drawing half the sample each time: the raw draws are
  # sqrt(2) times too spread out; the rescaled ones match the full-sample SE
  draws <- replicate(2000, mean(sample(x, 2000, replace = TRUE)))
  rescaled <- SEQTaRget:::rescale_boot(draws, mean(x), params)
  expect_equal(sd(rescaled), sd(x) / sqrt(4000), tolerance = 0.05)
  expect_equal(sd(rescaled), sd(draws) * sqrt(0.5))
  # A bounded quantity stays within its bounds
  expect_true(all(SEQTaRget:::rescale_boot(c(0, 1), 0.3, params) >= 0))
  expect_true(all(SEQTaRget:::rescale_boot(c(0, 1), 0.3, params) <= 1))
  # No-op for the standard bootstrap
  expect_identical(SEQTaRget:::rescale_boot(draws, mean(x), SEQopts(bootstrap.sample = 1)), draws)
})

test_that("selection.random standardizes the risks over all trials, not just the kept ones", {
  skip_on_cran()
  risk1 <- function(...) {
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                         options = SEQopts(km.curves = TRUE, ...)))
    r <- risk_data(model)
    r$Risk[r$A == "1"]
  }
  full <- risk1()
  # Arm 1 keeps all its trials, so its risk varies little across selections
  # (SD ~0.0015); unweighted standardization shifted it by ~0.011
  selected <- mean(vapply(1:5, function(s) risk1(selection.random = TRUE, selection.prob = 0.3, seed = s), numeric(1)))
  expect_lt(abs(selected - full), 0.004)

  expect_null(SEQTaRget:::selection_weight(c(0, 1), parameter.setter(data.table(), data.table(), "ID", "time", "eligible",
    "outcome", "treatment", list(), list(), "ITT", SEQopts(), FALSE)))
})

test_that("selection.random hazard ratios run with selection weights", {
  skip_on_cran()
  model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                       list("N", "L", "P"), list("sex"), method = "ITT", verbose = FALSE,
                                       options = SEQopts(hazard = TRUE, selection.random = TRUE, selection.prob = 0.5, seed = 1)))
  expect_true(is.finite(hazard_ratio(model)[["Hazard ratio"]]))
})

test_that("Percentile CIs are rescaled for bootstrap.sample < 1, ratios on the log scale", {
  # bootstrap.sample = 0.25 shrinks each draw's distance from the estimate by
  # sqrt(0.25) = 0.5; with an affine map the percentiles shrink the same way
  params <- parameter.setter(data.table(), data.table(), "ID", "time", "eligible", "outcome", "treatment",
                             list(), list(), "ITT",
                             SEQopts(bootstrap = TRUE, bootstrap.sample = 0.25, bootstrap.CI_method = "percentile",
                                     end_of_fup = TRUE, end_of_fup.time = 5), FALSE)
  shrink <- function(q, est) est + 0.5 * (q - est)
  set.seed(1)
  r0 <- runif(200, 0.2, 0.4)
  r1 <- runif(200, 0.3, 0.6)
  probs <- c(0.025, 0.975)

  # Risk difference and ratio from create.risk()
  data <- data.table(followup = 10, variable = c("risk_0", "risk_1"), value = c(0.3, 0.45), LCI = 0, UCI = 1)
  boot <- data.table(variable = rep(c("risk_0", "risk_1"), each = 200), boot_idx = rep(1:200, 2),
                     followup = 10, value = c(r0, r1))
  rc <- SEQTaRget:::create.risk(data, params, boot)$risk.comparison[A_x == "risk_0"]
  expect_equal(c(rc$`RD 95% LCI`, rc$`RD 95% UCI`), unname(shrink(quantile(r1 - r0, probs), 0.15)))
  expect_equal(c(rc$`RR 95% LCI`, rc$`RR 95% UCI`), unname(exp(shrink(quantile(log(r1 / r0), probs), log(1.5)))))

  # Per-arm estimates, difference and ratio from create.endoffup()
  full <- data.table(treatment_bas = c(0, 1), estimate = c(0.3, 0.45))
  boots <- lapply(1:200, function(i) data.table(treatment_bas = c(0, 1), estimate = c(r0[i], r1[i])))
  eof <- SEQTaRget:::create.endoffup(full, boots, params)
  est <- eof$eof.data
  expect_equal(c(est$`95% LCI`[est$A == 0], est$`95% UCI`[est$A == 0]), unname(shrink(quantile(r0, probs), 0.3)))
  cmp <- eof$eof.comparison[A_x == 0]
  expect_equal(c(cmp$`Difference 95% LCI`, cmp$`Difference 95% UCI`), unname(shrink(quantile(r1 - r0, probs), 0.15)))
  expect_equal(c(cmp$`Ratio 95% LCI`, cmp$`Ratio 95% UCI`), unname(exp(shrink(quantile(log(r1 / r0), probs), log(1.5)))))
})

test_that("An arm with no excuse is still weighted when another arm has one", {
  skip_on_cran()
  arm0 <- function(...) {
    model <- suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                         list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                         options = SEQopts(weighted = TRUE, excused = TRUE, weight.preexpansion = FALSE,
                                                           data.return = TRUE, ...)))
    SEQ_data(model)[followup > 0 & !is.na(outcome) & tx_init_bas == "0" & tx_init == "0"]
  }
  # Arm 0 has no excuse, so its trials are censored at every switch and need weights
  for (d in list(arm0(excused.cols = c(NA, "excusedOne")),
                 arm0(excused.cols = c(NA, NA), excused.followup = c(NA, 6)))) {
    expect_false(anyNA(d$denominator))
    expect_false(anyNA(d$numerator))
    expect_gt(mean(d$denominator), 0.5)
    expect_false(all(d$weight == 1))
  }
})

test_that("Rows after an excused switch are left out of the post-expansion weight models", {
  skip_on_cran()
  # Record the isExcused running count of the rows each treatment-weight model is fitted on
  store <- new.env()
  store$fitted <- list()
  # Named as a string: outside devtools::load_all() the internal function is not
  # visible from the test environment, only through where
  trace("prepare.data_cached", where = asNamespace("SEQTaRget"), print = FALSE,
        exit = bquote(if (case == "default") assign("fitted", c(get("fitted", .(store)), list(weight[["isExcused"]])), envir = .(store))))
  # An initiator who stops with an excuse from follow-up 6 is off treatment
  # afterwards, so without the exclusion those rows enter the untreated arm's models
  tryCatch(
    suppressWarnings(SEQuential(data.table::copy(SEQdata), "ID", "time", "eligible", "tx_init", "outcome",
                                list("N", "L", "P"), list("sex"), method = "censoring", verbose = FALSE,
                                options = SEQopts(weighted = TRUE, excused = TRUE, excused.followup = c(NA, 6),
                                                  weight.preexpansion = FALSE))),
    finally = untrace("prepare.data_cached", where = asNamespace("SEQTaRget")))
  expect_length(store$fitted, 4L)
  for (isExcused in store$fitted) expect_true(all(isExcused == 0))
})
