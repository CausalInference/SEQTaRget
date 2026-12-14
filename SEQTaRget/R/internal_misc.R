#' Resolve the follow-up times at which to report risk difference / ratio
#'
#' Each requested time in \code{risk.times} is snapped to the latest available
#' follow-up value at or before it (cumulative incidence is a right-continuous
#' step function). The maximum follow-up time is always included. A \code{NA}
#' \code{risk.times} reports only the maximum follow-up time.
#'
#' @param grid numeric vector of available follow-up values
#' @param risk.times numeric vector of requested follow-up times, or \code{NA}
#' @returns sorted unique numeric vector of grid follow-up values to report at
#' @keywords internal
resolve_risk_times <- function(grid, risk.times) {
  grid <- sort(unique(grid))
  final <- max(grid)
  if (length(risk.times) == 0L || all(is.na(risk.times))) return(final)
  req <- as.numeric(risk.times)
  req <- req[!is.na(req)]
  if (any(req > final)) stop("'risk.times' value(s) exceed the maximum follow-up (", final, "): ",
                             paste(req[req > final], collapse = ", "))
  if (any(req < min(grid))) stop("'risk.times' value(s) below the minimum follow-up (", min(grid), "): ",
                                 paste(req[req < min(grid)], collapse = ", "))
  snapped <- vapply(req, function(t) max(grid[grid <= t]), numeric(1))
  sort(unique(c(snapped, final)))
}

#' Rescale bootstrap draws to the full sample size
#'
#' Each resample draws \code{bootstrap.sample * n} of the \code{n} subjects
#' (an m-out-of-n bootstrap), so the spread of the draws reflects a sample of
#' size \code{m}, not \code{n}: for a root-n consistent estimator their standard
#' deviation is about \code{1 / sqrt(bootstrap.sample)} times too large.
#' Shrinking each draw towards the full-data estimate by
#' \code{sqrt(bootstrap.sample)} corrects this for both the standard error and
#' the percentile interval, and keeps draws of a bounded quantity (a risk)
#' within its bounds. No-op when \code{bootstrap.sample = 1}.
#'
#' @param draws numeric vector of bootstrap estimates
#' @param estimate full-data estimate(s), recycled against \code{draws}
#' @param params SEQparams object
#' @returns numeric vector the same length as \code{draws}
#' @keywords internal
rescale_boot <- function(draws, estimate, params) {
  if (params@bootstrap.sample >= 1) return(draws)
  estimate + sqrt(params@bootstrap.sample) * (draws - estimate)
}

#' Internal function to pull Risk Ratio and Risk Difference from data when \code{km.curves = TRUE}
#'
#' @keywords internal
create.risk <- function(data, params, boot_risks = NULL) {
  variable <- followup <- V1 <- V2 <- value <- NULL
  i.value <- NULL
  rr <- rd <- NULL
  boot_idx <- NULL

  var <- if (any(grepl("^inc_", data[["variable"]]))) "inc" else "risk"
  report_times <- resolve_risk_times(data[["followup"]], params@risk.times)

  table <- data[variable %like% var & followup %in% report_times, ]
  has_ci <- all(c("LCI", "UCI") %in% names(data)) && !is.null(boot_risks)

  z <- qnorm(1 - (1 - params@bootstrap.CI)/2)
  alpha <- (1 - params@bootstrap.CI) / 2
  ci_lab <- paste0(format(params@bootstrap.CI * 100, trim = TRUE), "%")  # e.g. "95%", "90%"

  # Build the arm-pair comparison at a single follow-up time
  compare_at <- function(t) {
    tt <- table[followup == t, list(variable, value)]
    out <- CJ(tt$variable, tt$variable)[tt, on = c("V2" = "variable")
                                        ][tt, on = c("V1" = "variable")][V1 != V2, ]
    out[, `:=`(rr = value / i.value, rd = value - i.value, followup = t)]

    if (has_ci) {
      # Paired bootstrap: pair both arms by boot_idx at this follow-up time
      boot_wide <- dcast(boot_risks[followup == t], boot_idx ~ variable, value.var = "value")
      rd_se_vec <- rr_logse_vec <- numeric(nrow(out))
      rd_lci_vec <- rd_uci_vec <- rr_lci_vec <- rr_uci_vec <- numeric(nrow(out))
      for (k in seq_len(nrow(out))) {
        v1 <- as.character(out$V1[k]); v2 <- as.character(out$V2[k])
        # Rescale to the full sample size (m-out-of-n bootstrap): the RD on its
        # own scale, the RR on the log scale
        rd_i  <- rescale_boot(boot_wide[[v2]] - boot_wide[[v1]], out$rd[k], params)
        rr_i  <- boot_wide[[v2]] / boot_wide[[v1]]
        log_rr_i <- log(rr_i[rr_i > 0 & is.finite(rr_i)])
        if (is.finite(log(out$rr[k]))) log_rr_i <- rescale_boot(log_rr_i, log(out$rr[k]), params)

        # Bootstrap standard errors, retained regardless of CI method: the risk
        # difference SE is on the natural scale, the risk ratio SE on the log
        # scale (the scale on which ratio measures are pooled in an
        # inverse-variance-weighted meta-analysis: combine log(`Risk Ratio`)
        # with `log(RR) SE`, then exponentiate).
        rd_se_vec[k]    <- sd(rd_i, na.rm = TRUE)
        rr_logse_vec[k] <- sd(log_rr_i, na.rm = TRUE)

        if (params@bootstrap.CI_method == "se") {
          log_rr <- log(out$rr[k])
          rd_lci_vec[k] <- out$rd[k] - z * rd_se_vec[k]
          rd_uci_vec[k] <- out$rd[k] + z * rd_se_vec[k]
          rr_lci_vec[k] <- exp(log_rr - z * rr_logse_vec[k])
          rr_uci_vec[k] <- exp(log_rr + z * rr_logse_vec[k])
        } else {
          rd_lci_vec[k] <- quantile(rd_i,      alpha,     na.rm = TRUE)
          rd_uci_vec[k] <- quantile(rd_i,      1 - alpha, na.rm = TRUE)
          rr_lci_vec[k] <- exp(quantile(log_rr_i, alpha,     na.rm = TRUE))
          rr_uci_vec[k] <- exp(quantile(log_rr_i, 1 - alpha, na.rm = TRUE))
        }
      }
      out[, `:=`(rd_lci = rd_lci_vec, rd_uci = rd_uci_vec, rd_se = rd_se_vec,
                 rr_lci = rr_lci_vec, rr_uci = rr_uci_vec, rr_logse = rr_logse_vec)]
    }
    out
  }

  out <- rbindlist(lapply(report_times, compare_at))

  if (has_ci) {
    out[, `:=`(value = NULL, i.value = NULL)]
    setcolorder(out, c("followup", "V1", "V2",
                       "rr", "rr_lci", "rr_uci", "rr_logse",
                       "rd", "rd_lci", "rd_uci", "rd_se"))
    setnames(out, c("followup", "V1", "V2",
                    "rr", "rr_lci", "rr_uci", "rr_logse",
                    "rd", "rd_lci", "rd_uci", "rd_se"),
                  c("Followup", "A_x", "A_y",
                    "Risk Ratio", paste0("RR ", ci_lab, " LCI"), paste0("RR ", ci_lab, " UCI"), "log(RR) SE",
                    "Risk Difference", paste0("RD ", ci_lab, " LCI"), paste0("RD ", ci_lab, " UCI"), "RD SE"))
  } else {
    out[, `:=`(value = NULL, i.value = NULL)]
    setcolorder(out, c("followup", "V1", "V2", "rr", "rd"))
    setnames(out, c("followup", "V1", "V2", "rr", "rd"),
                  c("Followup", "A_x", "A_y", "Risk Ratio", "Risk Difference"))
  }

  # Per-arm risk table
  table[, `:=`(A = sub(".*_", "", variable), Method = params@method, variable = NULL)]
  if (has_ci) {
    setnames(table, c("followup", "value", "LCI", "UCI"), c("Followup", "Risk", paste0(ci_lab, " LCI"), paste0(ci_lab, " UCI")))
    setcolorder(table, c("Method", "Followup", "A", "Risk", paste0(ci_lab, " LCI"), paste0(ci_lab, " UCI")))
  } else {
    setnames(table, c("followup", "value"), c("Followup", "Risk"))
    setcolorder(table, c("Method", "Followup", "A", "Risk"))
  }

  return(list(risk.comparison = out, risk.data = table))
}

factorize <- function(data, params) {
  # Treatment columns are always treated as categorical.
  treat <- unlist(c(paste0(params@treatment, params@indicator.baseline), params@treatment))
  treat <- treat[treat %in% names(data)]
  if (length(treat) > 0) data[, (treat) := lapply(.SD, as.factor), .SDcols = treat]

  # Categorical covariates get factor levels fixed from the full data, so bootstrap resamples share
  # the same model-matrix columns; numeric covariates stay numeric and enter as a single term
  tv <- unlist(params@time_varying)
  covs <- unique(c(unlist(params@fixed), tv, paste0(tv, params@indicator.baseline)))
  covs <- covs[covs %in% names(data)]
  cat_cols <- covs[!vapply(covs, function(col) is.numeric(data[[col]]), logical(1))]
  if (length(cat_cols) > 0) data[, (cat_cols) := lapply(.SD, as.factor), .SDcols = cat_cols]

  return(data)
}

#' Nicely cleans time for readability
#'
#' @keywords internal
format_time <- function(seconds) {
  if (seconds < 60) {
    paste0(round(seconds, 2), " seconds")
  } else if (seconds < 3600) {
    minutes <- floor(seconds / 60)
    remaining_seconds <- seconds %% 60
    paste0(minutes, " minute", ifelse(minutes > 1, "s", ""),
           " ", round(remaining_seconds, 2), " second", ifelse(remaining_seconds > 1, "s", ""))
  } else {
    hours <- floor(seconds / 3600)
    remaining_seconds <- seconds %% 3600
    minutes <- floor(remaining_seconds / 60)
    seconds <- remaining_seconds %% 60
    paste0(hours, " hour", ifelse(hours > 1, "s", ""),
           " ", minutes, " minute", ifelse(minutes > 1, "s", ""),
           " ", round(seconds, 2), " second", ifelse(seconds > 1, "s", ""))
  }
}

allNA <- function(x) {
  all(is.na(x))
}

#' Bake fixed knots into every `ns(x, df = N)` term of a formula string
#'
#' `splines::ns()` recomputes its knots from whatever data it sees, so without
#' fixed knots the basis built at prediction time differs from the one used at
#' fit time (the weight and outcome models are fit on, and predicted over,
#' different row subsets). This helper rewrites every `ns(x, df = N)` token in
#' `covs` to an explicit `ns(x, knots = c(...), Boundary.knots = c(...))`,
#' with the knots computed once from the full `x` column of `data` - the
#' quantiles `ns()` itself would use. The result is a formula whose
#' `model.matrix` output is invariant to the row subset passed in, and constant
#' across bootstrap resamples.
#'
#' Tokens are left unchanged when the variable is absent from `data` or is not
#' numeric, and when the term already carries explicit knots (only the
#' `df = N` form is rewritten), so user-supplied bases pass through untouched.
#'
#' @param covs character vector of RHS formula strings (may be `NA`)
#' @param data `data.table` holding the columns the model is fit on
#' @returns `covs` with every bakeable `ns()` term rewritten
#' @keywords internal
bake_spline_knots <- function(covs, data) {
  if (length(covs) == 0L) return(covs)
  vapply(covs, bake_spline_knots_one, character(1), data = data, USE.NAMES = FALSE)
}

#' Bake fixed knots into a single formula string
#' @param covs single RHS formula string
#' @param data `data.table` holding the columns the model is fit on
#' @keywords internal
bake_spline_knots_one <- function(covs, data) {
  if (is.null(covs) || is.na(covs) || !nzchar(covs)) return(covs)
  # Knots are written into a formula string that is re-parsed and also shown by
  # covariates(), so keep them out of scientific notation
  fmt_knot <- function(x) format(x, digits = 15, trim = TRUE, scientific = FALSE)
  # ns(<var>, df = <N>) - the only form with data-dependent knots to bake
  re <- "ns\\(\\s*([.A-Za-z][.A-Za-z0-9_]*)\\s*,\\s*df\\s*=\\s*(\\d+)\\s*\\)"
  tokens <- unique(regmatches(covs, gregexpr(re, covs))[[1]])
  if (length(tokens) == 0L) return(covs)

  for (token in tokens) {
    var <- sub(re, "\\1", token)
    df <- as.integer(sub(re, "\\2", token))
    x <- data[[var]]
    if (is.null(x) || length(x) == 0L || !is.numeric(x) || all(is.na(x))) next
    bks <- range(x, na.rm = TRUE)

    # ns(df = k) places k - 1 interior knots at equally spaced quantiles
    probs <- if (df >= 2L) seq(0, 1, length.out = df + 1L)[-c(1L, df + 1L)] else numeric(0)
    knots <- if (length(probs) > 0L) as.numeric(quantile(x, probs, names = FALSE, na.rm = TRUE)) else numeric(0)

    # Too few distinct values leaves tied or boundary knots (a degenerate basis);
    # keep the distinct interior ones - a smaller but still consistent basis
    usable <- unique(knots[knots > bks[1] & knots < bks[2]])
    if (length(usable) < length(knots))
      warning("'", var, "' has too few distinct values for ns(df = ", df, "); ",
              "using ", length(usable), " interior knot(s) instead of ", length(knots))
    knots <- usable

    replacement <- if (length(knots) == 0L) {
      sprintf("ns(%s, df = 1, Boundary.knots = c(%s, %s))",
              var, fmt_knot(bks[1]), fmt_knot(bks[2]))
    } else {
      sprintf("ns(%s, knots = c(%s), Boundary.knots = c(%s, %s))",
              var, paste(vapply(knots, fmt_knot, character(1)), collapse = ", "),
              fmt_knot(bks[1]), fmt_knot(bks[2]))
    }
    covs <- gsub(token, replacement, covs, fixed = TRUE)
  }
  covs
}

#' Extract underlying column names from RHS formula strings
#'
#' Wraps `all.vars(as.formula(...))` so that function-wrapped terms in
#' formula strings (e.g. `ns(followup, df = 4)`, `I(x^2)`, `factor(grp)`)
#' resolve to their underlying variable names rather than being treated
#' as raw column names.
#'
#' @param x character vector of RHS formula strings (may contain `+`, `*`, `:`,
#'   and function wrappers). NA / empty entries are ignored.
#'
#' @returns character vector of unique variable names referenced by `x`.
#' @keywords internal
formula_vars <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x) == 0L) return(character(0))
  unique(unlist(lapply(x, function(s) all.vars(stats::as.formula(paste0("~", s))))))
}

#' Name of the expanded-data column holding the follow-up excuse of the i-th treatment level
#'
#' @keywords internal
excused_followup_col <- function(i) paste0("excused.followup_", i)

equalizer <- function(list, levels) {
  if (length(list) < length(levels)) list <- c(list, rep(NA, length(levels) - length(list)))
  return(list)
}

#' Count follow-up per treatment arm
#'
#' Summarises follow-up in each treatment arm, grouped by the baseline treatment
#' value, restricted to expanded-data rows with an observed (non-`NA`) outcome -
#' the person-time the outcome/survival model is fit on. Rows censored under
#' \code{method = "censoring"} (which carry \code{outcome = NA}) are excluded,
#' matching the analysis.
#'
#' \code{type = "nonunique"} counts follow-up intervals (rows), i.e. total
#' person-time; dividing the non-unique outcome counts by these gives the per-arm
#' event rate. \code{type = "unique"} counts the distinct subjects contributing
#' follow-up to the arm (a subject contributing several trials to the same arm is
#' counted once; a subject who appears in both arms is counted in each).
#'
#' @param params SEQparams object (uses the expanded \code{params@DT})
#' @param type either \code{"unique"} (distinct subjects) or \code{"nonunique"} (intervals)
#' @param filter subgroup value to restrict to, or \code{NA} for no subgroup
#' @returns data.table with the baseline-treatment column and \code{n} (count)
#' @keywords internal
followup.table <- function(params, type, filter = NA) {
  tx_bas <- paste0(params@treatment, params@indicator.baseline)
  dt <- params@DT[!is.na(get(params@outcome)), ]
  if (!is.na(params@subgroup)) dt <- dt[get(params@subgroup) == filter, ]
  out <- if (type == "unique") {
    dt[, list(n = uniqueN(get(params@id))), by = c(tx_bas)]
  } else {
    dt[, list(n = .N), by = c(tx_bas)]
  }
  setorderv(out, tx_bas)
  return(out)
}

outcome.table <- function(params, type, filter = NA) {
  tx_bas <- paste0(params@treatment, params@indicator.baseline)

  if (is.na(params@subgroup)) {
    out <- if (type == "unique") {
      params@DT[get(params@outcome) == 1, .SD[1],
                by = c(params@id, tx_bas, params@outcome)
                ][, list(n = .N), by = c(tx_bas, params@outcome)]
    } else {
      params@DT[get(params@outcome) == 1, list(n = .N),
                by = c(tx_bas, params@outcome)]
    }
  } else {
    out <- if (type == "unique") {
      params@DT[get(params@outcome) == 1 & get(params@subgroup) == filter,
                .SD[1], by = c(params@id, tx_bas, params@outcome)
                ][, list(n = .N), by = c(tx_bas, params@outcome)]
    } else {
      params@DT[get(params@outcome) == 1 & get(params@subgroup) == filter,
                list(n = .N), by = c(tx_bas, params@outcome)]
    }
  }
  return(out)
}

compevent.table <- function(params, type, filter = NA) {
  tx_bas <- paste0(params@treatment, params@indicator.baseline)

  if (is.na(params@subgroup)) {
    out <- if (type == "unique") {
      params@DT[get(params@compevent) == 1, .SD[1],
                by = c(params@id, tx_bas, params@compevent)
                ][, list(n = .N), by = c(tx_bas, params@compevent)]
    } else {
      params@DT[get(params@compevent) == 1, list(n = .N),
                by = c(tx_bas, params@compevent)]
    }
  } else {
    out <- if (type == "unique") {
      params@DT[get(params@compevent) == 1 & get(params@subgroup) == filter,
                .SD[1], by = c(params@id, tx_bas, params@compevent)
                ][, list(n = .N), by = c(tx_bas, params@compevent)]
    } else {
      params@DT[get(params@compevent) == 1 & get(params@subgroup) == filter,
                list(n = .N), by = c(tx_bas, params@compevent)]
    }
  }
  return(out)
}

#' Strip fitted-model bulk from a bootstrap iteration's result
#'
#' No-op in end_of_fup mode, which fits no outcome model.
#'
#' @keywords internal
clean_models <- function(out, params) {
  if (!params@end_of_fup) out$model <- lapply(out$model, function(sg) {
    sg$model <- clean_fastglm(sg$model)
    if (!is.null(sg$ce.model)) sg$ce.model <- clean_fastglm(sg$ce.model)
    sg
  })
  out
}

#' Inverse-probability weights for the trials kept by \code{selection.random}
#'
#' \code{selection.random} keeps a proportion \code{selection.prob} of the
#' trials starting on the first level of \code{treat.level} and all other
#' trials. Selection depends only on baseline treatment, which the outcome model
#' conditions on, so the model needs no correction, but standardizing over the
#' kept trials under-represents the first arm's covariate distribution. Each kept
#' trial of that arm stands for \code{1 / selection.prob} trials.
#'
#' @param tx baseline treatment of each trial
#' @param params SEQparams object
#' @returns numeric weights, or \code{NULL} when no selection was made
#' @keywords internal
selection_weight <- function(tx, params) {
  if (!params@selection.random || params@selection.first_trial) return(NULL)
  fifelse(as.character(tx) == as.character(params@treat.level[[1]]), 1 / params@selection.prob, 1)
}

#' Rows of an expanded table belonging to one subgroup
#'
#' Matches the \code{<subgroup>_<value>} labels from \code{internal.model()}; returns \code{DT} when no subgroup is set.
#'
#' @keywords internal
subgroup_rows <- function(DT, params, label) {
  if (is.na(params@subgroup)) return(DT)
  DT[paste0(params@subgroup, "_", DT[[params@subgroup]]) == label, ]
}
