#' Internal function for defining weights
#'
#' @param DT data.table after expansion
#' @param data data.table for data before expansion
#' @param params object of class SEQparams (defined in SEQuential)
#' @param cache cache
#' @import data.table
#' @importFrom stats quasibinomial coef predict qnorm quantile sd
#' @keywords internal
internal.weights <- function(DT, data, params, cache) {
  # Variable pre-definition ===================================
    tx_lag <- i.tx_lag <- NULL
    numerator <- denominator <- NULL
    cense1 <- cense1.numerator <- cense1.denominator <- NULL
    followup <- NULL
    isExcused <- NULL
    censored <- NULL
    visit <- visit.numerator <- visit.denominator <- NULL

    # Columns the weight machinery actually reads: ids/structure, the treatment
    # (and its baseline copy, used to filter excused numerator models), every
    # column referenced by a weight-model formula, the censoring/visit and
    # eligibility indicators, and the excused flags. The source tables can be
    # large and are copied on every bootstrap iteration, so the copy below is
    # narrowed to this set instead of taking every column. Generated columns
    # (tx_lag, the squared time term) are created after the copy; names not
    # present in a given source are dropped at subset time.
    needed <- unique(c(params@id, "trial", "period", params@time, "followup",
                       params@treatment, paste0(params@treatment, params@indicator.baseline),
                       cached_cols(cache$numerator), cached_cols(cache$denominator),
                       cache$cense_numerator$cols, cache$cense_denominator$cols,
                       cache$visit_numerator$cols, cache$visit_denominator$cols,
                       params@cense, params@cense.eligible, params@visit,
                       unlist(params@weight.eligible_cols),
                       unlist(params@excused.cols), unlist(params@deviation.excused_cols),
                       "censored", "isExcused"))
    needed <- needed[!is.na(needed)]

    # Setting up weight data ====================================
    if (!params@weight.preexpansion) {
      subtable.kept <- c(params@treatment, params@id, params@time)
      params@time <- "period"
      # DT is passed by reference; a previous handler call (e.g. main analysis before
      # bootstrap) may have added tx_lag in-place. Remove it so the join below does not
      # produce an i.tx_lag duplicate column that causes rbind to fail.
      if ("tx_lag" %in% names(DT)) DT[, tx_lag := NULL]

      baseline.lag <- data[, subtable.kept, with = FALSE
                           ][, tx_lag := shift(get(params@treatment)), by = eval(params@id)
                             ][data[, .I[1L], by = eval(params@id)]$V1, tx_lag := as.character(params@treat.level[[1]])
                               ][, eval(params@treatment) := NULL]

      setnames(baseline.lag, 2, params@time)
      weight <- DT[, needed[needed %in% names(DT)], with = FALSE]
      weight[, tx_lag := shift(get(params@treatment)), by = c(eval(params@id), "trial")]
      weight[baseline.lag, on = c(params@id, params@time),
             tx_lag := fifelse(followup == 0L, i.tx_lag, tx_lag)]
      rm(baseline.lag)
      weight[, paste0(params@time, params@indicator.squared) := get(params@time)^2]

      if (params@excused || params@deviation.excused) weight[, isExcused := cumsum(ifelse(is.na(isExcused), 0, isExcused)), by = c(eval(params@id), "trial")]

    } else {
      weight <- data[, needed[needed %in% names(data)], with = FALSE
                     ][, tx_lag := shift(get(params@treatment)), by = eval(params@id)
                       ][get(params@time) == 0, tx_lag := as.character(params@treat.level[[1]])
                         ][, paste0(params@time, params@indicator.squared) := get(params@time)^2]
    }

    # Modeling ======================================================
    if (params@method == "ITT" || params@LTFU || !is.na(params@visit)) {
      model.data <- weight
      if (params@LTFU) {
        if (!is.na(params@cense.eligible)) model.data <- model.data[get(params@cense.eligible) == 1, ]
        
        cense.numerator.data <- prepare.data_cached(model.data, params, type = "numerator", model = NA, case = "LTFU", cache)
        cense.denominator.data <- prepare.data_cached(model.data, params, type = "denominator", model = NA, case = "LTFU", cache)
        
        cense.numerator <- fit_glm(cense.numerator.data$X, cense.numerator.data$y, family = quasibinomial(), params = params)
        check_separation(cense.numerator, label = "censoring numerator")
        cense.denominator <- fit_glm(cense.denominator.data$X, cense.denominator.data$y, family = quasibinomial(), params = params)
        check_separation(cense.denominator, label = "censoring denominator")
        
        rm(cense.numerator.data, cense.denominator.data)
      }
      
      if (!is.na(params@visit)) {
        visit.numerator.data <- prepare.data_cached(model.data, params, type = "numerator", model = NA, case = "visit", cache)
        visit.denominator.data <- prepare.data_cached(model.data, params, type = "denominator", model = NA, case = "visit", cache)
        
        visit.numerator <- fit_glm(visit.numerator.data$X, visit.numerator.data$y, family = quasibinomial(), params = params)
        check_separation(visit.numerator, label = "visit numerator")
        visit.denominator <- fit_glm(visit.denominator.data$X, visit.denominator.data$y, family = quasibinomial(), params = params)
        check_separation(visit.denominator, label = "visit denominator")
        
        rm(visit.numerator.data, visit.denominator.data)
      }
      
    }

    # Initialize storage for all models
    numerator_models <- list()
    denominator_models <- list()
    
    if (params@method != "ITT") {
      model.data <- weight
      if (!params@weight.preexpansion && !(params@excused || params@deviation.excused)) model.data <- model.data[followup > 0, ]
      # Rows at and after an excused switch can no longer be censored in that
      # trial, so they say nothing about the probability of censoring. Left in,
      # an initiator who stops with an excuse would enter the untreated arm's
      # models (its previous treatment is now the untreated level).
      if (!params@weight.preexpansion && (params@excused || params@deviation.excused) && "isExcused" %in% names(model.data))
        model.data <- model.data[isExcused == 0, ]
      # A subject's first row has no previous treatment (its tx_lag is a fill with
      # treat.level[[1]]), so it is not an observation of continuing treatment
      if (params@weight.preexpansion) model.data <- model.data[model.data[, .I[-1L], by = eval(params@id)]$V1]
      
      # Fit models for each treatment level - combined loop to avoid redundant filtering
      for (i in seq_along(params@treat.level)) {
        level <- params@treat.level[[i]]
        eligible_col <- params@weight.eligible_cols[[i]]
        level_data <- if (!is.na(eligible_col)) model.data[get(eligible_col) == 1, ] else model.data

        # Fit numerator model (skip if unstabilized, or excused & preexpansion)
        if (params@weight.stabilized && !((params@excused || params@deviation.excused) && params@weight.preexpansion)) {
          n.data <- prepare.data_cached(level_data, params, type = "numerator", model = level, case = "default", cache)
          if (length(unique(n.data$y)) < 2L) {
            numerator_models[[i]] <- list(skip = TRUE)
          } else {
            numerator_models[[i]] <- model.passer(n.data$X, n.data$y, params)
          }
          rm(n.data)
        }

        # Fit denominator model
        d.data <- prepare.data_cached(level_data, params, type = "denominator", level, case = "default", cache)
        if (length(unique(d.data$y)) < 2L) {
          denominator_models[[i]] <- list(skip = TRUE)
        } else {
          denominator_models[[i]] <- model.passer(d.data$X, d.data$y, params)
        }
        rm(d.data)
      }

      rm(model.data)
    }

    # Estimating ====================================================
    if (params@method != "ITT") {
      out <- weight[, `:=`(numerator = NA_real_, denominator = NA_real_)]
      
      if (!(params@excused || params@deviation.excused)) {
        for (i in seq_along(params@treat.level)) {
          level <- params@treat.level[[i]]
          if ((params@weight.stabilized && isTRUE(numerator_models[[i]]$skip)) || isTRUE(denominator_models[[i]]$skip)) {
            out[tx_lag == level, `:=`(numerator = 1, denominator = 1)]
          } else {
            out[tx_lag == level, `:=`(
              numerator = if (params@weight.stabilized) inline.pred(numerator_models[[i]], .SD, params, "numerator", multi = params@multinomial, target = level, cache = cache) else 1,
              denominator = inline.pred(denominator_models[[i]], .SD, params, "denominator", multi = params@multinomial, target = level, cache = cache))]

            # Flip P(A = 1) or P(A = level) to the probability of the treatment actually received,
            # independently of level's position in treat.level
            pred.level <- if (params@multinomial) level else 1
            out[tx_lag == level & get(params@treatment) != pred.level, denominator := 1 - denominator]
            if (params@weight.stabilized) out[tx_lag == level & get(params@treatment) != pred.level, numerator := 1 - numerator]
          }
        }
      } else {
        if (params@multinomial && !params@weight.preexpansion) multi <- FALSE else multi <- params@multinomial
        for (i in seq_along(params@treat.level)) {
          level <- params@treat.level[[i]]
          col <- if (params@excused) params@excused.cols[[i]] else params@deviation.excused_cols[[i]]
          # Rows where no excuse is active. An arm without an excuse column is
          # still censored at every switch, so it is weighted on all its rows.
          excuse_off <- if (is.na(col)) rep(TRUE, nrow(out)) else out[[col]] == 0

          out[tx_lag == level & excuse_off,
              denominator := inline.pred(denominator_models[[i]], .SD, params, "denominator", multi = multi, target = level, cache = cache)]
          if (params@weight.preexpansion) {
            # Treatment model, as in the non-excused case: flip to the
            # probability of the treatment actually received
            pred.level <- if (multi) level else 1
            out[tx_lag == level & get(params@treatment) != pred.level & excuse_off,
                denominator := 1 - denominator]
          } else {
            # Censoring model predicting P(censored): flip to the probability
            # of remaining uncensored. Censored rows are reset to 1 downstream.
            out[tx_lag == level & censored == 0 & excuse_off,
                denominator := 1 - denominator]
          }
        }

        if (params@weight.preexpansion || !params@weight.stabilized) {
          out[, numerator := 1]
        } else {
          if (params@multinomial && !params@weight.preexpansion) multi <- FALSE else multi <- params@multinomial
          for (i in seq_along(params@treat.level)) {
            level <- params@treat.level[[i]]
            col <- if (params@excused) params@excused.cols[[i]] else params@deviation.excused_cols[[i]]
            excuse_off <- if (is.na(col)) rep(TRUE, nrow(out)) else out[[col]] == 0
            out[get(params@treatment) == level & excuse_off,
                numerator := inline.pred(numerator_models[[i]], .SD, params, "numerator", multi = multi, target = level, cache = cache)]
          }
          # As for the denominator, the censoring model predicts P(censored)
          out[censored == 0, numerator := 1 - numerator]
        }
      }
    } else out <- weight

    if (params@LTFU) {
      if (params@method == "ITT") out <- out[, `:=` (numerator = 1, denominator = 1)]
      out <- out[, `:=` (cense1.numerator = inline.pred(cense.numerator, .SD, params, "numerator", "LTFU", cache = cache),
                         cense1.denominator = inline.pred(cense.denominator, .SD, params, "denominator", "LTFU", cache = cache))
                 ][, cense1 := cense1.numerator / cense1.denominator]
    }

    if (!is.na(params@visit)) {
      if (params@method == "ITT") out <- out[, `:=` (numerator = 1, denominator = 1)]
      out <- out[, `:=` (visit.numerator = inline.pred(visit.numerator, .SD, params, "numerator", "visit", cache = cache),
                         visit.denominator = inline.pred(visit.denominator, .SD, params, "denominator", "visit", cache = cache))
      ][, visit := visit.numerator / visit.denominator]
    }

    if (params@time %in% names(out)) setnames(out, params@time, "period")
    kept <- c("numerator", "denominator", "period", "trial", params@id, "cense1", "visit")
    kept <- kept[kept %in% names(out)]
    out <- out[, kept, with = FALSE]

    weight.info <- new("SEQweights", weights = out)
    
    if (params@weight.stabilized && !((params@excused || params@deviation.excused) && params@weight.preexpansion) && params@method != "ITT") {
      coef.numerator <- vector("list", length(params@treat.level))
      for (i in seq_along(params@treat.level)) {
        coef.numerator[[i]] <- if (!isTRUE(numerator_models[[i]]$skip)) clean_fastglm(numerator_models[[i]]) else NULL
      }
      weight.info@coef.numerator <- coef.numerator
    }

    if (params@method != "ITT") {
      coef.denominator <- vector("list", length(params@treat.level))
      for (i in seq_along(params@treat.level)) {
        coef.denominator[[i]] <- if (!isTRUE(denominator_models[[i]]$skip)) clean_fastglm(denominator_models[[i]]) else NULL
      }
      weight.info@coef.denominator <- coef.denominator
    }
    
    if (params@LTFU) {
      slot(weight.info, "coef.ncense") <- clean_fastglm(cense.numerator)
      slot(weight.info, "coef.dcense") <- clean_fastglm(cense.denominator)
    }
  return(weight.info)
}
