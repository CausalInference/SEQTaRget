#' Internal function for creating survival curves
#'
#' @import data.table future future.apply
#' @importFrom stats setNames ave
#'
#' @keywords internal
internal.survival <- function(params, outcome, label = NA) {
  SE <- NULL
  # Variable pre-definition ===================================
    . <- variable <- NULL
    ce <- followup <- followup_sq <- se <- trial <- NULL
    row_id <- surv_accum <- ce_accum <- inc_accum <- p_surv <- p_ce <- p_inc <- p_free <- NULL
    value <- i.value <- NULL
    tx_bas <- paste0(params@treatment, params@indicator.baseline)

    # Initialize formula cache
    formula_cache <- init_formula_cache(params)

    # model and ce.model are the outcome and competing event models fit in internal.model()
    handler <- function(DT, params, model, ce.model, cache) {
      DT <- DT[!is.na(get(params@outcome)), ]
      if (params@multinomial) {
        DT <- DT[get(params@treatment) %in% params@treat.level, ]
      }

      # Only keep columns needed for prediction to minimize memory during replication
      fup_sq_col <- paste0("followup", params@indicator.squared)
      dose_sq_col <- paste0("dose", params@indicator.squared)
      pred_cols <- unique(c(cache$covariates$cols, tx_bas))
      pred_cols <- pred_cols[!pred_cols %in% c("followup", fup_sq_col, "dose", dose_sq_col)]
      base_DT <- DT[, pred_cols, with = FALSE]
      n_base <- nrow(base_DT)
      # Standardize over the trials before selection.random: weight the kept
      # trials by the inverse of their selection probability (NULL: unweighted)
      sel_w <- selection_weight(base_DT[[tx_bas]], params)
      wmean <- if (is.null(sel_w)) function(x, w) mean(x) else function(x, w) sum(x * w) / sum(w)

      out_list <- vector("list", length(params@treat.level))
      for (i in seq_along(params@treat.level)) {
        surv <- paste0("surv_", params@treat.level[[i]])
        inc <- paste0("inc_", params@treat.level[[i]])
        risk <- paste0("risk_", params@treat.level[[i]])

        # Vectorised predictions across all followup steps at once
        n_fup <- params@survival.max + 1L
        fup_seq <- 0L:as.integer(params@survival.max)

        pred_all <- base_DT[rep(seq_len(n_base), each = n_fup)]
        pred_all[, `:=`(followup = rep(fup_seq, times = n_base),
                        row_id = rep(seq_len(n_base), each = n_fup))]
        # In j below, `sel_w` is this column when weighted, else the NULL local
        if (!is.null(sel_w)) pred_all[, sel_w := rep(sel_w, each = n_fup)]
        pred_all[, (fup_sq_col) := as.numeric(followup^2)]
        pred_all[, (tx_bas) := as.character(params@treat.level[[i]])]

        if (params@method == "dose-response" && i == 1) {
          pred_all[, c("dose", dose_sq_col) := list(FALSE, FALSE)]
        } else if (params@method == "dose-response" && i != 1) {
          pred_all[, c("dose", dose_sq_col) := list(as.numeric(followup), as.numeric(followup^2))]
        }

        pred_all[, p_surv := inline.pred(model, newdata = pred_all, params, case = "surv", cache = cache)]
        pred_all[, surv_accum := cumprod(1 - p_surv), by = row_id]

        if (!is.na(params@compevent)) {
          # p_ce is the hazard of the competing event and p_inc that of the outcome
          # with no competing event first; p_free is staying free of both
          if (params@compevent.model == "multinomial") {
            # surv above is still the outcome-only survival: plogis(eta_Y) = h_Y / (1 - h_D)
            h <- softmax_hazards(inline.pred(model, newdata = pred_all, params, case = "surv", cache = cache, link = TRUE),
                                 inline.pred(ce.model, newdata = pred_all, params, case = "surv", cache = cache, link = TRUE))
            pred_all[, `:=`(p_inc = h$outcome, p_ce = h$compevent)]
            pred_all[, p_free := 1 - p_inc - p_ce]
            rm(h)
          } else {
            pred_all[, p_ce := inline.pred(ce.model, newdata = pred_all, params, case = "surv", cache = cache)]
            pred_all[, `:=`(p_inc = p_surv * (1 - p_ce), p_free = (1 - p_surv) * (1 - p_ce))]
          }
          # An outcome in interval k needs the subject free of both events through
          # interval k - 1, so the event-free survival is lagged by one interval
          pred_all[, ce_accum := shift(cumprod(p_free), fill = 1), by = row_id]
          pred_all[, inc_accum := cumsum(p_inc * ce_accum), by = row_id]
          result_dt <- pred_all[, list(surv_mean = wmean(surv_accum, sel_w), inc_mean = wmean(inc_accum, sel_w)), by = followup]
          setnames(result_dt, c("surv_mean", "inc_mean"), c(surv, inc))
        } else {
          result_dt <- pred_all[, list(surv_mean = wmean(surv_accum, sel_w)), by = followup]
          setnames(result_dt, "surv_mean", surv)
        }
        pred_all[, c("p_surv", "surv_accum") := NULL]  # Free intermediate columns before rm
        if (!is.na(params@compevent)) pred_all[, c("p_ce", "p_inc", "p_free", "ce_accum", "inc_accum") := NULL]
        rm(pred_all)

        fup0 <- data.table(followup = 0)[, (surv) := 1]
        if (!is.na(params@compevent)) fup0[, (inc) := 0]

        keep <- list("followup", inc, surv)
        kept <- intersect(keep, names(result_dt))

        # result_dt[k] = survival after completing interval k = S at time k+1.
        # Shift labels by +1 so followup=k means "after k intervals elapsed",
        # giving rows 0..survival.max+1 with the baseline row (followup=0, surv=1)
        # correctly placed and the final interval's estimate at followup=survival.max+1.
        result_dt[, followup := followup + 1L]
        out_list[[i]] <- rbind(fup0, result_dt[, c(unlist(kept)), with = FALSE]
                               )[, eval(risk) := 1 - get(surv)]
        rm(result_dt)
      }
      
      out <- melt(Reduce(function(x, y) merge(x, y, by = "followup"), out_list), id.vars = "followup")
      
      return(list(data = out))
    }

    # A subgroup's model is standardized over that subgroup's own members
    baseDT_main <- subgroup_rows(params@DT[get("followup") == 0, ], params, label)
    full <- handler(baseDT_main, params, outcome[[1]]$model, outcome[[1]]$ce.model, formula_cache)
    rm(baseDT_main)
    
    if (params@bootstrap) {
      UIDs <- unique(params@DT[[params@id]])
      lnID <- length(UIDs)
      
      # Pre-filter and key the data for efficient bootstrap resampling
      baseDT <- subgroup_rows(params@DT[get("followup") == 0, ], params, label)
      if (!identical(key(baseDT), params@id)) setkeyv(baseDT, params@id)
      
      # Helper for efficient keyed bootstrap sampling
      bootstrap_survival_sample <- function(baseDT, params, UIDs, lnID) {
        n_sample <- round(params@bootstrap.sample * lnID)
        id_lookup <- data.table(
          orig_id = sample(UIDs, n_sample, replace = TRUE),
          boot_idx = seq_len(n_sample)
        )
        
        # IDs are drawn from everyone, as in internal.analysis(), so the resample matches the model's;
        # nomatch drops other subgroups. No ID relabeling: handler() has no by-ID grouping
        RMDT <- baseDT[id_lookup, on = setNames("orig_id", params@id), allow.cartesian = TRUE, nomatch = NULL
                       ][, boot_idx := NULL]
        return(RMDT)
      }
      
      if (params@parallel) {
        old_threads <- getDTthreads()
        setDTthreads(1)
        on.exit(setDTthreads(old_threads), add = TRUE)

        result <- future_lapply(2:(params@bootstrap.nboot + 1), function(x) {
          if (is.null(outcome[[x]])) return(NULL)
          RMDT <- bootstrap_survival_sample(baseDT, params, UIDs, lnID)
          out <- handler(RMDT, params, outcome[[x]]$model, outcome[[x]]$ce.model, formula_cache)
          rm(RMDT)
          return(out)
        }, future.seed = if (length(params@seed) > 1) params@seed[1] else params@seed)
      } else {
        result <- lapply(2:(params@bootstrap.nboot + 1), function(x) {
          # outcome[[x]] was fit (in internal.analysis) on the resample drawn under
          # seed + (x - 1); reuse that seed so the standardization population here
          # is the same resample the model was trained on.
          if (is.null(outcome[[x]])) return(NULL)
          set.seed(params@seed + x - 1L)
          RMDT <- bootstrap_survival_sample(baseDT, params, UIDs, lnID)
          out <- handler(RMDT, params, outcome[[x]]$model, outcome[[x]]$ce.model, formula_cache)
          rm(RMDT)
          return(out)
        })
      }
      rm(baseDT)
      # Resamples with no outcome model for this subgroup (see SEQuential)
      result <- Filter(Negate(is.null), result)
      data <- lapply(seq_along(result), function(x) result[[x]]$data)
      rm(result)

      # Bind all iterations once; reuse for SE, quantile, and paired RD/RR computation
      data_all <- rbindlist(lapply(seq_along(data), function(i) {
        data[[i]][, boot_idx := i]
      }))
      rm(data)

      # Per-iteration risks at the requested follow-up times for paired RD/RR CI
      # computation in create.risk(). Snap requested times to the follow-up grid.
      # Taken before the rescaling below: create.risk() rescales the RD and the
      # log RR themselves.
      var_type <- if (any(grepl("^inc_", data_all[["variable"]]))) "^inc_" else "^risk_"
      report_times <- resolve_risk_times(full$data[["followup"]], params@risk.times)
      boot_risks <- data_all[variable %like% var_type
                             ][, variable := as.character(variable)
                               ][followup %in% report_times
                                 ][, .(variable, boot_idx, followup, value)]

      # Rescale to the full sample size (m-out-of-n bootstrap) for the SE and
      # percentile CI of each curve
      data_all[full$data, on = c("followup", "variable"), value := rescale_boot(value, i.value, params)]
      DT.se <- data_all[, list(SE = sd(value)), by = c("followup", "variable")]

      if (params@bootstrap.CI_method == "se") {
        z <- qnorm(1 - (1 - params@bootstrap.CI)/2)
        rm(data_all)
        surv <- full$data[DT.se, on = c("followup", "variable")
                          ][, `:=` (LCI = pmax(0, value - z*SE), UCI = pmin(1, value + z*SE))]
      } else {
        DT.q <- data_all[, list(LCI = quantile(value, (1 - params@bootstrap.CI)/2),
                                UCI = quantile(value, 1 - (1 - params@bootstrap.CI)/2)),
                         by = c("followup", "variable")]
        rm(data_all)
        surv <- full$data[DT.se, on = c("followup", "variable")
                          ][DT.q, on = c("followup", "variable")]
      }
    } else {
      surv <- full$data
      boot_risks <- NULL
    }
  out <- list(data = surv,
              boot_risks = boot_risks)
  return(out)
}
