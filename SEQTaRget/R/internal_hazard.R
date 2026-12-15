#' Generic function to format a dataset for hazard ratio calculation
#'
#' @keywords internal
#' @import data.table
#' @importFrom survival finegray coxph Surv coxph.fit agreg.fit coxph.control

internal.hazard <- function(model, params, cache, label = NA) {
  event <- NULL
  # A subgroup's model is applied to that subgroup's own members
  DT <- subgroup_rows(params@DT, params, label)
  tx_bas <- paste0(params@treatment, params@indicator.baseline)
  kept <- names(DT)[!names(DT) %in% c(paste0("followup", c("", params@indicator.squared)),
                                                    paste0(params@treatment, c("", params@indicator.baseline)),
                                                    "period", params@outcome)]
  
  # model and ce.model are the outcome and competing event models fit in internal.model()
  handler <- function(data, params, model, ce.model, cache) {
    trials <- data[, kept, with = FALSE]
    # Weight trials kept by selection.random by the inverse of their selection
    # probability, taken from the observed baseline treatment before each trial
    # is copied into every arm below
    sel_w <- selection_weight(data[[tx_bas]], params)
    if (!is.null(sel_w)) trials[, sel_w := sel_w]
    n_fup <- as.integer(params@followup.max) + 1L
    trials <- unique(trials, by = c(params@id, "trial"))
    n_tr <- nrow(trials)
    trials <- trials[rep(seq_len(n_tr), each = n_fup)
                     ][, "followup" := rep(seq_len(n_fup) - 1L, times = n_tr)
                       ][, paste0("followup", params@indicator.squared) := get("followup")^2]

    # Rows are ordered by trial then follow-up, so each simulated draw is a
    # matrix with one column per trial; each trial ends at its first event
    out_list <- vector("list", length(params@treat.level))
    for (i in seq_along(params@treat.level)) {
      set(trials, j = tx_bas, value = params@treat.level[[i]])
      if (!is.na(params@compevent) && params@compevent.model == "multinomial") {
        # One three-category draw per row: outcome, competing event or neither
        h <- softmax_hazards(inline.pred(model, newdata = trials, params, type = "outcome", cache = cache, link = TRUE),
                             inline.pred(ce.model, newdata = trials, params, case = "surv", cache = cache, link = TRUE))
        u <- runif(n_tr * n_fup)
        outcome <- as.integer(u < h$outcome)
        ce <- as.integer(!outcome & u < h$outcome + h$compevent)
        stop_at <- outcome == 1 | ce == 1
        rm(h, u)
      } else {
        # rbinom() errors on an NA success probability
        p <- inline.pred(model, newdata = trials, params, type = "outcome", cache = cache)
        if (anyNA(p)) p[is.na(p)] <- 0.5
        outcome <- rbinom(n_tr * n_fup, 1, p)
        stop_at <- outcome == 1
        if (!is.na(params@compevent)) {
          ce <- rbinom(n_tr * n_fup, 1, inline.pred(ce.model, newdata = trials, params, case = "surv", cache = cache))
          stop_at <- stop_at | ce == 1
        }
      }
      hit <- which(stop_at)
      col <- (hit - 1L) %/% n_fup + 1L
      first <- !duplicated(col)
      last <- seq_len(n_tr) * n_fup
      last[col[first]] <- hit[first]
      event <- as.numeric(outcome[last] == 1)
      if (!is.na(params@compevent)) event[ce[last] == 1] <- 2
      out_list[[i]] <- data.table(followup = (last - 1L) %% n_fup, event = event, tx = params@treat.level[[i]])
      if (!is.null(sel_w)) out_list[[i]][, sel_w := trials[["sel_w"]][last]]
    }
    rm(trials)
    data <- rbindlist(out_list)
    setnames(data, "tx", tx_bas)
    data[, event := factor(event, levels = c(0, 1, 2))]
    rm(out_list)

    if (!is.na(params@compevent)) {
      # Fine-Gray subdistribution data, then a counting-process Cox fit via the
      # C fitter directly (agreg.fit) on a prebuilt design matrix, skipping the
      # model.frame/model.matrix rebuild that coxph() repeats on every bootstrap
      # iteration (~8x faster on this step, identical coefficient). finegray()
      # still runs each iteration as the simulated outcomes differ.
      hr.data <- finegray(Surv(followup, event) ~ ., data, etype = 1)
      x <- matrix(as.double(hr.data[[tx_bas]]), ncol = 1L, dimnames = list(NULL, tx_bas))
      y <- Surv(as.double(hr.data[["fgstart"]]), as.double(hr.data[["fgstop"]]),
                hr.data[["fgstatus"]])
      hr.res <- agreg.fit(x, y, strata = NULL, offset = NULL, init = 0,
                          control = coxph.control(),
                          weights = if (is.null(sel_w)) hr.data[["fgwt"]] else hr.data[["fgwt"]] * hr.data[["sel_w"]],
                          method = "efron", rownames = NULL)
      # Cause-specific: the competing event censors the outcome
      x <- matrix(as.double(data[[tx_bas]]), ncol = 1L, dimnames = list(NULL, tx_bas))
      cs <- coxph.fit(x, Surv(as.double(data[["followup"]]), data[["event"]] == 1), strata = NULL, offset = NULL,
                      init = 0, control = coxph.control(), weights = if (is.null(sel_w)) NULL else data[["sel_w"]],
                      method = "efron", rownames = NULL)
      return(unname(c(hr.res$coefficients, cs$coefficients)))
    } else {
      # Univariate Cox: build the one-column design matrix and call the C fitter
      # directly, skipping the model.frame/model.matrix rebuild that coxph()
      # repeats on every bootstrap iteration (~7x faster, identical coefficient).
      x <- matrix(as.double(data[[tx_bas]]), ncol = 1L, dimnames = list(NULL, tx_bas))
      y <- Surv(as.double(data[["followup"]]), data[["event"]] == 1)
      hr.res <- coxph.fit(x, y, strata = NULL, offset = NULL, init = 0,
                          control = coxph.control(), weights = if (is.null(sel_w)) NULL else data[["sel_w"]],
                          method = "efron", rownames = NULL)
    }
    unname(hr.res$coefficients)  # Return log hazard ratio for bootstrap monitoring
  }
  # One log hazard ratio, or the Fine-Gray and cause-specific ones with a competing event
  hr_table <- function(est, ci) {
    out <- cbind(exp(est), ci)
    colnames(out) <- c("Hazard ratio", "LCI", "UCI")
    if (is.na(params@compevent)) return(out[1, ])
    rownames(out) <- c("Fine-Gray", "Cause-specific")
    out
  }
  k <- if (is.na(params@compevent)) 1L else 2L
  na_out <- hr_table(rep(NA_real_, k), matrix(NA_real_, k, 2))
  set.seed(params@seed)
  full <- handler(DT, params, model[[1]]$model, model[[1]]$ce.model, cache)
  if (all(is.na(full))) return(na_out)

  bootstrap <- if (params@bootstrap) {
    UIDs <- unique(params@DT[[params@id]])
    lnID <- length(UIDs)

    # Key the data for efficient bootstrap resampling
    if (!identical(key(DT), params@id)) setkeyv(DT, params@id)

    # Unique-ID maker for bootstrap copies: without relabeling, the handler's
    # by-(id, trial) grouping collapses the identical copies of any subject
    # drawn more than once, silently dropping resampling multiplicity from the
    # bootstrap and understating the CI width.
    make_id <- bootstrap_id_relabeler(UIDs, round(params@bootstrap.sample * lnID))

    # Helper for efficient keyed bootstrap sampling
    bootstrap_hazard_sample <- function(DT, params, UIDs, lnID) {
      n_sample <- round(params@bootstrap.sample * lnID)
      id_lookup <- data.table(
        orig_id = sample(UIDs, n_sample, replace = TRUE),
        boot_idx = seq_len(n_sample)
      )

      # Single keyed join instead of N separate filters
      # IDs are drawn from everyone, as in internal.analysis; nomatch drops other subgroups
      RMDT <- DT[id_lookup, on = setNames("orig_id", params@id), allow.cartesian = TRUE, nomatch = NULL
                 ][, (params@id) := make_id(get(params@id), boot_idx)
                   ][, boot_idx := NULL]
      return(RMDT)
    }

    # model[[1]] is the full-data fit; bootstrap fits live at model[[2]] onwards,
    # where model[[x + 1]] was fit (in internal.analysis) on the resample drawn
    # under seed + x, matching the resample drawn here.
    if (params@parallel) {
      old_threads <- getDTthreads()
      setDTthreads(1)
      on.exit(setDTthreads(old_threads), add = TRUE)
      out <- future_lapply(1:params@bootstrap.nboot, function(x) {
        if (is.null(model[[x + 1]])) return(rep(NA_real_, k))
        RMDT <- bootstrap_hazard_sample(DT, params, UIDs, lnID)
        handler(RMDT, params, model[[x + 1]]$model, model[[x + 1]]$ce.model, cache)
      }, future.seed = if (length(params@seed) > 1) params@seed[1] else params@seed)
    } else {
      out <- lapply(1:params@bootstrap.nboot, function(x) {
        if (is.null(model[[x + 1]])) return(rep(NA_real_, k))
        set.seed(params@seed + x)
        RMDT <- bootstrap_hazard_sample(DT, params, UIDs, lnID)
        handler(RMDT, params, model[[x + 1]]$model, model[[x + 1]]$ce.model, cache)
      })
    }
  }
  if (params@bootstrap) {
    bootstrap <- do.call(rbind, bootstrap)  # log hazard ratios, one row per bootstrap sample
    bootstrap <- rescale_boot(bootstrap, matrix(full, nrow(bootstrap), k, byrow = TRUE), params)
    if (all(is.na(bootstrap))) return(na_out)

    # Calculate CI on log scale, then exponentiate
    ci <- t(vapply(seq_len(k), function(j) {
      b <- bootstrap[, j]
      if (params@bootstrap.CI_method == "se") {
        z <- qnorm(1 - (1 - params@bootstrap.CI)/2)
        se <- sd(b, na.rm = TRUE)
        exp(sort(c(full[j] + z*se, full[j] - z*se), decreasing = FALSE))
      } else unname(exp(quantile(b, probs = c((1 - params@bootstrap.CI)/2, 1 - (1 - params@bootstrap.CI)/2), na.rm = TRUE)))
    }, numeric(2)))
  } else {
    ci <- matrix(NA_real_, k, 2)
  }
  hr_table(full, ci)
}
