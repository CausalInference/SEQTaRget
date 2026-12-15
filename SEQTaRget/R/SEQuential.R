#' @title SEQuential trial emulation
#' @description `SEQuential` is an all-in-one API to SEQuential analysis, returning a SEQoutput object of results. More specific examples can be found on pages at <https://causalinference.github.io/SEQTaRget/>
#' 
#' @details Implementation of sequential trial emulation for the analysis of observational databases. 
#' The SEQuential software accommodates time-varying treatments and confounders, as well as binary 
#' and failure time outcomes. `SEQuential` allows to compare both static and dynamic strategies, 
#' can be used to estimate observational analogs of intention-to-treat 
#' and per-protocol effects, and can adjust for potential selection bias induced by losses-to-follow-up.
#'
#' @param data data.frame or data.table, will perform expansion according to arguments passed through the `options` argument
#' @param id.col String: column name of the id column
#' @param time.col String: column name of the time column
#' @param eligible.col String: column name of the eligibility column
#' @param treatment.col String: column name of the treatment column
#' @param outcome.col String: column name of the outcome column
#' @param time_varying.cols List: column names for time varying columns
#' @param fixed.cols List: column names for fixed columns. Numeric columns enter the models as a single term, so supply integer-coded categories (e.g. region 1-5) as factor or character columns
#' @param method String: method of analysis to perform; should be one of `"ITT"`, `"dose-response"`, or `"censoring"`
#' @param options List: optional list of parameters from [SEQopts()]
#' @param verbose Logical: if TRUE, cats progress to console, default is `TRUE`
#'
#' @import data.table
#' @importFrom methods is
#' @importFrom future plan
#' @importFrom stats complete.cases
#' 
#' @returns An S4 object of class SEQoutput. If `options = SEQopts(expand.only = TRUE)`, returns the expanded `data.table` directly, with analysis steps skipped.
#' @examples
#' \donttest{
#' data <- SEQdata
#'
#' # Intention-to-treat (ITT) effect: subjects are assigned to the treatment
#' # arm defined by their baseline treatment and followed regardless of any later
#' # treatment changes, so no weighting is required.
#' SEQuential(data, id.col = "ID",
#'            time.col = "time",
#'            eligible.col = "eligible",
#'            treatment.col = "tx_init",
#'            outcome.col = "outcome",
#'            time_varying.cols = c("N", "L", "P"),
#'            fixed.cols = "sex",
#'            method = "ITT",
#'            options = SEQopts())
#'
#' # Per-protocol effect via artificial censoring: subjects are censored when they
#' # deviate from their assigned strategy, and inverse-probability-of-censoring
#' # weights adjust for the resulting selection bias. The denominator models the
#' # probability of remaining uncensored given the time-varying confounders, while
#' # the numerator uses only the baseline covariates to stabilize the weights (so
#' # the two formulas must differ - identical formulas give weights of 1).
#' SEQuential(data, id.col = "ID",
#'            time.col = "time",
#'            eligible.col = "eligible",
#'            treatment.col = "tx_init",
#'            outcome.col = "outcome",
#'            time_varying.cols = c("N", "L", "P"),
#'            fixed.cols = "sex",
#'            method = "censoring",
#'            options = SEQopts(weighted = TRUE,
#'                              numerator = "sex",
#'                              denominator = "N + L + P + sex"))
#'
#' # End-of-follow-up outcome: rather than a time-to-event, the outcome is read
#' # once per trial-period at follow-up time 12 and averaged within each baseline
#' # arm, weighted by the weight at that time. Trial-periods with no measurement
#' # at exactly 12 fall back to the nearest one within 12 +/- 3; any with none
#' # in that window are censored out of the average. Use end_of_fup.type =
#' # "continuous" for a continuous outcome, which is reported as a mean.
#' eof <- SEQuential(data, id.col = "ID",
#'                   time.col = "time",
#'                   eligible.col = "eligible",
#'                   treatment.col = "tx_init",
#'                   outcome.col = "outcome",
#'                   time_varying.cols = c("N", "L", "P"),
#'                   fixed.cols = "sex",
#'                   method = "ITT",
#'                   options = SEQopts(end_of_fup = TRUE,
#'                                     end_of_fup.time = 12,
#'                                     end_of_fup.type = "binary",
#'                                     end_of_fup.window = 3,
#'                                     bootstrap = TRUE,
#'                                     bootstrap.nboot = 5))
#' end_of_fup(eof)
#' }
#'
#' @export
SEQuential <- function(data, id.col, time.col, eligible.col, treatment.col, outcome.col, time_varying.cols = list(), fixed.cols = list(), method, options, verbose = TRUE) {
  # Immediate error checking =================================
  if (missing(data)) stop("Data was not supplied")
  if (missing(id.col)) stop("ID column name was not supplied")
  if (missing(time.col)) stop("Time column name was not supplied")
  if (missing(eligible.col)) stop("Eligibility column was not supplied")
  if (missing(treatment.col)) stop("Treatment column was not supplied")
  if (missing(outcome.col)) stop("Outcome column was not supplied")
  if (missing(method)) stop("Method of analysis was not supplied")
  if (!method %in% c("ITT", "dose-response", "censoring")) stop("Method ", method, "is unsupported. Supported methods are:
                                                               'dose-response', 'ITT', and 'censoring'")
  if (length(time_varying.cols) < 1) warning("Time varying columns were not supplied")
  if (length(fixed.cols) < 1) warning("Fixed columns were not supplied")
  overlap <- intersect(time_varying.cols, fixed.cols)
  if (length(overlap) > 0) stop("Column(s) supplied in both time_varying.cols and fixed.cols: ",
                                 paste(overlap, collapse = ", "))

  cols <- c(id.col, time.col, treatment.col, eligible.col, outcome.col, time_varying.cols, fixed.cols)
  missing.cols <- cols[!cols %in% names(data)]

  if (length(missing.cols) > 0) {
    stop(paste(missing.cols, collapse = ", "), " are missing from supplied data ")
  }
  
  # setDT() on a shallow copy (as.list()) leaves the caller's data.frame untouched; nothing
  # below modifies a column in place before the pruning subset, which copies
  if (!is.data.table(data)) data <- setDT(as.list(data))
  if (verbose) cat("\nFull dataset:", format(nrow(data), big.mark = ","), "observations,", ncol(data), "variables\n")
  time.start <- Sys.time()

  # Parameter Setup ==================================
  if (!is(options, "SEQopts")) stop("Options should be built from SEQopts()")
  time_varying.cols <- as.list(time_varying.cols)
  fixed.cols <- as.list(fixed.cols)

  params <- parameter.setter(data,
    DT = data.table(), id.col, time.col, eligible.col, outcome.col, treatment.col,
    as.list(time_varying.cols), as.list(fixed.cols),
    method, options, verbose
  )
  params <- parameter.simplifier(params)

  # Honor the user-requested data.table thread count for the duration of this
  # call. on.exit restores the previous global setting, covering normal returns,
  # the expand.only early return, and errors.
  old_dt_threads <- getDTthreads()
  setDTthreads(params@nthreads)
  on.exit(setDTthreads(old_dt_threads), add = TRUE)

  if (is.na(params@covariates)) params@covariates <- create.default.covariates(params)
  if (params@weighted && params@method != "ITT") {
    if (!params@weight.stabilized) {
      # No numerator model is fit; "1" is for display only
      if (!all(is.na(params@numerator))) warning("'numerator' is ignored when weight.stabilized = FALSE")
      params@numerator <- "1"
    } else if (all(is.na(params@numerator))) params@numerator <- create.default.weight.covariates(params, "numerator")
    if (all(is.na(params@denominator))) params@denominator <- create.default.weight.covariates(params, "denominator")
  }
  if (params@LTFU) {
    if (is.na(params@cense.numerator)) params@cense.numerator <- create.default.LTFU.covariates(params, "numerator")
    if (is.na(params@cense.denominator)) params@cense.denominator <- create.default.LTFU.covariates(params, "denominator")
  }
  if (!is.na(params@visit)) {
    # Visit uses the same params as LTFU unless otherwise specified
    if (is.na(params@visit.numerator)) params@visit.numerator <- create.default.LTFU.covariates(params, "numerator")
    if (is.na(params@visit.denominator)) params@visit.denominator <- create.default.LTFU.covariates(params, "denominator")
  }

  # Parallel Setup ==================================
  # Restore the caller's future plan on exit, including on error, which also stops the workers
  if (params@parallel) {
    old_plan <- plan("multisession", workers = params@ncores, gc = TRUE)
    on.exit(plan(old_plan), add = TRUE)
  }
  
  # Data Checking ====================================
  needed <- c(params@id, params@time, params@eligible, params@treatment, params@outcome,
              unlist(params@time_varying), unlist(params@fixed),
              params@cense, params@cense.eligible, params@compevent, params@visit,
              params@deviation.col, unlist(params@excused.cols), unlist(params@deviation.excused_cols),
              unlist(params@weight.eligible_cols), params@subgroup)
  needed <- unique(needed[!is.na(needed)])
  missing.needed <- needed[!needed %in% names(data)]
  if (length(missing.needed) > 0) stop("Column(s) referenced through options but missing from supplied data: ",
                                       paste(missing.needed, collapse = ", "))
  # Also retain columns referenced in user-supplied or default model formulas that
  # already exist pre-expansion (formulas may also reference expansion-derived
  # columns like followup, trial, or _bas counterparts, hence the intersect).
  formula.cols <- formula_vars(c(params@covariates, params@numerator, params@denominator,
                                 params@cense.numerator, params@cense.denominator,
                                 params@visit.numerator, params@visit.denominator))
  needed <- unique(c(needed, intersect(formula.cols, names(data))))

  pruned <- setdiff(names(data), needed)
  if (length(pruned) > 0) {
    if (verbose) cat("\nNon-required columns provided, pruning for efficiency\n") else
      warning("\nNon-required columns provided and pruned for efficiency\n")
  }
  # Subsetting always copies, so every in-place edit below (ordering, time repair,
  # factor conversion, diagnostic columns) applies to SEQuential's own copy and
  # never modifies the caller's data.table.
  data <- data[, needed, with = FALSE]
  setorderv(data, c(id.col, time.col))
  if (length(pruned) > 0 && verbose) cat("\nPruned\n")

  # end_of_fup: NA outcome = "not measured at this time"; all other columns must be complete
  na.check.cols <- setdiff(names(data), if (params@end_of_fup) params@outcome else character(0))
  if (nrow(data[!complete.cases(data[, na.check.cols, with = FALSE])]) > 0)
    stop("Data contains NA values, please fix before modeling",
         if (params@end_of_fup) " ('end_of_fup' permits missing values in the outcome column only)" else "")
  # Continuous end_of_fup outcomes are averaged, not modelled, so non-binary is expected
  if (!params@hazard && !(params@end_of_fup && params@end_of_fup.type == "continuous")) {
    outcome_vals <- unique(data[[params@outcome]])
    outcome_vals <- outcome_vals[!is.na(outcome_vals)]
    if (!all(outcome_vals %in% c(0L, 1L))) {
      offending <- setdiff(outcome_vals, c(0L, 1L))
      # Cap the listing - a continuous column can hold thousands of distinct values
      shown <- paste(utils::head(offending, 10L), collapse = ", ")
      if (length(offending) > 10L) shown <- paste0(shown, ", ... (", length(offending), " distinct values)")
      stop("'", outcome.col, "' must be binary (0/1) for ", method, " analysis but contains values: ", shown,
           if (params@end_of_fup) "\n  For an outcome that is not 0/1, set 'end_of_fup.type = \"continuous\"' in SEQopts()" else "")
    }
  }
  dup_check <- data[, .N, by = c(id.col, time.col)]
  dup_check <- dup_check[dup_check$N > 1L, ]
  if (nrow(dup_check) > 0L) stop("Data contains duplicate ", id.col, "/", time.col, " combinations for ",
                                  length(unique(dup_check[[id.col]])), " subject(s). Each subject must have exactly one row per time point")
  elig_vals <- unique(data[[params@eligible]])
  if (!all(elig_vals %in% c(0L, 1L))) stop("'", eligible.col, "' must be binary (0/1) but contains values: ",
                                            paste(setdiff(elig_vals, c(0L, 1L)), collapse = ", "))
  if (!is.na(params@cense.eligible)) {
    cense_elig_vals <- unique(data[[params@cense.eligible]])
    if (!all(cense_elig_vals %in% c(0L, 1L))) stop("'", params@cense.eligible, "' (cense.eligible) must be binary (0/1) but contains values: ",
                                                    paste(setdiff(cense_elig_vals, c(0L, 1L)), collapse = ", "))
  }
  weight_elig_cols_active <- unlist(params@weight.eligible_cols)[!is.na(unlist(params@weight.eligible_cols))]
  for (col in weight_elig_cols_active) {
    col_vals <- unique(data[[col]])
    if (!all(col_vals %in% c(0L, 1L))) stop("'", col, "' in weight.eligible_cols must be binary (0/1) but contains values: ",
                                             paste(setdiff(col_vals, c(0L, 1L)), collapse = ", "))
  }
  excused_cols_active <- unlist(params@excused.cols)[!is.na(unlist(params@excused.cols))]
  for (col in excused_cols_active) {
    col_vals <- unique(data[[col]])
    if (!all(col_vals %in% c(0L, 1L))) stop("'", col, "' in excused.cols must be binary (0/1) but contains values: ",
                                             paste(setdiff(col_vals, c(0L, 1L)), collapse = ", "))
    col_switches <- data[, sum(abs(diff(get(col)))), by = eval(params@id)]
    if (any(col_switches$V1 > 1L)) stop("'", col, "' in excused.cols must transition at most once per subject, ",
                                         "but ", sum(col_switches$V1 > 1L), " subject(s) have multiple switches")
  }
  if (params@multinomial && length(params@treat.level) < 2L) stop("'treat.level' must have at least 2 values for multinomial analysis")
  if (!params@multinomial && length(params@treat.level) != 2L) stop("'treat.level' must have exactly 2 values for non-multinomial analysis but ", length(params@treat.level), " were supplied")
  missing_levels <- setdiff(unlist(params@treat.level), unique(data[[params@treatment]]))
  if (length(missing_levels) > 0L) stop("treat.level value(s) not found in '", treatment.col, "': ",
                                         paste(missing_levels, collapse = ", "))
  time_check <- data[, max(get(params@time)) > (.N - 1L), by = eval(params@id)]
  if (any(time_check$V1)) {
    if (verbose) cat("\nNon zero-indexed time identified. Attempting Repair...\n")
    data[, (params@time) := seq(0L, .N - 1L), by = eval(params@id)]
    if (verbose) cat("\nRepaired\n") else warning("\nNon zero-indexed time identified, Repair attempted and succeeded\n")
  }

  # Use the pruned/checked/repaired data for everything downstream (expansion and
  # weight models). params@data captured the caller's original object at
  # construction time, before any of the checks above were applied.
  params@data <- data

  # If max elig has been reached, remove future rows. This trim feeds the
  # diagnostics below only (switch tables, verbose counts): rows after the last
  # eligible row are deliberately kept in params@data because they contribute
  # follow-up periods to trials enrolled earlier, and trials cannot start from
  # them anyway (SEQexpand drops trials with an ineligible baseline).
  keep_rows <- data[, .I[seq_len(max(which(get(eligible.col) == 1L), 0L))], by = c(id.col)]$V1
  data <- data[keep_rows]

  # Expansion ==================================================
  if (params@verbose) cat("\nOriginal dataset (eligible subjects):", format(nrow(data), big.mark = ","), "observations,", ncol(data), "variables\n")
  if (params@verbose) cat("\nExpanding Data...\n")
  if (params@multinomial) params@data[!get(params@treatment) %in% params@treat.level, eval(params@eligible) := 0]
  params@DT <- factorize(SEQexpand(params), params)
  # The weights and analysis read a follow-up excuse from the column the expansion built
  if (params@method == "censoring" && !params@expand.only) {
    fup <- which(!is.na(params@excused.followup))
    params@excused.cols[fup] <- as.list(excused_followup_col(fup))
  }
  params@data <- factorize(params@data, params)
  
  if (params@verbose) cat("\nExpansion Successful\n")
  if (params@verbose) cat("\nFinal analysis dataset:", format(nrow(params@DT), big.mark = ","), "observations,", ncol(params@DT), "variables\n")

  # Early return if user only wants the expanded dataset =======
  if (params@expand.only) {
    if (params@verbose) cat("\nexpand.only = TRUE: returning expanded data.table and skipping analysis\n")
    return(params@DT)
  }

  # Each arm needs trials starting on its treatment to be compared
  tx_bas <- paste0(params@treatment, params@indicator.baseline)
  missing_arms <- setdiff(as.character(unlist(params@treat.level)), as.character(unique(params@DT[[tx_bas]])))
  if (length(missing_arms) > 0L) {
    stop("No trials in the expanded data start on treatment level(s) ", paste(missing_arms, collapse = ", "),
         " of '", treatment.col, "', so the arms cannot be compared",
         if (params@selection.first_trial) ". With 'selection.first_trial = TRUE' only each ID's first eligible trial is kept" else "")
  }

  if (params@verbose) cat("\nMoving forward with", params@method, "analysis\n")

  # Bake fixed knots into every ns(x, df = N) term so the basis is identical at fit and prediction
  # time; outcome-model terms use the expanded data, weight-model terms the data they are fit on
  params@covariates <- bake_spline_knots(params@covariates, params@DT)
  if (params@weighted) {
    weight.data <- if (params@weight.preexpansion) params@data else params@DT
    for (nm in c("numerator", "denominator", "cense.numerator", "cense.denominator",
                 "visit.numerator", "visit.denominator")) {
      slot(params, nm) <- bake_spline_knots(slot(params, nm), weight.data)
    }
  }

  # Switch Diagnostics (Censoring) =============================
  if (method == "censoring") {
    if (!params@deviation) {
      switch.unique <- data[, 'switch' := (get(params@treatment) != shift(get(params@treatment), fill = get(params@treatment)[1])), by = eval(params@id)
                            ][, list(n = .N), by = "switch"]
    } else {
      data[, 'switch' := FALSE]
      for (i in seq_along(params@treat.level)) {
        conditional <- paste0(paste0(params@treatment), "==", params@treat.level[[i]],
                              " & ", params@deviation.col, params@deviation.conditions[[i]])
        
        data[eval(parse(text = conditional)), 'switch' := TRUE]
      }
      switch.unique <- data[, list(n = .N), by = "switch"]
    }
    switch.nonunique <- params@DT[, list(n = .N), by = "switch"]
    
    params@DT[, "switch" := NULL]
  } else switch.unique <- switch.nonunique <- NA

  # Model Dispersion ===========================================
  analytic <- internal.analysis(params)
  WDT <- analytic[[1]]$WDT

  # end_of_fup fits no outcome model; subgroup labels come from the eof estimates
  subgroups <- if (is.na(params@subgroup)) 1L else
    if (params@end_of_fup) names(analytic[[1]]$eof) else names(analytic[[1]]$model)
  n_subgroups <- length(subgroups)

  # Match per-subgroup results by name: a resample with no one from a subgroup has no entry
  # for it, so its slot is NULL. Positions are kept, as the survival/hazard bootstraps use them
  subgroup_results <- function(field, label) {
    out <- lapply(analytic, function(x) x[[field]][[label]])
    n_missing <- sum(vapply(out[-1], is.null, logical(1)))
    if (n_missing > 0) warning(n_missing, " of ", length(out) - 1L, " bootstrap resamples contain no one from subgroup ",
                               label, " and are left out of its confidence intervals", call. = FALSE)
    out
  }
  # With no usable resample for a subgroup, report it without a confidence interval
  subgroup_params <- function(models) {
    if (params@bootstrap && all(vapply(models[-1], is.null, logical(1)))) params@bootstrap <- FALSE
    params
  }
  survival.data <- survival.ce <- risk <- hazard <- outcome <- weights <- vector("list", n_subgroups)
  eof.data <- eof.comparison <- vector("list", n_subgroups)
  if (n_subgroups > 0) names(survival.data) <- names(survival.ce) <- names(risk) <- names(hazard) <- names(outcome) <- names(weights) <- names(eof.data) <- names(eof.comparison) <- subgroups
  if (params@end_of_fup) {
    if (params@verbose) cat("\nEstimating end-of-follow-up outcome at follow-up time", params@end_of_fup.time, "\n")
    for (i in seq_along(subgroups)) {
      label <- subgroups[[i]]
      eofs <- subgroup_results("eof", label)
      eof <- create.endoffup(full = eofs[[1]], boots = eofs[-1], params = params)
      eof.data[[label]] <- eof$eof.data
      eof.comparison[[label]] <- eof$eof.comparison
      weights[[label]] <- lapply(analytic, function(x) x$weighted_stats)
    }
  } else if (!params@hazard) {
    if (params@verbose) cat("\n", method, " model created successfully\n", sep = "")

    # Survival Information =======================================
    for (i in seq_along(subgroups)) {
      label <- subgroups[[i]]
      models <- subgroup_results("model", label)
      params_sg <- subgroup_params(models)

      if (params@km.curves) {
        if (params@verbose) {
          if (is.na(params@subgroup)) cat("\nCreating Survival curves\n") else cat("\nCreating Survival Curves for", label, "\n")
        }
        survival <- internal.survival(params_sg, models, label)
        survival.data[[label]] <- survival$data
        risk[[label]] <- create.risk(survival$data, params_sg, survival$boot_risks)
      }
      outcome[[label]] <- lapply(models, function(x) if (is.null(x)) NULL else clean_fastglm(x$model))
      if (!is.na(params@compevent)) survival.ce[[label]] <- lapply(models, function(x) if (is.null(x)) NULL else clean_fastglm(x$ce.model))
      weights[[label]] <- lapply(analytic, function(x) x$weighted_stats)
    }
  } else {
    # Initialize formula cache for hazard calculations
    formula_cache <- init_formula_cache(params)
    for (i in seq_along(subgroups)) {
      label <- subgroups[[i]]
      models <- subgroup_results("model", label)
      hazard[[label]] <- internal.hazard(models, subgroup_params(models), formula_cache, label)
      outcome[[label]] <- lapply(models, function(x) if (is.null(x)) NULL else clean_fastglm(x$model))
      if (!is.na(params@compevent)) survival.ce[[label]] <- lapply(models, function(x) if (is.null(x)) NULL else clean_fastglm(x$ce.model))
      weights[[label]] <- lapply(analytic, function(x) x$weighted_stats)
    }
  }
  eof.unique <- if (params@end_of_fup) analytic[[1]]$eof.counts$unique else NA
  eof.nonunique <- if (params@end_of_fup) analytic[[1]]$eof.counts$nonunique else NA
  # Mean/SD of the analysed measurements stands in for the (suppressed) outcome
  # count tables when the outcome is continuous
  eof.summary <- if (params@end_of_fup && params@end_of_fup.type == "continuous") analytic[[1]]$eof.counts$summary else NA
  rm(analytic)

  # Outcome tables count outcome == 1 rows - meaningless for a continuous outcome, so NA there
  continuous.outcome <- params@end_of_fup && params@end_of_fup.type == "continuous"
  outcome.unique  <- outcome.nonunique <- if (!continuous.outcome) vector("list", n_subgroups) else NA
  followup.unique <- followup.nonunique <- vector("list", n_subgroups)
  compevent.unique <- compevent.nonunique <- if (!is.na(params@compevent)) vector("list", n_subgroups) else NA
  if (n_subgroups > 0) {
    names(followup.unique) <- names(followup.nonunique) <- subgroups
    if (!continuous.outcome)
      names(outcome.unique) <- names(outcome.nonunique) <- subgroups
    if (!is.na(params@compevent))
      names(compevent.unique) <- names(compevent.nonunique) <- subgroups
  }
  filter <- sort(unique(data[[params@subgroup]]))
  for (i in seq_along(subgroups)) {
    label <- subgroups[[i]]
    if (!continuous.outcome) {
      outcome.unique[[label]] <- outcome.table(params, type = "unique", filter = filter[[i]])
      outcome.nonunique[[label]] <- outcome.table(params, type = "nonunique", filter = filter[[i]])
    }
    followup.unique[[label]] <- followup.table(params, type = "unique", filter = filter[[i]])
    followup.nonunique[[label]] <- followup.table(params, type = "nonunique", filter = filter[[i]])
    if (!is.na(params@compevent)) {
      compevent.unique[[label]] <- compevent.table(params, type = "unique", filter = filter[[i]])
      compevent.nonunique[[label]] <- compevent.table(params, type = "nonunique", filter = filter[[i]])
    }
  }

  # Output ======================================================
  info <- list(outcome.unique = outcome.unique,
               outcome.nonunique = outcome.nonunique,
               followup.unique = followup.unique,
               followup.nonunique = followup.nonunique,
               switch.unique = switch.unique,
               switch.nonunique = switch.nonunique,
               compevent.unique = compevent.unique,
               compevent.nonunique = compevent.nonunique,
               eof.unique = eof.unique,
               eof.nonunique = eof.nonunique,
               eof.summary = eof.summary)
  
  runtime <- format_time(round(as.numeric(difftime(Sys.time(), time.start, "secs")), 2))
  out <- prepare.output(params, WDT, outcome, weights, hazard, survival.data, survival.ce, risk, runtime, info,
                        eof.data, eof.comparison)

  if (params@verbose) cat("\nCompleted\n")
  return(out)
}
