#' Parameter Helper
#'
#' @importFrom methods new
#' @keywords internal
parameter.setter <- function(data, DT,
                             id.col, time.col, eligible.col, outcome.col, treatment.col,
                             time_varying.cols, fixed.cols, method,
                             opts, verbose) {
  new("SEQparams",
    data = data,
    DT = DT,
    id = id.col,
    time = time.col,
    eligible = eligible.col,
    outcome = outcome.col,
    treatment = treatment.col,
    time_varying = time_varying.cols,
    fixed = fixed.cols,
    method = method,
    verbose = verbose,
    parallel = opts@parallel,
    nthreads = opts@nthreads,
    ncores = opts@ncores,
    bootstrap.nboot = opts@bootstrap.nboot,
    bootstrap = opts@bootstrap,
    bootstrap.sample = opts@bootstrap.sample,
    bootstrap.CI = opts@bootstrap.CI,
    bootstrap.CI_method = opts@bootstrap.CI_method,
    seed = opts@seed,
    followup.include = opts@followup.include,
    trial.include = opts@trial.include,
    followup.min = opts@followup.min,
    followup.max = opts@followup.max,
    survival.max = opts@survival.max,
    risk.times = opts@risk.times,
    end_of_fup = opts@end_of_fup,
    end_of_fup.time = opts@end_of_fup.time,
    end_of_fup.type = opts@end_of_fup.type,
    end_of_fup.window = opts@end_of_fup.window,
    weighted = opts@weighted,
    weight.preexpansion = opts@weight.preexpansion,
    weight.stabilized = opts@weight.stabilized,
    weight.spline = opts@weight.spline,
    weight.spline.df = opts@weight.spline.df,
    excused = opts@excused,
    cense = opts@cense,
    hazard = opts@hazard,
    compevent = opts@compevent,
    compevent.model = opts@compevent.model,
    cense.eligible = opts@cense.eligible,
    excused.cols = opts@excused.cols,
    excused.followup = opts@excused.followup,
    covariates = opts@covariates,
    numerator = opts@numerator,
    denominator = opts@denominator,
    cense.numerator = opts@cense.numerator,
    cense.denominator = opts@cense.denominator,
    km.curves = opts@km.curves,
    indicator.baseline = opts@indicator.baseline,
    indicator.squared = opts@indicator.squared,
    fastglm.control = opts@fastglm.control,
    fastglm.method = opts@fastglm.method,
    glm.package = opts@glm.package,
    parglm.control = opts@parglm.control,
    multinomial = opts@multinomial,
    treat.level = opts@treat.level,
    followup.class = opts@followup.class,
    followup.spline = opts@followup.spline,
    followup.spline.df = opts@followup.spline.df,
    weight.eligible_cols = opts@weight.eligible_cols,
    plot.type = opts@plot.type,
    plot.title = opts@plot.title,
    plot.subtitle = opts@plot.subtitle,
    plot.labels = opts@plot.labels,
    plot.colors = opts@plot.colors,
    subgroup = opts@subgroup,
    data.return = opts@data.return,
    expand.only = opts@expand.only,
    expand.batch_size = opts@expand.batch_size,
    weight.lag_condition = opts@weight.lag_condition,
    weight.lower = opts@weight.lower,
    weight.upper = opts@weight.upper,
    weight.p99 = opts@weight.p99,
    selection.first_trial = opts@selection.first_trial,
    selection.prob = opts@selection.prob,
    selection.random = opts@selection.random,
    deviation = opts@deviation,
    deviation.excused = opts@deviation.excused,
    deviation.col = opts@deviation.col,
    deviation.conditions = opts@deviation.conditions,
    deviation.excused_cols = opts@deviation.excused_cols,
    visit = opts@visit,
    visit.denominator = opts@visit.denominator,
    visit.numerator = opts@visit.numerator
  )
}

#' Simplifies parameters down for later use
#'
#' @keywords internal
parameter.simplifier <- function(params) {
  if (!params@bootstrap) {
    params@bootstrap.nboot <- 1L
    params@bootstrap.sample <- 1
    params@parallel <- FALSE
  }
  
  if (!is.na(params@subgroup) && !params@subgroup %in% params@fixed) stop("subgroup not found in provided fixed cols")
  
  # Resolve the Inf defaults before comparing, so that leaving survival.max at
  # its Inf default while setting followup.max does not trigger the warning, and
  # a finite survival.max is checked against the data-derived followup.max.
  if (is.infinite(params@followup.max)) params@followup.max <- max(params@data[[params@time]])
  if (!is.infinite(params@survival.max) && params@survival.max > params@followup.max) {
    warning("Maximum followup for survival curves cannot be greater than the maximum for followup")
    params@survival.max <- params@followup.max
  }
  if (is.infinite(params@survival.max)) params@survival.max <- params@followup.max

  # Fail fast on out-of-range risk.times before any expensive computation. The
  # survival grid runs to survival.max + 1, so that is the largest reportable time.
  if (!all(is.na(params@risk.times))) {
    bad <- params@risk.times[!is.na(params@risk.times) & params@risk.times > params@survival.max + 1]
    if (length(bad) > 0) stop("'risk.times' value(s) exceed the maximum follow-up (", params@survival.max + 1, "): ",
                              paste(bad, collapse = ", "))
  }

  has_excuse_fup <- any(!is.na(params@excused.followup))
  if (has_excuse_fup) {
    if (params@method != "censoring") stop("'excused.followup' needs method = \"censoring\"")
    if (params@deviation) stop("'excused.followup' excuses treatment switches and cannot be combined with 'deviation'")
    if (params@weighted && params@weight.preexpansion)
      stop("'excused.followup' needs post-expansion weights (weight.preexpansion = FALSE), as follow-up only exists after expansion")
    if (length(params@excused.followup) > length(params@treat.level))
      stop("'excused.followup' has more values than 'treat.level'")
  }
  params@excused.followup <- as.numeric(equalizer(params@excused.followup, params@treat.level))
  if (allNA(params@excused.cols) && !has_excuse_fup && params@excused && params@method == "censoring") {
    warning("No excused variables provided for excused censoring, automatically changed to excused = FALSE")
    params@excused <- FALSE
  }
  if ((!allNA(params@excused.cols) || has_excuse_fup) && !params@excused) {
    warning("Excused variables given, but excused was set to FALSE, automatically changed to excused = TRUE")
    params@excused <- TRUE
  }
  
  params@excused.cols <- equalizer(params@excused.cols, params@treat.level)
  if (params@deviation) if (length(params@deviation.conditions) != length(params@treat.level)) stop("Deviation conditions should encompass all treatment levels")
  params@deviation.excused_cols <- equalizer(params@deviation.excused_cols, params@treat.level)
  params@weight.eligible_cols <- equalizer(params@weight.eligible_cols, params@treat.level)

  # End-of-follow-up outcomes replace the survival outcome model with a direct
  # weighted average at a single follow-up time, so the survival-based outputs
  # have no meaning here and the requested time must lie inside the expansion.
  if (params@end_of_fup) {
    if (params@km.curves || params@hazard)
      stop("'end_of_fup' is not compatible with 'km.curves' or 'hazard': an end-of-follow-up outcome is evaluated at a single time, so there is no survival curve or hazard to estimate")
    if (params@method == "dose-response")
      stop("'end_of_fup' is not supported for the dose-response method")
    if (!is.na(params@compevent))
      stop("'end_of_fup' is not compatible with 'compevent': competing events are a survival-outcome concept")
    upper <- params@end_of_fup.time + params@end_of_fup.window
    if (upper > params@followup.max)
      stop("'end_of_fup.time' plus 'end_of_fup.window' (", upper, ") exceeds the maximum follow-up (", params@followup.max, "); widen 'followup.max' or narrow the window")
    if (params@end_of_fup.time - params@end_of_fup.window < params@followup.min)
      stop("'end_of_fup.time' minus 'end_of_fup.window' (", params@end_of_fup.time - params@end_of_fup.window, ") is below the minimum follow-up (", params@followup.min, ")")
  }

  if (params@km.curves && params@hazard) stop("Kaplan-Meier Curves and Hazard Ratio or Robust Standard Errors are not compatible. Please select one.")
  if (sum(params@followup.include, params@followup.class, params@followup.spline) > 1) stop("followup.include, followup.class, and followup.spline are exclusive. Please select one")

  if (!is.na(params@cense)) {
    params@LTFU <- TRUE
    params@weighted <- TRUE
  }

  if (params@compevent.model != "binomial" && is.na(params@compevent))
    warning("'compevent.model' has no effect without 'compevent'")

  if (!params@weight.stabilized && (!params@weighted || params@method == "ITT"))
    warning("'weight.stabilized = FALSE' only affects the treatment weights of a weighted, non-ITT analysis and has no effect here")

  if (params@method == "ITT" && params@weighted && !params@LTFU && is.na(params@visit)) {
    warning("Without LTFU or Visit, weighted ITT model is not supported, automatically changed to weighted = FALSE")
    params@weighted <- FALSE
  }

  # Per-treatment-level weight models: 'numerator'/'denominator' may be a
  # character vector with one formula per treat.level (in treat.level order),
  # fitting a separate model per level. Only supported for weights estimated
  # on the post-expansion data.
  for (nm in c("numerator", "denominator")) {
    covs <- slot(params, nm)
    if (length(covs) > 1L) {
      if (anyNA(covs)) stop("Per-treatment-level '", nm, "' formulas contain NA; supply one formula per treatment level")
      if (!params@weighted || params@method == "ITT") stop("Per-treatment-level '", nm, "' models require a weighted, non-ITT analysis")
      if (params@weight.preexpansion) stop("Per-treatment-level '", nm, "' models are only supported for post-expansion weights (weight.preexpansion = FALSE)")
      if (length(covs) != length(params@treat.level)) stop("'", nm, "' must be a single formula or one per treatment level (", length(params@treat.level), " expected, in 'treat.level' order) but ", length(covs), " were supplied")
    }
  }

  if (params@weighted && params@method != "ITT" &&
      length(params@numerator) == length(params@denominator) &&
      all(!is.na(params@numerator)) && all(!is.na(params@denominator)) &&
      any(params@numerator == params@denominator)) {
    same <- unique(params@numerator[params@numerator == params@denominator])
    warning("Numerator and denominator weight models use identical covariates ('", paste(same, collapse = "', '"),
            "'); the stabilized weights will all equal 1 (i.e., no weighting). The denominator should ",
            "typically include the time-varying confounders that the numerator omits - check for a typo in either or both of 'numerator' and 'denominator'.")
  }
  if (params@followup.class && params@followup.spline) stop("Followup cannot be both a class and a spline, please select one.")
  if (!params@plot.type %in% c("survival", "risk", "inc")) stop("Supported plot types are 'survival', 'risk', and 'inc' (in the case of censoring), please select one.")
  
  if (params@multinomial && params@method == "dose-response") stop("Multinomial dose-response is not supported")
  
  if (params@excused && params@deviation.excused) stop("Must select either excused from deviation or excused from treatment swap")
  
  if (!params@bootstrap.CI_method %in% c("se", "percentile")) stop("Invalid confidence interval method defined")

  return(params)
}

#' Output constructor
#'
#' @importFrom methods new
#' @import data.table
#' @keywords internal
prepare.output <- function(params, WDT, outcome, weights, hazard, survival.data, survival.ce, risk, runtime, info,
                           eof.data = list(), eof.comparison = list()) {
  risk.comparison <- lapply(risk, \(x) x$risk.comparison)
  risk.data <- lapply(risk, \(x) x$risk.data)
  
  DT <- if (params@data.return) if (params@weighted) WDT else params@DT else data.table()
  params@DT <- params@data <- data.table()
  
  new("SEQoutput",
      params = params,
      DT = DT,
      outcome = paste0(params@outcome, "~", params@covariates),
      numerator = if (!params@weighted) NA_character_ else 
        if (!params@weight.preexpansion && (params@excused | params@deviation.excused)) paste0("censored", "~", params@numerator) else 
          paste0(params@treatment, "~", params@numerator),
      denominator = if (!params@weighted) NA_character_ else 
        if (!params@weight.preexpansion && (params@excused | params@deviation.excused)) paste0("censored", "~", params@denominator) else 
          paste0(params@treatment, "~", params@denominator),
      outcome.model = outcome,
      hazard = if (!params@hazard) list() else hazard,
      weight.statistics = weights,
      survival.curve = list(),
      survival.data = if (!params@km.curves) list() else survival.data,
      risk.comparison = if (!params@km.curves) list() else risk.comparison,
      risk.data = if (!params@km.curves) list() else risk.data,
      eof.data = if (!params@end_of_fup) list() else eof.data,
      eof.comparison = if (!params@end_of_fup) list() else eof.comparison,
      time = runtime,
      info = info,
      ce.model = survival.ce
  )
}
