#' Fit a GLM using the package specified in params@glm.package
#' @param X model matrix
#' @param y response vector
#' @param family family object (e.g. quasibinomial())
#' @param weights optional prior weights vector
#' @param params SEQparams object
#' @importFrom fastglm fastglm
#' @importFrom parglm parglm.fit parglm.control
#' @importFrom stats binomial
#' @keywords internal
fit_glm <- function(X, y, family, weights = NULL, params, start = NULL) {
  check_design(X)
  if (!is.null(start) && length(start) != ncol(X)) start <- NULL
  # A warm start from a rank-deficient fit has NA for its aliased coefficients
  if (!is.null(start)) start <- alias_to_zero(start)
  if (params@glm.package == "fastglm") {
    # Symbols, not values, so the call stored in the fit stays small
    args <- list(quote(X), quote(y), family = quote(family), method = params@fastglm.method, start = quote(start))
    if (!is.null(weights)) args$weights <- quote(weights)
    do.call(fastglm, c(args, params@fastglm.control))
  } else {
    # parglm does not support quasi-likelihood families; substitute the
    # equivalent standard family (coefficients are identical, only dispersion differs)
    if (identical(family$family, "quasibinomial")) family <- binomial(link = family$link)
    ctrl <- if (is.null(params@parglm.control)) parglm.control(method = "FAST") else params@parglm.control
    ctrl$nthreads <- params@nthreads
    if (is.null(weights)) {
      parglm.fit(X, y, family = family, control = ctrl, start = start)
    } else {
      parglm.fit(X, y, family = family, weights = weights, control = ctrl, start = start)
    }
  }
}

#' Predict from a model fitted by fit_glm
#' @param model model object returned by fit_glm
#' @param X model matrix for prediction
#' @param type "response" or "link"
#' @keywords internal
predict_model <- function(model, X, type = "response") {
  # Aliased coefficients drop out of the prediction, as in predict.glm(); fastglm's
  # predict() instead returns NA wherever an aliased column is non-zero
  eta <- drop(as.matrix(X) %*% alias_to_zero(coef(model)))
  # A missing or infinite term makes eta non-finite, so X is only scanned then
  if (!is.finite(sum(eta))) check_design(X)
  if (type == "response") model$family$linkinv(eta) else eta
}

#' Set aliased (NA) coefficients of a rank-deficient fit to zero
#'
#' fastglm >= 0.1.3 and parglm report the coefficients of aliased columns as
#' \code{NA}; as a zero they drop out of predictions and warm starts
#' @param coefs coefficient vector
#' @keywords internal
alias_to_zero <- function(coefs) {
  coefs[is.na(coefs)] <- 0
  coefs
}

#' Helper Function to inline predict a fastglm object
#' @param model a fastglm object
#' @param newdata filler for a .SD from data.table
#' @param params parameter from SEQuential
#' @param type type of prediction
#' @param case case type: "default", "LTFU", "visit", "surv"
#' @param multi multinomial flag
#' @param target target level for multinomial
#' @param cache optional formula cache from init_formula_cache
#' @param link return the linear predictor rather than the probability
#'
#' @keywords internal

inline.pred <- function(model, newdata, params, type = NULL, case = "default", multi = FALSE, target = NULL, cache = NULL, link = FALSE) {
  is_outcome_pred <- case == "surv" || identical(type, "outcome")
  # Use cache if provided, otherwise fall back to parsing
  if (!is.null(cache)) {
    cached <- switch(
      case,
      "default" = switch(
        type,
        # Weight-model formulas may be per-treatment-level; `target` carries
        # the level being predicted (passed at every weight-prediction site).
        "numerator" = select_cached_level(cache$numerator, target, params),
        "denominator" = select_cached_level(cache$denominator, target, params),
        "outcome" = cache$covariates
      ),
      "LTFU" = switch(
        type,
        "numerator" = cache$cense_numerator,
        "denominator" = cache$cense_denominator
      ),
      "visit" = switch(
        type,
        "numerator" = cache$visit_numerator,
        "denominator" = cache$visit_denominator
      ),
      "surv" = cache$covariates
    )

    if (!is.null(cached)) {
      factor_cols <- if (params@followup.class && is_outcome_pred && "followup" %in% cached$cols)
        list(followup = 0L:max(params@DT$followup, na.rm = TRUE)) else NULL
      X <- fast_model_matrix(cached$formula, newdata, cached$cols, is_simple = cached$is_simple, factor_cols = factor_cols)
      pred <- if (!multi) predict_model(model, X, if (link) "link" else "response") else { check_design(X); multinomial.predict(model, X, target) }
      return(pred)
    }
  }

  # Fallback to original parsing (for backwards compatibility)
  select_level <- function(covs) {
    if (length(covs) <= 1L) covs else covs[[match(target, unlist(params@treat.level))]]
  }
  covs <- switch(
    case,
    "default" = switch(
      type,
      "numerator" = select_level(params@numerator),
      "denominator" = select_level(params@denominator),
      "outcome" = params@covariates
    ),
    "LTFU" = switch(
      type,
      "numerator" = params@cense.numerator,
      "denominator" = params@cense.denominator
    ),
    "visit" = switch(
      type,
      "numerator" = params@visit.numerator,
      "denominator" = params@visit.denominator
    ),
    "surv" = params@covariates
  )
  cols <- formula_vars(covs)
  pred_data <- newdata[, cols, with = FALSE]
  if (params@followup.class && is_outcome_pred && "followup" %in% cols) {
    fup_levels <- 0L:max(params@DT$followup, na.rm = TRUE)
    pred_data[, followup := factor(followup, levels = fup_levels)]
  }
  X <- design_matrix(as.formula(paste0("~", covs)), pred_data)

  pred <- if (!multi) predict_model(model, X, if (link) "link" else "response") else { check_design(X); multinomial.predict(model, X, target) }
  return(pred)
}

#' Helper function to prepare data for fastglm
#' @param weight data after undergoing preparation
#' @param params parameter from SEQuential
#' @param type type of model, e.g. d0 = "denominator"
#' @param model model number, e.g. d0 = "zero model"
#' @param case case
#' @param cache cache
#'
#' @keywords internal
# Refactored prepare.data - uses pre-computed cache
prepare.data_cached <- function(weight, params, type, model, case, cache) {
  
  # Get the right cached formula/cols based on case and type. For the default
  # (treatment weight) case the formula may be per-treatment-level; `model`
  # carries the level being fit.
  cached <- switch(
    case,
    "default" = select_cached_level(if (type == "numerator") cache$numerator else cache$denominator, model, params),
    "LTFU" = if (type == "numerator") cache$cense_numerator else cache$cense_denominator,
    "visit" = if (type == "numerator") cache$visit_numerator else cache$visit_denominator,
    "surv" = cache$covariates
  )
  
  if (is.null(cached)) {
    stop("Missing formula cache for case=", case, ", type=", type)
  }
  
  formula <- cached$formula
  cols <- cached$cols
  
  # ----- Case: default -----
  if (case == "default") {
    if (params@weight.lag_condition) {
      weight <- if (type == "numerator" && params@excused) {
        weight[get(cache$tx_bas) == model]
      } else {
        weight[tx_lag == model]
      }
    }
    
    if (type == "denominator" && !params@weight.preexpansion) {
      weight <- weight[followup != 0L]
    }
    
    if (params@excused) {
      target <- match(model, unlist(params@treat.level))
      excused_col <- params@excused.cols[[target]]
      if (!is.na(excused_col)) {
        weight <- weight[get(excused_col) == 0L]
      }
    }
    
    y <- if (!params@weight.preexpansion && (params@excused || params@deviation.excused)) {
      weight[["censored"]]
    } else {
      weight[[params@treatment]]
    }
    
    # ----- Case: LTFU -----
  } else if (case == "LTFU") {
    weight <- weight[!is.na(get(params@cense))]
    # Only compute squared column if not already present
    
    sq_col <- cache$time_sq_col
    if (!sq_col %in% names(weight)) {
      weight[, (sq_col) := get(params@time)^2]
    }
    y <- abs(weight[[params@cense]] - 1L)
    
    # ----- Case: visit -----
  } else if (case == "visit") {
    sq_col <- cache$time_sq_col
    if (!sq_col %in% names(weight)) {
      weight[, (sq_col) := get(params@time)^2]
    }
    y <- weight[[params@visit]]
    
    # ----- Case: surv -----
  } else if (case == "surv") {
    weight <- weight[!is.na(get(params@outcome))]
    y <- weight[[params@outcome]]
  }
  
  # ----- Build design matrix -----
  factor_cols <- if (params@followup.class && case == "surv" && "followup" %in% cols)
    list(followup = 0L:max(params@DT$followup, na.rm = TRUE)) else NULL
  X <- fast_model_matrix(formula, weight, cols, is_simple = cached$is_simple, factor_cols = factor_cols)
  return(list(y = y, X = X))
}

# Fast model matrix builder - avoids overhead for simple cases
fast_model_matrix <- function(formula, data, cols, is_simple = FALSE, factor_cols = NULL) {
  subset_data <- data[, ..cols]

  if (!is.null(factor_cols)) {
    for (nm in names(factor_cols)) {
      if (nm %in% names(subset_data) && !is.factor(subset_data[[nm]]))
        set(subset_data, j = nm, value = factor(subset_data[[nm]], levels = factor_cols[[nm]]))
    }
  }

  # Fast path for simple additive numeric-only models: no setDF needed
  if (isTRUE(is_simple) && all(vapply(subset_data, is.numeric, logical(1)))) {
    X <- as.matrix(subset_data)
    X <- cbind(Intercept = 1, X)
    return(X)
  }

  # Standard path: setDF in-place on the temp subset, then model.matrix
  X <- design_matrix(formula, setDF(subset_data))
  return(X)
}

#' Strip large components from a model object returned by fit_glm
#' @param model a model object (fastglm or parglm.fit)
#' @keywords internal
clean_fastglm <- function(model) {
  strip <- function(m) {
    m$x <- NULL
    m$y <- NULL
    m$model <- NULL
    m$fitted.values <- NULL
    m$residuals <- NULL
    m$linear.predictors <- NULL
    m$weights <- NULL
    m$prior.weights <- NULL
    m$qr <- NULL
    m$n <- NULL
    m
  }
  if (!is.null(model$models)) {
    model$models <- lapply(model$models, strip)
    return(model)
  }
  strip(model)
}

#' Model matrix that keeps every row
#'
#' \code{model.matrix()} ignores \code{na.action} and drops rows where a term is
#' \code{NA}, so the model frame is built explicitly to keep them for \code{check_design()}.
#'
#' @keywords internal
design_matrix <- function(formula, data) {
  model.matrix(formula, stats::model.frame(formula, data, na.action = stats::na.pass))
}

#' Stop, naming the terms, when a design matrix has missing or infinite values
#'
#' Covariates are checked complete on entry, so these come from a term such as
#' \code{log(x)} or \code{sqrt(x)} being undefined for some rows.
#'
#' @keywords internal
check_design <- function(X) {
  bad <- colnames(X)[colSums(!is.finite(X)) > 0L]
  if (length(bad) > 0L)
    stop("Model term(s) ", paste(bad, collapse = ", "), " produced missing or infinite values, ",
         "e.g. log() or sqrt() of a non-positive value; transform the variable so the term is defined for every row",
         call. = FALSE)
}

