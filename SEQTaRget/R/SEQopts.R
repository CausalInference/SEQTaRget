#' Parameter Builder for SEQuential Model and Estimates
#'
#' @param bootstrap Logical: defines if `SEQuential()` should run bootstrapping, default is `FALSE`
#' @param bootstrap.CI Numeric: defines the confidence interval after bootstrapping, default is `0.95` (95% CI)
#' @param bootstrap.CI_method Character: selects which way to calculate bootstraps confidence intervals (`"se"`, `"percentile"`), default is `"se"`
#' @param bootstrap.nboot Integer: number of bootstraps, default is `100`
#' @param bootstrap.sample Numeric: proportion of subjects drawn (with replacement) in each bootstrap resample, should be in (0, 1\], default is `0.8`. Values below `1` give an m-out-of-n bootstrap, which is faster on large data; the bootstrap estimates are rescaled by `sqrt(bootstrap.sample)` around the full-data estimate (ratios on the log scale) so that standard errors and confidence intervals refer to the full sample size
#' @param cense String: column name for additional censoring variable, e.g. loss-to-follow-up
#' @param cense.denominator String: censoring denominator covariates to the right hand side of a formula object
#' @param cense.eligible String: column name for indicator column defining which rows to use for censoring model
#' @param cense.numerator String: censoring numerator covariates to the right hand side of a formula object
#' @param compevent String: column name for competing event indicator
#' @param compevent.model String: how the outcome and competing event are modelled when `compevent` is set. `"binomial"` (default) fits a pooled logistic model for each event on the same rows; `"multinomial"` fits a multinomial pooled logistic model for the three-level event (none, outcome, competing event), the discrete-time analogue of Aalen-Johansen, as two baseline-category logits. A row with both events counts as a competing event
#' @param covariates String: covariates to the right hand side of a formula object
#' @param data.return Logical: whether to return the expanded dataframe with weighting information, default is `FALSE`
#' @param denominator String or character vector: denominator covariates to the right hand side of a formula object. A single string fits the same model in every treatment arm. A vector with one formula per \code{treat.level} (in \code{treat.level} order) fits a separate denominator model, with its own covariates, in each arm; this is only supported for post-expansion weights (\code{weight.preexpansion = FALSE})
#' @param deviation Logical: create switch based on deviation from column \code{deviation.col}, default is `FALSE`
#' @param deviation.col Character: column name for deviation
#' @param deviation.conditions Character list: RHS evaluations of the same length as \code{treat.levels}
#' @param deviation.excused Logical: whether deviations should be excused by \code{deviation.excused_cols}, default is `FALSE`
#' @param deviation.excused_cols Character list: excused columns for deviation switches, one per \code{treat.level} in the same order; column i excuses deviations by people following \code{treat.level[[i]]}
#' @param end_of_fup Logical: estimate an end-of-follow-up outcome - one measured at a single follow-up time rather than as a time-to-event - instead of fitting a survival outcome model, default is `FALSE`. The estimate is the weighted average of the outcome within each baseline treatment arm, weighted by the period-trial-specific weight at the time the outcome is taken. Incompatible with \code{km.curves} and \code{hazard}
#' @param end_of_fup.time Numeric: the follow-up time `k` (in follow-up periods since trial enrollment) at which the end-of-follow-up outcome is evaluated. Required when \code{end_of_fup = TRUE}
#' @param end_of_fup.type String: type of end-of-follow-up outcome, either `'binary'` (the default, giving the weighted proportion in each arm) or `'continuous'` (giving the weighted mean)
#' @param end_of_fup.window Numeric: half-width of the window used when a trial-period has no outcome measurement at exactly \code{end_of_fup.time}, default is `0` (no window). Those trial-periods fall back to the measurement nearest to `k` within `[k - window, k + window]` (ties, i.e. measurements equally far either side of `k`, are broken toward the later measurement, so that at least `k` of follow-up has elapsed); any with no measurement anywhere in the window are censored, i.e. excluded from the average
#' @param expand.batch_size Integer: number of IDs expanded at a time. The expansion works one batch of IDs at a time and stacks the results, which gives the same expanded data while keeping the memory used by the expansion to that of one batch. `Inf` expands every ID at once. Default `NA` chooses batches of about one million expanded rows
#' @param expand.only Logical: if `TRUE`, [SEQuential()] returns the expanded `data.table` immediately after expansion and skips weighting, outcome modelling and survival/risk steps. Useful when you only need the expanded dataset (e.g. to inspect or store separately). Default is `FALSE`
#' @param excused Logical: in the case of censoring, whether there is an excused condition, default is `FALSE`
#' @param excused.cols List: column names for treatment switch excuses, one per \code{treat.level} in the same order; column i excuses a switch away from \code{treat.level[[i]]} (e.g. \code{excusedZero = 1} excuses a switch from 0 to 1)
#' @param excused.followup Numeric: follow-up times, one per `treat.level` in the same order; a switch away from `treat.level[[i]]` is excused from follow-up `excused.followup[i]` onwards, e.g. `c(NA, 6)` excuses stopping treatment from 6 periods after starting. `NA` (default) sets no follow-up excuse for that level. Combines with `excused.cols`, needs `method = "censoring"` and, when weighted, `weight.preexpansion = FALSE`
#' @param fastglm.control List: named list of further arguments passed to [fastglm::fastglm()], e.g. `list(maxit = 25L, tol = 1e-7)`, default is `NULL`. Ignored when `glm.package = "parglm"`
#' @param fastglm.method Integer: decomposition method for fastglm (`0L`-column-pivoted QR, `1L`-unpivoted QR, `2L`-LLT Cholesky, `3L`-LDLT Cholesky, `4L`-full-pivoted QR, `5L`-Bidiagonal Divide and Conquer SVD), default is `2L`
#' @param followup.class Logical: treat followup as a class, e.g. expands every time to it's own indicator column, default is `FALSE`
#' @param followup.include Logical: whether or not to include 'followup' and 'followup_squared' in the outcome model, default is `TRUE`
#' @param followup.max Numeric: maximum time to expand about, default is `Inf` (no maximum)
#' @param followup.min Numeric: minimum follow-up time since trial enrollment to include, must be non-negative, default is `0`
#' @param followup.spline Logical: treat followup as a natural cubic spline (`splines::ns()`), default is `FALSE`
#' @param followup.spline.df Integer: degrees of freedom passed to `splines::ns()` when `followup.spline = TRUE`. With `df = k`, `ns()` places `k - 1` interior knots at quantiles of `followup`. Must be `>= 1`; `df = 1` is equivalent to a linear term and is generally not what you want. Default is `4` (3 interior knots).
#' @param glm.package Character: package to use for fitting GLMs, either `"fastglm"` (default) or `"parglm"`. When `"parglm"` is selected the `nthreads` option controls the number of threads passed to `parglm::parglm.fit()`. For most realistic SEQTaRget workloads (expanded datasets up to approximately a few million rows) `"fastglm"` is faster; `"parglm"` may help only on substantially larger datasets where the parallel chunking outweighs its setup overhead. Note that when `bootstrap = TRUE` only the main fit uses `"parglm"`: the bootstrap refits always use `"fastglm"`, warm-started from the main fit's coefficients, which is faster per resample than parglm's per-fit thread setup.
#' @param hazard Logical: hazard error calculation instead of survival estimation, default is `FALSE`
#' @param indicator.baseline String: identifier for baseline variables in \code{covariates, numerator, denominator} - intended as an override
#' @param indicator.squared String: identifier for squared variables in \code{covariates, numerator, denominator} - intended as an override
#' @param km.curves Logical: Kaplan-Meier survival curve creation and data return, default is `FALSE`
#' @param multinomial Logical: whether to expect multilevel treatment values, default is `FALSE`
#' @param ncores Integer: number of cores to use in parallel processing, default is one less than system max, see [parallelly::availableCores()]
#' @param nthreads Integer: number of threads to use for data.table processing, default is [data.table::getDTthreads()]
#' @param numerator String or character vector: numerator covariates to the right hand side of a formula object. A single string fits the same model in every treatment arm. A vector with one formula per \code{treat.level} (in \code{treat.level} order) fits a separate numerator model, with its own covariates, in each arm; this is only supported for post-expansion weights (\code{weight.preexpansion = FALSE})
#' @param parallel Logical: define if the SEQuential process is run in parallel, default is `FALSE`. Only the bootstrap resamples run in parallel, so this has no effect unless `bootstrap = TRUE`; the previous `future` plan is restored on exit
#' @param parglm.control A control object from [parglm::parglm.control()] to pass to `parglm::parglm.fit()`. Only used when `glm.package = "parglm"`. Defaults to `parglm::parglm.control(method = "FAST")`. If you encounter a `chol(): decomposition failed` error (e.g. with near-singular model matrices on large datasets), pass `parglm.control = parglm::parglm.control(method = "LAPACK")` to use the more numerically stable QR decomposition instead, or switch to using the fastglm backend.
#' @param plot.colors Character: Colors for output plot if \code{km.curves = TRUE}, defaulted to ggplot2 defaults
#' @param plot.labels Character: Color labels for output plot if \code{km.curves = TRUE} in order e.g. \code{c("risk.0", "risk.1")}
#' @param plot.subtitle Character: Subtitle for output plot if \code{km.curves = TRUE}
#' @param plot.title Character: Title for output plot if \code{km.curves = TRUE}
#' @param plot.type Character: Type of plot to create if \code{km.curves = TRUE}, available options are `'survival'` (the default), `'risk'`, and `'inc'` (in the case of censoring)
#' @param risk.times Numeric vector: follow-up times (in the data's follow-up units) at which to report risk difference and risk ratio when \code{km.curves = TRUE}. Each requested time is snapped to the latest available follow-up at or before it. The final follow-up time is always included; because the follow-up grid is zero-indexed (\code{followup} runs \code{0:survival.max}), this final time is \code{survival.max + 1}, so e.g. \code{survival.max = 120} reports a row at 121. Default `NA` reports only the final follow-up time.
#' @param seed Integer: starting seed; the default `NULL` draws a single random integer when `SEQopts()` is called, so set this explicitly for reproducible bootstrap results
#' @param selection.first_trial Logical: selects only the first eligible trial in the expanded dataset, default `FALSE`
#' @param selection.prob Numeric: proportion of the trials starting on the first treatment level in \code{treat.level} to keep when \code{selection.random = TRUE}, should be in (0, 1\], default is `0.8`
#' @param selection.random Logical: randomly subsample the trials starting on the first treatment level in \code{treat.level} (e.g. the untreated), keeping a proportion \code{selection.prob} of them, sampled without replacement, and all other trials. This reduces computation. The models are fit on the kept trials unweighted - selection depends only on baseline treatment, which the outcome model conditions on - while the risks and hazard ratios are standardized with the kept trials of the first level weighted by `1 / selection.prob`, so they refer to all trials. Selection is made once, from `seed`; bootstrap confidence intervals, which resample subjects from the kept trials, include the variability it adds. Ignored when \code{selection.first_trial = TRUE}, default `FALSE`
#' @param subgroup Character: Column name to stratify outcome models on
#' @param survival.max Numeric: maximum time for survival curves, default is `Inf` (no maximum)
#' @param treat.level List: treatment levels to compare, default is `c(0, 1)`
#' @param trial.include Logical: whether or not to include 'trial' and 'trial_squared' in the outcome model, default is `TRUE`
#' @param visit String: column name for visit indicator variable, e.g. `"visit"`
#' @param visit.denominator String: visit denominator covariates to the right hand side of a formula object
#' @param visit.numerator String: visit numerator covariates to the right hand side of a formula object
#' @param weight.eligible_cols List: list of column names for indicator columns defining which weights are eligible for weight models - in order of \code{treat.level}
#' @param weight.lower Numeric: IPCW weights truncated at this lower bound, must be non-negative, default is `0`. Truncation is applied only to the weights used to fit the outcome model; the weights reported in \code{weight.statistics} and in the returned data (when \code{data.return = TRUE}) are the untruncated values.
#' @param weight.lag_condition Logical: whether weights should be conditioned on treatment lag value, default `TRUE`
#' @param weight.p99 Logical: forces weight truncation at 1st and 99th percentile weights, will override provided \code{weight.upper} and \code{weight.lower}. The percentiles are taken from the untruncated weight distribution (as reported in \code{weight.statistics}), and as with \code{weight.lower}/\code{weight.upper} the truncation affects only the weights used to fit the outcome model.
#' @param weight.preexpansion Logical: whether weighting should be done on pre-expanded data, default `TRUE`
#' @param weight.stabilized Logical: use stabilized IP weights, default is `TRUE`. `FALSE` fits no numerator models, so the treatment weights are cumulative products of `1 / denominator` and any `numerator` is ignored; LTFU and visit weights keep their numerators
#' @param weight.spline Logical: model time in the default weight models with a natural cubic spline (`splines::ns()`) instead of a quadratic, default is `FALSE`. This makes the baseline hazard of treatment (and of censoring, for the `cense` and `visit` models) a flexible function of time rather than one that can only rise or flatten off. The terms replaced are `trial`/`trial_sq` and `followup`/`followup_sq` when `weight.preexpansion = FALSE`, and the time column and its square when `weight.preexpansion = TRUE`. Ignored for weight models whose formula is supplied through \code{numerator}, \code{denominator}, \code{cense.numerator}, \code{cense.denominator}, \code{visit.numerator} or \code{visit.denominator} - write `ns()` terms into those formulas directly for finer control (e.g. a spline in `followup` only). Knots of any `ns(x, df = N)` term are fixed from the full data before fitting, so the basis is the same at fit and prediction time and across bootstrap resamples
#' @param weight.spline.df Integer: degrees of freedom passed to `splines::ns()` when `weight.spline = TRUE`. With `df = k`, `ns()` places `k - 1` interior knots at quantiles of the term. Must be `>= 1`; `df = 1` is equivalent to a linear term and is generally not what you want. Default is `4` (3 interior knots)
#' @param weight.upper Numeric: weights truncated at upper end at this weight, default is `Inf`. As with \code{weight.lower}, truncation affects only the weights used to fit the outcome model, not those reported in \code{weight.statistics} or the returned data.
#' @param weighted Logical: whether or not to perform weighted analysis, default is `FALSE`
#' @returns An object of class 'SEQopts'
#' @export
#' @importFrom parallelly availableCores
#' @import data.table
SEQopts <- function(bootstrap = FALSE, bootstrap.nboot = 100, bootstrap.sample = 0.8, bootstrap.CI = 0.95, bootstrap.CI_method = "se",
                    cense = NA, cense.denominator = NA, cense.eligible = NA, cense.numerator = NA,
                    compevent = NA, compevent.model = "binomial", covariates = NA, data.return = FALSE, denominator = NA,
                    deviation = FALSE, deviation.col = NA, deviation.conditions = c(NA, NA), deviation.excused = FALSE, deviation.excused_cols = c(NA, NA),
                    end_of_fup = FALSE, end_of_fup.time = NA, end_of_fup.type = "binary", end_of_fup.window = 0,
                    excused = FALSE, excused.cols = c(NA, NA), excused.followup = c(NA, NA), expand.batch_size = NA, expand.only = FALSE, fastglm.control = NULL, fastglm.method = 2L,
                    followup.class = FALSE, followup.include = TRUE, followup.max = Inf, followup.min = 0, followup.spline = FALSE, followup.spline.df = 4L,
                    glm.package = "fastglm",
                    hazard = FALSE, indicator.baseline = "_bas", indicator.squared = "_sq",
                    km.curves = FALSE, multinomial = FALSE, ncores = availableCores(omit = 1L), nthreads = getDTthreads(),
                    numerator = NA, parallel = FALSE, parglm.control = NULL, plot.colors = c("#F8766D", "#00BFC4", "#555555"), plot.labels = NA, plot.subtitle = NA, plot.title = NA, plot.type = "survival",
                    risk.times = NA,
                    seed = NULL, selection.first_trial = FALSE, selection.prob = 0.8, selection.random = FALSE, subgroup = NA, survival.max = Inf,
                    treat.level = c(0, 1), trial.include = TRUE,
                    visit = NA, visit.denominator = NA, visit.numerator = NA,
                    weight.eligible_cols = c(),
                    weight.lower = 0, weight.lag_condition = TRUE, weight.p99 = FALSE, weight.preexpansion = TRUE,
                    weight.spline = FALSE, weight.spline.df = 4L, weight.stabilized = TRUE, weight.upper = Inf, weighted = FALSE) {
  # Standardization =============================================================
  parallel <- as.logical(parallel)
  nthreads <- as.integer(nthreads)
  ncores <- as.integer(ncores)
  bootstrap <- as.logical(bootstrap)
  bootstrap.nboot <- as.integer(bootstrap.nboot)
  # Default seed: a single random integer. Storing .Random.seed here (as
  # previously) is not a random seed: set.seed() silently uses only its first
  # element, the RNG kind code, which is constant - so every unseeded run drew
  # identical bootstrap resamples. The bound leaves headroom for seed + nboot
  # arithmetic in the serial bootstrap paths without integer overflow.
  seed <- if (is.null(seed)) sample.int(1e8L, 1L) else as.integer(seed)
  followup.min <- as.numeric(followup.min)
  followup.max <- as.numeric(followup.max)
  survival.max <- as.numeric(survival.max)
  weight.lower <- as.numeric(weight.lower)
  weight.upper <- as.numeric(weight.upper)
  weight.eligible_cols <- as.list(weight.eligible_cols)
  
  # Temporarily disabling deviation - work in progress method
  if (deviation) stop("Deviation is currently under further development and is currently not suitable for analysis.
                      We apologize for this inconvenience")
  deviation.col <- as.character(deviation.col)
  deviation.conditions <- as.list(deviation.conditions)
  deviation.excused_cols <- as.list(deviation.excused_cols)

  hazard <- as.logical(hazard)
  
  subgroup <- as.character(subgroup)

  selection.prob <- as.numeric(selection.prob)
  selection.random <- as.logical(selection.random)

  trial.include <- as.logical(trial.include)
  followup.include <- as.logical(followup.include)

  covariates <- gsub("\\s", "", covariates)
  numerator <- gsub("\\s", "", numerator)
  denominator <- gsub("\\s", "", denominator)
  cense.numerator <- gsub("\\s", "", cense.numerator)
  cense.denominator <- gsub("\\s", "", cense.denominator)
  visit.numerator <- gsub("\\s", "", visit.numerator)
  visit.denominator <- gsub("\\s", "", visit.denominator)

  # Non-scalar formula arguments fail confusingly several frames downstream (is.na()/`||`), so reject
  # them here; only numerator/denominator may be vectors, validated later in parameter.simplifier()
  for (nm in c("covariates", "cense.numerator", "cense.denominator",
               "visit.numerator", "visit.denominator")) {
    if (length(get(nm)) != 1L)
      stop("'", nm, "' must be a single formula string, or NA, but a value of length ",
           length(get(nm)), " was supplied")
  }
  for (nm in c("numerator", "denominator")) {
    if (length(get(nm)) < 1L)
      stop("'", nm, "' must be a single formula string, NA, or one formula per 'treat.level', ",
           "but a zero-length value was supplied")
  }

  weighted <- as.logical(weighted)
  weight.preexpansion <- as.logical(weight.preexpansion)
  weight.stabilized <- as.logical(weight.stabilized)
  weight.spline <- as.logical(weight.spline)
  weight.spline.df <- as.integer(weight.spline.df)
  if (length(weight.spline.df) != 1L || is.na(weight.spline.df) || weight.spline.df < 1L)
    stop("'weight.spline.df' must be a single integer >= 1")
  if (weight.spline && weight.spline.df < 3L)
    warning("'weight.spline.df' < 3 will not give a meaningfully non-linear basis; consider df >= 3")

  excused <- as.logical(excused)
  excused.cols <- as.list(excused.cols)
  excused.followup <- unlist(excused.followup)
  if (length(excused.followup) == 0L || !(is.numeric(excused.followup) || all(is.na(excused.followup))) ||
      any(excused.followup < 0, na.rm = TRUE))
    stop("'excused.followup' must be non-negative follow-up times or NA")
  excused.followup <- as.numeric(excused.followup)

  cense <- as.character(cense)
  cense.eligible <- as.character(cense.eligible)
  compevent <- as.character(compevent)
  compevent.model <- match.arg(compevent.model, c("binomial", "multinomial"))
  treat.level <- as.list(treat.level)
  visit <- as.character(visit)
  
  indicator.baseline <- as.character(indicator.baseline)
  indicator.squared <- as.character(indicator.squared)

  fastglm.method <- as.integer(fastglm.method)
  if (!fastglm.method %in% 0L:5L) stop("'fastglm.method' must be one of 0 (column-pivoted QR), 1 (unpivoted QR), 2 (LLT Cholesky), 3 (LDLT Cholesky), 4 (full-pivoted QR), or 5 (Bidiagonal Divide and Conquer SVD)")

  reserved <- c("x", "y", "family", "weights", "start", "method")
  if (!is.null(fastglm.control) && (!is.list(fastglm.control) || is.null(names(fastglm.control)) || any(names(fastglm.control) == "")))
    stop("'fastglm.control' must be NULL or a named list of arguments to fastglm::fastglm()")
  if (any(names(fastglm.control) %in% reserved))
    stop("'fastglm.control' cannot set ", paste(intersect(names(fastglm.control), reserved), collapse = ", "),
         "; use 'fastglm.method' for the decomposition method")

  glm.package <- as.character(glm.package)
  if (!glm.package %in% c("fastglm", "parglm"))
    stop("'glm.package' must be one of \"fastglm\" or \"parglm\"")

  if (!is.null(parglm.control) && !is.list(parglm.control))
    stop("'parglm.control' must be NULL or an object from parglm::parglm.control()")

  followup.spline.df <- as.integer(followup.spline.df)
  if (length(followup.spline.df) != 1L || is.na(followup.spline.df) || followup.spline.df < 1L)
    stop("'followup.spline.df' must be a single integer >= 1")
  if (followup.spline && followup.spline.df < 3L)
    warning("'followup.spline.df' < 3 will not give a meaningfully non-linear basis; consider df >= 3")

  risk.times <- as.numeric(risk.times)
  if (!all(is.na(risk.times)) && any(risk.times < 0, na.rm = TRUE))
    stop("'risk.times' must be non-negative")

  end_of_fup <- as.logical(end_of_fup)
  end_of_fup.time <- as.numeric(end_of_fup.time)
  end_of_fup.type <- as.character(end_of_fup.type)
  end_of_fup.window <- as.numeric(end_of_fup.window)
  if (end_of_fup) {
    if (length(end_of_fup.time) != 1L || is.na(end_of_fup.time))
      stop("'end_of_fup.time' must be a single non-missing follow-up time when 'end_of_fup = TRUE'")
    if (end_of_fup.time < 0) stop("'end_of_fup.time' must be non-negative")
    if (!end_of_fup.type %in% c("binary", "continuous"))
      stop("'end_of_fup.type' must be one of \"binary\" or \"continuous\"")
    if (length(end_of_fup.window) != 1L || is.na(end_of_fup.window) || end_of_fup.window < 0)
      stop("'end_of_fup.window' must be a single non-negative number")
  }

  if (bootstrap.sample <= 0 || bootstrap.sample > 1) stop("'bootstrap.sample' must be in (0, 1]")
  if (bootstrap.CI <= 0 || bootstrap.CI >= 1) stop("'bootstrap.CI' must be in (0, 1)")
  if (bootstrap.nboot < 1L) stop("'bootstrap.nboot' must be a positive integer")

  if (selection.prob <= 0 || selection.prob > 1) stop("'selection.prob' must be in (0, 1]")

  expand.batch_size <- as.numeric(expand.batch_size)
  if (length(expand.batch_size) != 1L || (!is.na(expand.batch_size) && expand.batch_size < 1))
    stop("'expand.batch_size' must be NA or a single number of IDs of at least 1")

  if (!is.infinite(weight.lower) && weight.lower < 0)
    stop("'weight.lower' must be non-negative: IPCW weights are ratios of probabilities and cannot be negative")

  if (!is.infinite(weight.lower) && !is.infinite(weight.upper) && weight.lower >= weight.upper)
    stop("'weight.lower' must be less than 'weight.upper'")

  if (ncores < 1L) stop("'ncores' must be a positive integer")
  if (nthreads < 1L) stop("'nthreads' must be a positive integer")

  if (!is.infinite(followup.min) && followup.min < 0)
    stop("'followup.min' must be non-negative: follow-up time since trial enrollment cannot be negative")

  if (!is.infinite(followup.min) && !is.infinite(followup.max) && followup.min >= followup.max)
    stop("'followup.min' (", followup.min, ") must be less than 'followup.max' (", followup.max, ")")

  plot.title <- as.character(plot.title)
  plot.subtitle <- as.character(plot.subtitle)
  plot.labels <- as.character(plot.labels)
  plot.colors <- as.character(plot.colors)
  plot.type <- as.character(plot.type)


  new("SEQopts",
      deviation = deviation,
      deviation.col = deviation.col,
      deviation.excused = deviation.excused,
      deviation.excused_cols = deviation.excused_cols,
      deviation.conditions = deviation.conditions,
      parallel = parallel,
      nthreads = nthreads,
      ncores = ncores,
      bootstrap = bootstrap,
      bootstrap.nboot = bootstrap.nboot,
      bootstrap.sample = bootstrap.sample,
      bootstrap.CI = bootstrap.CI,
      bootstrap.CI_method = bootstrap.CI_method,
      seed = seed,
      followup.min = followup.min,
      followup.max = followup.max,
      survival.max = survival.max,
      risk.times = risk.times,
      end_of_fup = end_of_fup,
      end_of_fup.time = end_of_fup.time,
      end_of_fup.type = end_of_fup.type,
      end_of_fup.window = end_of_fup.window,
      trial.include = trial.include,
      followup.include = followup.include,
      weighted = weighted,
      weight.lower = weight.lower,
      weight.lag_condition = weight.lag_condition,
      weight.upper = weight.upper,
      weight.p99 = weight.p99,
      weight.preexpansion = weight.preexpansion,
      weight.stabilized = weight.stabilized,
      weight.spline = weight.spline,
      weight.spline.df = weight.spline.df,
      excused = excused,
      cense = cense,
      compevent = compevent,
      compevent.model = compevent.model,
      cense.eligible = cense.eligible,
      excused.cols = excused.cols,
      excused.followup = excused.followup,
      km.curves = km.curves,
      covariates = covariates,
      numerator = numerator,
      denominator = denominator,
      indicator.baseline = indicator.baseline,
      indicator.squared = indicator.squared,
      fastglm.control = fastglm.control,
      fastglm.method = fastglm.method,
      glm.package = glm.package,
      parglm.control = parglm.control,
      treat.level = treat.level,
      multinomial = multinomial,
      hazard = hazard,
      weight.eligible_cols = weight.eligible_cols,
      followup.class = followup.class,
      followup.spline = followup.spline,
      followup.spline.df = followup.spline.df,
      plot.title = plot.title,
      plot.subtitle = plot.subtitle,
      plot.labels = plot.labels,
      plot.colors = plot.colors,
      plot.type = plot.type,
      subgroup = subgroup,
      data.return = data.return,
      expand.batch_size = expand.batch_size,
      expand.only = as.logical(expand.only),
      selection.first_trial = selection.first_trial,
      cense.denominator = cense.denominator,
      cense.numerator = cense.numerator,
      selection.prob = selection.prob,
      selection.random = selection.random,
      visit = visit,
      visit.numerator = visit.numerator,
      visit.denominator = visit.denominator
  )
}
