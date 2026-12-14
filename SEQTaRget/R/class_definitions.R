#' An S4 class of user options to feed into the SEQuential processes and estimates
#' This class should match \code{SEQopts} in file \code{SEQopts.R}
#' @keywords internal
setClass("SEQopts",
  slots = c(
    deviation = "logical",
    deviation.col = "character",
    deviation.conditions = "list",
    deviation.excused = "logical",
    deviation.excused_cols = "list",
    parallel = "logical",
    nthreads = "numeric",
    ncores = "integer",
    bootstrap.nboot = "integer",
    bootstrap = "logical",
    bootstrap.sample = "numeric",
    bootstrap.CI_method = "character",
    bootstrap.CI = "numeric",
    seed = "integer",
    followup.min = "numeric",
    followup.max = "numeric",
    survival.max = "numeric",
    risk.times = "numeric",
    end_of_fup = "logical",
    end_of_fup.time = "numeric",
    end_of_fup.type = "character",
    end_of_fup.window = "numeric",
    trial.include = "logical",
    followup.include = "logical",
    weighted = "logical",
    weight.lower = "numeric",
    weight.upper = "numeric",
    weight.p99 = "logical",
    weight.eligible_cols = "list",
    weight.preexpansion = "logical",
    weight.stabilized = "logical",
    weight.spline = "logical",
    weight.spline.df = "integer",
    excused = "logical",
    hazard = "logical",
    selection.random = "logical",
    selection.prob = "numeric",
    selection.first_trial = "logical",
    cense = "character",
    cense.eligible = "character",
    excused.cols = "list",
    excused.followup = "numeric",
    LTFU = "logical",
    covariates = "character",
    numerator = "character",
    denominator = "character",
    cense.numerator = "character",
    cense.denominator = "character",
    km.curves = "logical",
    compevent = "character",
    compevent.model = "character",
    indicator.baseline = "character",
    indicator.squared = "character",
    fastglm.control = "ANY",
    fastglm.method = "integer",
    glm.package = "character",
    parglm.control = "ANY",
    multinomial = "logical",
    treat.level = "list",
    followup.class = "logical",
    followup.spline = "logical",
    followup.spline.df = "integer",
    plot.title = "character",
    plot.subtitle = "character",
    plot.labels = "character",
    plot.colors = "character",
    plot.type = "character",
    subgroup = "character",
    data.return = "logical",
    expand.only = "logical",
    expand.batch_size = "numeric",
    weight.lag_condition = "logical",
    visit = "character",
    visit.numerator = "character",
    visit.denominator = "character"
  ), prototype = list(
    deviation = FALSE,
    deviation.col = NA_character_,
    deviation.conditions = list(),
    deviation.excused = FALSE,
    deviation.excused_cols = list(),
    parallel = FALSE,
    nthreads = data.table::getDTthreads(),
    ncores = parallelly::availableCores(omit = 1L),
    bootstrap = FALSE,
    bootstrap.sample = 0.8,
    bootstrap.CI_method = "se",
    bootstrap.CI = 0.95,
    seed = 1636L,
    followup.min = 0,
    followup.max = Inf,
    survival.max = Inf,
    risk.times = NA_real_,
    end_of_fup = FALSE,
    end_of_fup.time = NA_real_,
    end_of_fup.type = "binary",
    end_of_fup.window = 0,
    trial.include = TRUE,
    followup.include = TRUE,
    weighted = FALSE,
    weight.lower = 0,
    weight.upper = Inf,
    weight.p99 = FALSE,
    weight.preexpansion = TRUE,
    weight.stabilized = TRUE,
    weight.spline = FALSE,
    weight.spline.df = 4L,
    excused = FALSE,
    weight.eligible_cols = list(),
    hazard = FALSE,
    selection.random = FALSE,
    selection.prob = 0.8,
    cense = NA_character_,
    cense.eligible = NA_character_,
    excused.cols = list(),
    excused.followup = c(NA_real_, NA_real_),
    LTFU = FALSE,
    km.curves = FALSE,
    covariates = NA_character_,
    numerator = NA_character_,
    denominator = NA_character_,
    cense.numerator = NA_character_,
    cense.denominator = NA_character_,
    compevent = NA_character_,
    compevent.model = "binomial",
    indicator.baseline = "_bas",
    indicator.squared = "_sq",
    fastglm.control = NULL,
    fastglm.method = 2L,
    glm.package = "fastglm",
    parglm.control = NULL,
    treat.level = list(0, 1),
    multinomial = FALSE,
    followup.class = FALSE,
    followup.spline = FALSE,
    followup.spline.df = 4L,
    plot.title = NA_character_,
    plot.subtitle = NA_character_,
    plot.labels = NA_character_,
    plot.colors = NA_character_,
    plot.type = NA_character_,
    subgroup = NA_character_,
    data.return = FALSE,
    expand.only = FALSE,
    expand.batch_size = NA_real_,
    weight.lag_condition = TRUE,
    selection.first_trial = FALSE,
    visit = NA_character_,
    visit.numerator = NA_character_,
    visit.denominator = NA_character_
  )
)

#' An internal S4 class to carry around parameters during the SEQuential process - inherits user facing parameters from \code{SEQopts}
#'
#' @slot data pre expansion data
#' @slot DT post expansion data
#' @slot id id column as defined by the user
#' @slot time time column as defined by the user
#' @slot eligible eligible column as defined by the user
#' @slot treatment treatment column as defined by the user
#' @slot time_varying list of time varying columns as defined by the user
#' @slot fixed list of fixed columns as defined by the user
#' @slot method method of analysis as defined by the user
#'
#' @keywords internal

setClass("SEQparams",
  contains = "SEQopts",
  slots = c(
    data = "data.table",
    DT = "data.table",
    id = "character",
    time = "character",
    eligible = "character",
    treatment = "character",
    outcome = "character",
    time_varying = "list",
    fixed = "list",
    method = "character",
    verbose = "logical"
  ), prototype = list(
    data = NA,
    DT = NA,
    id = NA_character_,
    time = NA_character_,
    eligible = NA_character_,
    treatment = NA_character_,
    outcome = NA_character_,
    time_varying = list(),
    fixed = list(),
    method = NA_character_,
    verbose = TRUE
  )
)

#' An internal S4 class to help transfer weight statistics out of \code{internal_weights}
#'
#' @slot weights a data.table containing the estimated weights, either pre or post expansion
#' @slot coef.n0 numerator zero model
#' @slot coef.n1 numerator one model
#' @slot coef.d0 denominator zero model
#' @slot coef.d1 denominator one model
#' @slot coef.ncense numerator censoring model
#' @slot coef.dcense denominator censoring model
#'
#' @keywords internal
setClass("SEQweights",
  slots = c(
    weights = "data.table",
    coef.numerator = "ANY",
    coef.denominator = "ANY",
    coef.ncense = "ANY",
    coef.dcense = "ANY"
  ), prototype = c(
    weights = NA,
    coef.numerator = NA,
    coef.denominator = NA,
    coef.ncense = NA,
    coef.dcense = NA
  )
)

#' An S4 class used to hold the outputs for the SEQuential process
#' @slot params SEQparams object
#' @slot outcome outcome covariates
#' @slot numerator numerator covariates
#' @slot denominator denominator covariates
#' @slot outcome.model list of length \code{bootstrap.nboot} containing outcome coefficients
#' @slot hazard hazard ratio
#' @slot survival.curve ggplot object for the survival curves
#' @slot survival.data data.table of survival data
#' @slot risk.difference risk difference calculated from survival data
#' @slot risk.ratio risk ratio calculated from survival data
#' @slot time time used for the SEQuential process
#' @slot eof.data end-of-follow-up estimates per treatment arm when \code{end_of_fup = TRUE}, empty otherwise. See [end_of_fup()]
#' @slot eof.comparison pairwise between-arm contrasts of the end-of-follow-up estimates when \code{end_of_fup = TRUE}, empty otherwise
#' @slot weight.statistics information from the weighting process, containing weight coefficients and weight statistics
#' @slot info list of diagnostic tables (outcome, follow-up, switch, and competing-event counts where applicable), each split by baseline treatment arm. The "unique" tables count distinct subjects; the "non-unique" tables count rows: total outcome events for the outcome tables, and total person-time intervals for the follow-up tables. The outcome tables are \code{NA} for a continuous end-of-follow-up outcome, which has no events to count. See [diagnostics()].
#' @slot ce.model list of competing event models if \code{compevent} is specified, NA otherwise
#'
setClass("SEQoutput",
         slots = c(
           params = "SEQparams",
           DT = "data.table",
           outcome = "character",
           numerator = "character",
           denominator = "character",
           outcome.model = "list",
           hazard = "list",
           survival.curve = "list",
           survival.data = "list",
           risk.comparison = "list",
           risk.data = "list",
           eof.data = "list",
           eof.comparison = "list",
           time = "character",
           weight.statistics = "list",
           ce.model = "list",
           info = "list"
         ), prototype = c(
           params = new("SEQparams"),
           DT = data.table(),
           outcome = NA_character_,
           numerator = NA_character_,
           denominator = NA_character_,
           outcome_model = list(),
           hazard = list(),
           survival.curve = list(),
           survival.data = data.table(),
           risk.comparison = list(),
           risk.data = list(),
           eof.data = list(),
           eof.comparison = list(),
           time = NA_character_,
           weight.statistics = list(),
           ce.model = list(),
           info = list()
         )
)
