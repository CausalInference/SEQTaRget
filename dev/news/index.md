# Changelog

## SEQTaRget (development version)

- New `excused.followup` option in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  for dynamic strategies that depend on time since a trial started. A
  switch away from `treat.level[[i]]` is excused from follow-up
  `excused.followup[i]` onwards, e.g. `excused.followup = c(NA, 6)`
  excuses stopping treatment after 6 periods on it. It can be combined
  with `excused.cols` and needs post-expansion weights
  (`weight.preexpansion = FALSE`).
- Fix excused censoring (`excused = TRUE`) censoring a later switch
  after an excused one. Once a switch is excused, no later switch in
  that trial should be censored, as in pySEQTarget and the weight
  models, but the count of excused switches was only carried on the
  switch rows themselves, so a later switch back was censored unless it
  was excused in its own right. This mattered when one arm has no
  excused column, e.g. `excused.cols = c(NA, "excusedOne")`: someone who
  stopped treatment with `excusedOne = 1` and later restarted was
  censored at the restart. In `SEQdata` with
  `excused.cols = c(NA, "excusedOne")` and pre-expansion weights the
  risks at follow-up 60 move from 0.813 and 0.979 to 0.641 and 0.881
  (both arms change because they share the outcome model). With both
  columns set, as in the vignettes, `SEQdata` results are unchanged, but
  multinomial results can change: in `SEQdata.multitreatment` someone
  excused from level 1 could switch to level 2, which has no excused
  column, and was then censored on leaving it.
- With a competing event,
  [`hazard_ratio()`](https://causalinference.github.io/SEQTaRget/dev/reference/hazard_ratio.md)
  now returns a matrix with the cause-specific hazard ratio, which
  treats the competing event as censoring, in a second row below the
  Fine-Gray (subdistribution) hazard ratio. Both are fit to the same
  simulated data and bootstrap resamples.
- New `compevent.model` option in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
  `"multinomial"` models the outcome and competing event with a
  multinomial pooled logistic model (none / outcome / competing event,
  fit as two baseline-category logits), the discrete-time analogue of
  the Aalen-Johansen estimator, for the cumulative incidence and the
  hazard ratio simulation. The default, `"binomial"`, keeps the separate
  pooled logistic models.
- New `fastglm.control` option in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md):
  a named list of further arguments passed to
  [`fastglm::fastglm()`](https://jaredhuling.org/fastglm/reference/fastglm.html),
  e.g. `list(maxit = 25L)` to cap the number of iterations.
- Speed up the hazard ratio simulation (`hazard = TRUE`), about 2.5
  times faster for a bootstrapped analysis of `SEQdata`. Estimates are
  unchanged.
- Skip the design matrix scan on predictions unless the linear predictor
  is non-finite.

## SEQTaRget v1.4.6

CRAN release: 2026-12-01

- Fix the competing event cumulative incidence (`compevent` with
  `km.curves = TRUE`), which multiplied the outcome probability in each
  interval by the event-free survival through the end of that interval
  rather than of the previous one (Young et al. 2020, Stat Med
  39:1199-1236), and so was too low: with a competing event that never
  occurs it gave 0.804 at follow-up 60 in `SEQdata` against a risk of
  0.837, where the two should be equal. In `SEQdata.LTFU` with
  `compevent = "LTFU"` the ITT cumulative incidences at follow-up 60
  move from 0.0211 and 0.0233 to 0.0212 and 0.0234. Thanks to Chen-Yang
  Su ([@chenyangsu](https://github.com/chenyangsu),
  [\#177](https://github.com/CausalInference/SEQTaRget/issues/177)).
- Fix the competing event model (`compevent`). The survival curves fit
  it on only the first row of each trial (`followup == 0`), so it could
  not depend on follow-up time - its `followup` terms were aliased - and
  it was unweighted; the hazard ratios fit a second, also unweighted,
  model on all rows. It is now fit once, alongside the outcome model, on
  the same rows, covariates and weights, as in pySEQTarget, refit in
  every bootstrap resample, and used by both the survival curves and the
  hazard ratios. This changes every competing event cumulative
  incidence, and the risk differences, risk ratios and hazard ratios
  computed from it: in `SEQdata.LTFU` with `compevent = "LTFU"` the ITT
  cumulative incidences at follow-up 60 move from 0.0216 and 0.0239 to
  0.0211 and 0.0233, now matching pySEQTarget.
  [`compevent()`](https://causalinference.github.io/SEQTaRget/dev/reference/compevent.md)
  now also returns the models when `km.curves = FALSE`.
- Fix bootstraps and predictions from rank-deficient models with fastglm
  0.1.3 or later. fastglm now reports the coefficients of aliased
  columns as `NA` rather than 0, and its
  [`predict()`](https://rdrr.io/r/stats/predict.html) returns `NA`
  wherever an aliased column is non-zero. A bootstrap warm-started from
  a rank-deficient full-data fit therefore stopped with “cannot find
  valid starting values” (e.g. a subgroup with few members), and risks
  predicted from such a model were `NA` (e.g. the bootstrap CIs with a
  competing event). Aliased coefficients are now treated as 0 in
  predictions and warm starts, as
  [`predict.glm()`](https://rdrr.io/r/stats/predict.glm.html) does, so
  results are the same as with earlier fastglm versions.
- Give an informative error when the expanded data has no trials
  starting on one of the `treat.level` values, instead of the
  model-fitting error “contrasts can be applied only to factors with 2
  or more levels”. This happens, for example, with
  `selection.first_trial = TRUE` in `SEQdata`, where every ID’s first
  eligible trial starts untreated.
- Reduce the memory used by the expansion.
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  now expands the data a batch of IDs at a time and stacks the results,
  and builds the follow-up of only the eligible trial starts rather than
  of every row and then dropping the ineligible ones. The expanded data,
  and so every estimate, is unchanged. On 9,000 people with 60 periods
  (7.5 million expanded rows, 540 MB) the expansion’s peak memory fell
  from 2.4 GB to 1.4 GB, and its time from 7.9 to 5.4 seconds. The new
  `expand.batch_size` option in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  sets the number of IDs per batch; the default, `NA`, chooses batches
  of about one million expanded rows, and `Inf` expands every ID at
  once. The outcome and weight models still need the full expanded data,
  so they now set the peak memory of most analyses.
- Fix the risks and hazard ratios being biased with
  `selection.random = TRUE`. Selection keeps a proportion
  `selection.prob` of the trials starting on the first level of
  `treat.level` and all other trials, but the risk curves and the
  hazard-ratio simulation were then standardized over the kept trials
  unweighted, so the population they refer to under-represented that
  first arm. In `SEQdata` with `selection.prob = 0.3`, the ITT risks at
  follow-up 60 averaged 0.849 and 0.885 over 20 seeds, against 0.837 and
  0.874 without selection. The kept trials of the first level now carry
  a weight of `1 / selection.prob` in the standardization and in the
  hazard-ratio Cox fit (the averages over 20 seeds are now 0.837 and
  0.874). The outcome and weight models are unchanged: selection depends
  only on baseline treatment, which the outcome model conditions on.
  End-of-follow-up estimates, which average within each arm, were
  already unaffected. Bootstrap confidence intervals already included
  the variability added by the selection, since resampling subjects from
  the kept trials is equivalent to resampling and then selecting; the
  `selection.random` documentation now says so.
- Fix bootstrap standard errors and confidence intervals being too wide
  whenever `bootstrap.sample < 1`, including the default of `0.8`. Each
  resample draws `bootstrap.sample` times the number of subjects, and
  the spread of estimates from a smaller sample is larger, by a factor
  of about `1 / sqrt(bootstrap.sample)`, so the default intervals were
  about 12% too wide and those with `bootstrap.sample = 0.5` about 41%
  too wide. The bootstrap estimates are now rescaled by
  `sqrt(bootstrap.sample)` around the full-data estimate before the
  standard error or percentile interval is taken, for the risks, risk
  differences, risk ratios, hazard ratios and end-of-follow-up
  estimates; ratios are rescaled on the log scale, the scale their
  standard errors and intervals are computed on. In `SEQdata` the ITT
  risk difference SE at follow-up 60 (200 resamples) was 0.034 with
  `bootstrap.sample = 0.5` against 0.024 with `bootstrap.sample = 1`; it
  is now 0.024 with both. Results with `bootstrap.sample = 1` are
  unchanged; point estimates are unaffected.
- Fix memory use growing with `bootstrap.nboot`. The outcome and weight
  models kept from every bootstrap iteration each held a vector with one
  entry per row of the data they were fitted on (fastglm’s `n`), so a
  weighted analysis kept about 14 bytes per expanded row per bootstrap
  iteration until the end of the run, and returned them in
  `outcome.model` and `weight.statistics`. These vectors are now
  dropped. Estimates are unchanged. (thanks
  [@ekawabata](https://github.com/ekawabata) for reporting)
- Correct the documentation of `selection.random` and `selection.prob`.
  It said `selection.random` selects IDs with replacement; it keeps all
  trials except those starting on the first level of `treat.level`
  (e.g. the untreated), and keeps a proportion `selection.prob` of
  those, sampled without replacement.
- Add `weight.stabilized` to
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  (default `TRUE`). `weight.stabilized = FALSE` gives unstabilized
  treatment weights: no numerator models are fit, so the weights are
  cumulative products of `1 / denominator`. LTFU and visit weights keep
  their numerators.

## SEQTaRget v1.4.5

CRAN release: 2026-10-12

- Drop the unused `doFuture` and `doRNG` dependencies.
- Give an informative error when a model term is undefined for some rows
  (e.g. [`log()`](https://rdrr.io/r/base/Log.html) of a non-positive
  value), naming the term, instead of `NROW(y) == nrow(x) is not TRUE`.
  Such rows were silently dropped from the model matrix, despite
  `na.action = na.pass`, which
  [`model.matrix()`](https://rdrr.io/r/stats/model.matrix.html) ignores.
- Fix the end-of-follow-up `Trial-periods (Eligible)` count including
  trial-periods that start too late to reach the window before the data
  end, which also inflated `Censored` and `% Censored`. Estimates are
  unchanged.
- Fix `deviation.excused_cols` excusing deviations in every arm; column
  i now excuses only deviations by people following `treat.level[[i]]`.
  Deviation analyses are currently disabled, so no results change.
- Fix the expansion reading `excused.cols` the opposite way to the
  weight models. Column i now excuses a switch away from
  `treat.level[[i]]` throughout (e.g. `excusedZero = 1` excuses a switch
  from 0 to 1), which changes every `excused = TRUE` analysis.
- Run the post-expansion excused-censoring coefficient test without
  `weight.upper = 1` truncation.
- Leave each subject’s first row out of the pre-expansion treatment
  weight models. It has no previous treatment, so it was fitted under
  the first level of `treat.level`, making estimates depend on that
  order. This shifts pre-expansion weighted estimates, most for excused
  censoring.
- Fix subgroup risks, survival curves and hazard ratios being
  standardized over the whole population rather than the subgroup; each
  subgroup’s results now equal an analysis of that subgroup alone.
  Results without `subgroup` are unchanged.
- Fix subgroup bootstrap results being matched by position rather than
  by name, which mixed up subgroups when a resample missed one. Such
  resamples are now left out of that subgroup’s confidence intervals,
  with a warning.
- Fix the excused-censoring weights, which depended on the order of
  `treat.level` and, for post-expansion weights, were wrong by default
  (only the first arm was converted to the probability of remaining
  uncensored).
- [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  now restores the caller’s `future` plan on exit, including on error,
  rather than resetting it to `"sequential"`, and no longer registers a
  global `foreach` backend.
- Fix
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  converting a `data.frame` passed as `data` into a `data.table` in the
  caller’s environment.
- Fix
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  printing “Creating Survival Curves for 1” (or for each subgroup) with
  `verbose = FALSE` when `km.curves = TRUE`.
- Fix the expansion failing on column names containing `"_bas"` or
  `"_sq"` other than at the end (e.g. `bmi_baseline`); the indicators
  are now matched only as a suffix.
- Fix the multinomial treatment model (`multinomial = TRUE`), which was
  fit one-vs-rest but predicted with a softmax, biasing the weights; it
  is now fit as baseline-category logits. This changes weighted
  multinomial analyses with three or more treatment values.
- Fix the treatment weights being inverted when `treat.level` is not
  `c(0, 1)` or when `multinomial = TRUE`. Binary analyses with the
  default `treat.level` are unchanged.
- Fix transformed terms such as `log(x)` being replaced by the raw
  variable in the weight models and some outcome predictions; only
  formulas of bare variable names now take the fast model-matrix path.
- Fix the default outcome model dropping every fixed covariate, not just
  the subgroup variable, when `subgroup` is set. This changes subgroup
  estimates that use the default outcome model.
- Stop converting numeric `fixed.cols` to factors, so continuous
  covariates such as age enter the models as a single term (a 0/1
  covariate’s coefficient is now named e.g. `sex` rather than `sex1`).
  **Integer-coded categorical fixed covariates (e.g. region coded 1-5)
  must now be supplied as factor or character columns.**
- Validate in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  that `covariates`, `cense.numerator`, `cense.denominator`,
  `visit.numerator` and `visit.denominator` are single formula strings,
  and that `numerator`/`denominator` are non-empty. These are scalar by
  construction - they are tested downstream with
  [`is.na()`](https://rdrr.io/r/base/NA.html) and `||`, which errors
  with `'length = 2' in coercion to 'logical(1)'` on a vector, or
  `missing value where TRUE/FALSE needed` on a zero-length value,
  several frames from the argument that caused it. The error now names
  the offending argument at the point it is supplied. `numerator` and
  `denominator` may still be a character vector with one formula per
  `treat.level`, which is validated against `treat.level` as before.
- Allow a flexible function of time for the baseline hazard in the
  weight models through `weight.spline` and `weight.spline.df` in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
  The default weight models are quadratic in time - `followup`,
  `followup_sq`, `trial` and `trial_sq` when
  `weight.preexpansion = FALSE`, the time column and its square when
  `weight.preexpansion = TRUE` - which only allows the hazard of
  treatment to rise or flatten off. With `weight.spline = TRUE` each of
  those quadratics is replaced by a natural cubic spline basis
  ([`splines::ns()`](https://rdrr.io/r/splines/ns.html)) with
  `weight.spline.df` degrees of freedom (default `4`, i.e. 3 interior
  knots at quantiles), so the baseline hazard can take a flexible shape
  over follow-up. This covers the treatment weight models and, where
  specified, the `cense` and `visit` models, under both settings of
  `weight.preexpansion`. Weight models supplied through `numerator`,
  `denominator`, `cense.numerator`, `cense.denominator`,
  `visit.numerator` or `visit.denominator` are left as written, so
  `ns()` terms can also be placed by hand for finer control.
- Fix `ns(x, df = N)` terms in any model formula silently using a
  different spline basis when fitting and when predicting.
  [`splines::ns()`](https://rdrr.io/r/splines/ns.html) recomputes its
  knots from whatever rows it is passed, and the weight models are fit
  on one row subset (e.g. the denominator model excludes
  `followup == 0`) and then used to predict over another, so the knots -
  and hence the basis - differed between the two, and differed again in
  each bootstrap resample. Knots are now fixed from the full data the
  model is fit on before fitting, for the outcome, treatment weight,
  censoring and visit models alike, so the basis is identical at fit and
  prediction time and constant across resamples. Previously this
  affected only user-supplied `ns()` terms; a spline on `followup` in a
  post-expansion weight model changed weights by up to 0.21 in the
  package’s own example data. Formulas that already give explicit
  `knots`/`Boundary.knots` are unchanged, as are terms whose variable is
  absent or non-numeric.

## SEQTaRget v1.4.4

CRAN release: 2026-08-28

- Add support for end-of-follow-up outcomes - outcomes evaluated at a
  single user-specified follow-up time rather than as a time-to-event -
  through `end_of_fup`, `end_of_fup.time`, `end_of_fup.type` and
  `end_of_fup.window` in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
  The outcome may be `"binary"` (reported as the weighted proportion in
  each arm) or `"continuous"` (the weighted mean). For each trial-period
  the measurement at `end_of_fup.time` is taken, weighted by the
  period-trial-specific weight at that time; where no measurement exists
  at exactly that time, `end_of_fup.window` allows a fallback to the
  measurement nearest to that time within `[k - window, k + window]`
  (ties broken toward the later measurement, so that at least `k` of
  follow-up has elapsed), and trial-periods with no measurement anywhere
  in the window are censored out of the average. Results are returned in
  the new `eof.data` and `eof.comparison` slots and via the new
  [`end_of_fup()`](https://causalinference.github.io/SEQTaRget/dev/reference/end_of_fup.md)
  accessor, with per-arm bootstrap confidence intervals and the pairwise
  between-arm difference (in proportions for a binary outcome, in means
  for a continuous one) with its standard error and confidence interval.
  For binary outcomes the ratio of proportions is also reported, with a
  log-scale confidence interval and a `log(Ratio) SE` for
  inverse-variance pooling; no ratio is given for continuous outcomes,
  which need not be bounded away from zero. The estimates table also
  accounts for how much of each arm the estimate rests on:
  `Trial-periods (Eligible)` is every trial-period reaching the
  follow-up time, `Trial-periods (Analysed)` those contributing, and
  `Trial-periods (Censored)` those measured at some point but not within
  the window, and `Trial-periods (No measurement)` those never measured
  at all, so the three partition the eligible total; `% Censored` gives
  the censored share of that total. Trial-periods are the unit because
  one subject can be analysed in one trial and censored in another.
  [`diagnostics()`](https://causalinference.github.io/SEQTaRget/dev/reference/diagnostics.md)
  gains `eof.summary` (for continuous outcomes: N, mean and SD of the
  raw analysed measurements per arm, standing in for the suppressed
  outcome count tables) plus `eof.unique` and `eof.nonunique`,
  accounting for every trial-period at `k` across four mutually
  exclusive categories (measured at `k`, measured in the window,
  excluded outside the window, excluded with no measurement) against the
  eligible total; the trial-period counts partition that total, and the
  two contributing categories sum to the trial-periods behind the
  estimate. Because an end-of-follow-up outcome is measured at
  particular times, this is also the one mode in which the outcome
  column may contain `NA` (recording that no measurement was taken);
  every other column must still be complete. See the new
  “End-of-Follow-up Outcomes” vignette. No outcome model is fit in this
  mode, so it is incompatible with `km.curves`, `hazard`, `compevent`
  and the dose-response method, and the expansion is not truncated at
  the first outcome event.
- Set an explicit `seed` on every bootstrapping example in the
  vignettes. Since unseeded runs now draw a genuinely random seed, these
  examples produced different confidence intervals on every render; they
  are also a better illustration of reproducible practice.
- Allow arm-specific treatment-weight models: `numerator` and
  `denominator` in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  now also accept a character vector with one formula per `treat.level`
  (in `treat.level` order), fitting a separate numerator/denominator
  model - with its own covariates - in each treatment arm. Only the
  estimates from the respective arm’s model are used to construct that
  arm’s weights. A single string keeps the previous behaviour (the same
  formula in every arm). Arm-specific formulas are only supported for
  weights estimated on the post-expansion data
  (`weight.preexpansion = FALSE`); the LTFU, visit, and outcome models
  are unaffected.

## SEQTaRget v1.4.3

CRAN release: 2026-06-23

- Fix “Risk Differerence” typo in `risk.times` output
- Report follow-up per treatment arm in the `@info` slot as
  `info$followup.unique` and `info$followup.nonunique` (per subgroup,
  mirroring `info$outcome.unique` / `info$outcome.nonunique`). Both are
  grouped by baseline treatment over expanded-data rows with an observed
  (non-`NA`) outcome - the person-time the outcome model is fit on. The
  non-unique table counts follow-up intervals (so the non-unique outcome
  counts divided by these give per-arm event rates); the unique table
  counts the distinct subjects contributing follow-up to each arm. Also
  shown in the printed diagnostic tables.
- Speed up the hazard ratio calculation by fitting the Cox model with
  the survival C fitters directly on a prebuilt design matrix instead of
  `coxph(formula, data)`, avoiding the `model.frame`/`model.matrix`
  rebuild on every bootstrap iteration:
  [`survival::coxph.fit()`](https://rdrr.io/pkg/survival/man/agreg.fit.html)
  for the non-competing-event model and
  [`survival::agreg.fit()`](https://rdrr.io/pkg/survival/man/agreg.fit.html)
  for the competing-event Fine-Gray (counting-process) model. The hazard
  ratio and CIs are unchanged.
- Fix the competing-event Fine-Gray hazard fit to use the `finegray()`
  case weights (`fgwt`), which are required for a valid
  subdistribution-hazard estimate and were previously omitted. This is a
  no-op for the current hazard simulation (which has only administrative
  censoring, so all `fgwt` are 1) but corrects the estimate should the
  simulated data ever carry random censoring.
- Report competing events per treatment arm in the `@info` slot as
  `info$compevent.unique` and `info$compevent.nonunique`, mirroring the
  structure of `info$outcome.unique` / `info$outcome.nonunique`. Both
  are grouped by baseline treatment; the non-unique table counts all
  competing event occurrences in the expanded data and the unique table
  counts distinct subjects who experienced the competing event. Both are
  `NA` when no `compevent` is specified.
- From a
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  fit, populate `weight.statistics` and `outcome.model` when
  `hazard = TRUE`.
- Warn when the `numerator` and `denominator` weight models are given
  identical covariates. In that case the stabilized weights all equal 1
  (i.e., no weighting), which is usually a typo in the `denominator`
  argument.
- Improve the
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  helpfile by adding a per-protocol example.
- Add behavioural tests that `selection.random = TRUE` retains all
  treated trial-starts, subsamples control trial-starts to the requested
  `selection.prob` fraction, and is reproducible under a fixed seed;
  rename the previous smoke test that did not actually exercise the
  feature.
- Add behavioural tests for; `weight.lower`/`weight.upper` truncation,
  `weight.p99` truncation, `followup.include`/`trial.include`,
  `followup.class`, `weight.lag_condition`,
  `followup.min`/`followup.max`, and `weight.eligible_cols`.
- Fix
  [`numerator()`](https://causalinference.github.io/SEQTaRget/dev/reference/numerator.md)
  and
  [`denominator()`](https://causalinference.github.io/SEQTaRget/dev/reference/denominator.md)
  returning `NULL` for every weighted model; they now return the fitted
  per-arm numerator/denominator weight models.
- Document that weight truncation applies only to the outcome-model fit.
- Pass the formula cache to
  [`inline.pred()`](https://causalinference.github.io/SEQTaRget/dev/reference/inline.pred.md)
  in the weight models
- Fix `SEQOpts()` argument ordering.
- Bump codecov/codecov-action to v7
- Report the censored/uncensored split in verbose expansion output
- Fix `params@data` divergence so expansion uses the checked and
  repaired data
- Fix off-by-one bootstrap model pairing in
  [`internal.hazard()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.hazard.md)
- Fix the serial bootstrap seed in
  [`internal.survival()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.survival.md)
  so each replicate standardizes over the same resample its outcome
  model was fit on
- Fix “incorrect number of dimensions” error when a user column shares a
  name with an internal data.table variable (e.g. an outcome column
  named `out`), by hoisting row-index computations out of `DT[i]`
  expressions where columns shadow local variables
- Fix `fastglm.method` validation to accept fastglm’s full range 0-5 (0,
  column-pivoted QR, is fastglm’s own default and was previously
  rejected; 4 is the full-pivoted QR and 5 the Bidiagonal Divide and
  Conquer SVD; all six have been supported since fastglm 0.0.1) and
  update the documentation accordingly
- Fix the default `seed` so unseeded runs are genuinely random.
  Previously the full `.Random.seed` vector was stored and
  [`set.seed()`](https://rdrr.io/r/base/Random.html) silently used only
  its first element - the RNG kind code, a constant - so every unseeded
  run drew identical bootstrap resamples. The default is now a single
  random integer drawn when
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  is called.
- Fix a spurious “Maximum followup for survival curves” warning when
  `followup.max` is set while `survival.max` is left at its `Inf`
  default. The check now runs after the `Inf` defaults are resolved,
  which also catches the previously missed case of a finite
  `survival.max` exceeding the data-derived `followup.max`.
- Fix `show()` erroring on a `SEQoutput` object when both `subgroup` and
  `compevent` are specified (the competing event section passed the
  model list rather than the subgroup name to
  [`cat()`](https://rdrr.io/r/base/cat.html)); empty competing event
  model entries are now also skipped instead of printing `NULL`.
- Fix silent merging of bootstrap copies for large numeric subject IDs.
  The arithmetic relabeling (`orig_id * multiplier + copy index`)
  exceeds the 2^53 exact-integer range of doubles for roughly 8+ digit
  IDs, where consecutive copy indices round to the same value and
  distinct copies of a subject collapse together under by-ID grouping
  (corrupting cumulative-product weights). Relabeling now falls back to
  string concatenation whenever the arithmetic could overflow, or when
  IDs are negative or non-integer.
- Fix the hazard bootstrap dropping resampling multiplicity. The hazard
  bootstrap sampler did not relabel bootstrap copies, so the identical
  copies of any subject drawn more than once collapsed under the
  simulation’s by-(id, trial) grouping, making each replicate behave
  like a subsample rather than a bootstrap and understating the hazard
  ratio CI width. Copies are now relabeled uniquely; point estimates are
  unchanged.
- Fix a hardcoded `"_sq"` suffix in the pre-expansion weight data so a
  custom `indicator.squared` no longer fails with “column not found” in
  the weight models.
- Fix `method = "dose-response"` erroring with a custom
  `indicator.squared`. The expansion created `dose_sq`/`trial_sq` with
  hardcoded names (and excluded only the literal `dose_sq` from
  expansion variables) while the default covariates referenced
  `paste0("dose", indicator.squared)`, so any non-default indicator
  failed in
  [`SEQexpand()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQexpand.md).
  All internally generated squared columns (`dose`, `trial`, on both the
  expanded data and the survival prediction grid) now follow
  `indicator.squared`, matching the existing convention for `followup`,
  `trial` and time.
- Remove dead `trialID` construction from the survival-curve
  standardization. The per-row
  [`paste0()`](https://rdrr.io/r/base/paste.html) label was built on the
  full standardization population (and again on every bootstrap
  resample) but never read: predictions there are row-wise with no by-ID
  grouping, so bootstrap multiplicity is carried by the duplicated rows
  themselves. Results are unchanged.
- Vectorise the survival-curve CI clamping with
  [`pmax()`](https://rdrr.io/r/base/Extremes.html)/[`pmin()`](https://rdrr.io/r/base/Extremes.html)
  instead of evaluating scalar
  [`max()`](https://rdrr.io/r/base/Extremes.html)/[`min()`](https://rdrr.io/r/base/Extremes.html)
  once per row via `by = .I`. Results are unchanged.
- Narrow the per-iteration copy in
  [`internal.weights()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.weights.md)
  to the columns the weight models actually use (ids, structure,
  treatment and its baseline copy, formula covariates,
  censoring/visit/eligibility indicators, excused flags) instead of
  copying every column of the expanded (post-expansion weighting) or
  input (pre-expansion weighting) table on every bootstrap iteration.
  Results are unchanged.
- Drop unmatched rows at the time-varying covariate join in
  [`SEQexpand()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQexpand.md)
  with `nomatch = NULL` (and remove a no-op `.SDcols` there).
  Original-data rows with no expansion-grid match - possible under
  `followup.min > 0` or `selection.random` - were carried as NA-trial
  rows through the squared-column computation only to be discarded by
  the subsequent inner join with the baseline table. Results are
  unchanged.
- Replace `seq.int(1:.N)` with `seq_len(.N)` in the hazard simulation’s
  per-trial follow-up construction, avoiding a double allocation per
  (id, trial) group; the column is now integer, matching the expansion’s
  convention. Results are unchanged.
- Document that with `glm.package = "parglm"` and `bootstrap = TRUE`
  only the main fit uses parglm: the bootstrap refits always use
  fastglm, warm-started from the main fit’s coefficients, which is
  faster per resample than parglm’s per-fit thread setup. This was
  previously a silent switch.
- Clarify unique vs non-unique in diagnostic table labels and docs
- Soft deprecate
  [`SEQestimate()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQestimate.md)
  since it is only accurate to an order of magnitude.
- Add bootstrap standard errors to the `risk.comparison` output: `RD SE`
  (standard error of the risk difference, natural scale) and
  `log(RR) SE` (standard error of the log risk ratio). Both are reported
  whenever `bootstrap = TRUE`, regardless of `bootstrap.CI_method` (the
  SEs were already computed internally to form the `"se"` confidence
  intervals but were not retained, and not computed at all under
  `"percentile"`).
- Fix the confidence-interval column labels in `risk.comparison` and
  `risk.data`, which were hardcoded as `95%` regardless of
  `bootstrap.CI`. They now reflect the requested level
  (e.g. `RD 90% LCI`, `90% UCI` when `bootstrap.CI = 0.9`).

## SEQTaRget v1.4.2

CRAN release: 2026-05-21

- Remove mention of units from time in docs.
- Improve memory usage in the bootstrapping.
- Fix off-by-one labeling in survival output so that `followup = k`
  correctly represents survival after `k` intervals, adding a row at
  `followup = survival.max + 1` for the final interval’s estimate.
- Fix expansion bug where subjects experiencing the outcome early were
  incorrectly carried forward with `outcome=0` rows from subsequent
  periods by truncating each trial at the first event row (thanks,
  [@francescazaccagnino](https://github.com/francescazaccagnino))
- Add `expand.only` option to
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
  When `TRUE`,
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  returns the expanded `data.table` directly and skips the analysis
  steps, for users who want to inspect or store the expanded dataset on
  its own.
- Fix `followup.spline = TRUE` so the basis is genuinely non-linear.
  Splines are now built into the model formula via
  [`splines::ns()`](https://rdrr.io/r/splines/ns.html) instead of being
  applied as a single-column transform of `followup`, and the new
  `followup.spline.df` option (default `4`) controls the number of basis
  functions. The treatment-by-followup interaction now uses the same
  spline basis. Knots are baked from the full expanded `followup` once
  at fit time so the basis is identical at fit and prediction time
  across bootstraps and survival grids. Internally, formula column
  extraction now uses
  [`all.vars()`](https://rdrr.io/r/base/allnames.html), so user-supplied
  covariates may include `ns()`, `bs()`,
  [`I()`](https://rdrr.io/r/base/AsIs.html),
  [`factor()`](https://rdrr.io/r/base/factor.html),
  [`poly()`](https://rdrr.io/r/stats/poly.html) etc. without breaking
  expansion.
- Rename `format.time()` to
  [`format_time()`](https://causalinference.github.io/SEQTaRget/dev/reference/format_time.md)
  because it wasn’t an S3 method and hence was causing roxygen2 to write
  incorrect information in its helpfile.
- Add package level helpfile and bump roxygen2 to 8.0.0.
- Add parglm as an alternative GLM fitting backend.
- Add warm starts for bootstrap GLM fits.
- Add dataset size summary to verbose output.
- Fix `selection.random` not being propagated from
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
  to internal parameters.
- Cap `data.table` to 2 threads during tests and vignette builds, and
  skip the multisession parallel test on CRAN, to comply with CRAN’s
  2-core policy for checks.
- Apply the `SEQopts(nthreads = ...)` setting to `data.table` during
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md).
  Previously it was only used by the `parglm` backend and ignored in the
  default serial `fastglm` path, so `data.table` ran at its global
  default thread count. The previous global setting is restored when the
  call finishes.
- Add `risk.times` option to
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
  When `km.curves = TRUE`, risk difference and risk ratio (with CIs) are
  reported at each requested follow-up time, not just at the end of
  follow-up. Requested times are snapped to the latest available
  follow-up at or before them, and the final time is always included.
  The `risk.comparison` and `risk.data` tables gain a `Followup` column.
- Fix `factorize()` to also coerce categorical (character) time-varying
  covariates - and their baseline (`_bas`) counterparts - to factors
  with levels fixed from the full data. Previously only fixed and
  treatment columns were factorized, so a character time-varying
  covariate could realise different level sets across bootstrap
  resamples and raise “newdata provided does not match fitted model”
  (most often in bootstrapped hazard analyses on larger samples or with
  a smaller `bootstrap.sample`). Numeric time-varying covariates are
  left unchanged.

## SEQTaRget v1.4.1

CRAN release: 2026-03-31

- Strip row-level vectors from fastglm objects to reduce
  weight.statistics memory usage and use a new internal function to
  print the coefficient table.
- Strip row-level vectors from outcome models before storing in
  `@outcome.model`
- Fix clean_fastglm to strip row-level vectors from nested multinomial
  weight models
- No longer store survival.curve ggplot object; regenerate on demand via
  [`km_curve()`](https://causalinference.github.io/SEQTaRget/dev/reference/km_curve.md)
- Removed several [`local()`](https://rdrr.io/r/base/eval.html) wrappers
  and made several code optimizations.
- Improved documentation of the datasets in the package.
- Implement check for perfect separation when fitting logistic
  regression models.
- Fixed a bug in and make some improvements to
  [`internal.weights()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.weights.md).
- Removed three unused slots in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md).
- Add alt text to figures in vignettes.
- Fixed
  [`SEQuential()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQuential.md)
  `time.col` validation detecting and repairing non-zero-indexed time.
- Add validation for `eligible.col` values
- Add Paul Madley-Dowd as a co-author
- Add check for overlapping `time_varying.cols` and `fixed.cols`
- Add bounds validation for numeric and integer options in
  [`SEQopts()`](https://causalinference.github.io/SEQTaRget/dev/reference/SEQopts.md)
- Add check for duplicate id/time combinations in input data
- Add check that `treat.level` values exist in the treatment column
- Add validation for `excused.cols` flags
- Add validation for `followup.min`/`max` ordering
- Add binary check for outcome.col in non-hazard analyses
- Add `treat.level` length validation for multinomial and
  non-multinomial analyses
- Add binary validation for `cense.eligible` and `weight.eligible_cols`
- Remove additional eligibility rows if not needed
- Amend defaults for `followup.min` and `weight.lower` from `-Inf` to
  `0`
- Fix bootstrapping for risk difference and risk ratio estimates to use
  paired per-iteration estimates
- Optimizations to use less RAM
- Fix duplicate scale_color_manual warning and plot.subtitle label bug
  in
  [`internal.plot()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.plot.md)
- Run doseresponse and ITT vignette chunks on GitHub Actions
- Fix
  [`km_curve()`](https://causalinference.github.io/SEQTaRget/dev/reference/km_curve.md)
  returning list instead of ggplot for non-subgroup case
- Fix
  [`km_curve()`](https://causalinference.github.io/SEQTaRget/dev/reference/km_curve.md)
  subtitle condition
- Fix `risk.comparison()` CIs being `NA` with competing events
- Move selection.random before expansion to reduce peak memory usage
- Replace [`cbind()`](https://rdrr.io/r/base/cbind.html) with `:=` in
  expansion chain to avoid intermediate copy
- Replace [`merge()`](https://rdrr.io/r/base/merge.html) with data.table
  native join in expansion data_list combine step
- Replace rbind weight construction with copy+in-place to reduce peak
  memory
- Drop wt and tmp columns immediately after weight is computed in all
  code paths
- Remove redundant setDF calls in fast_model_matrix
- Free WDT before bootstrap loop when data.return is `FALSE`
- Use `match(TRUE, ...)` instead of `which(...)[1]` to find first
  switch/event per group
- Replace `sapply` loop with single matrix multiply in multinomial
  prediction
- Vectorise survival curve predictions into a single inline.pred call
  per treatment level
- Free result list after extraction in internal_survival.R to reduce
  peak memory during bootstrap
- Free analytic list after subgroup loop in SEQuential.R to reduce peak
  memory during survival curve computation
- Avoid `copy()` in data_all construction and free data list in
  internal_survival.R to reduce peak memory during bootstrap
- Filter to `followup==0` before adding trialID in internal.survival to
  avoid copying entire expanded dataset
- Trim base_DT to only prediction-needed columns before replication in
  internal.survival to reduce peak memory
- Remove unnecessary copy(weight) for model.data in internal.weights
  since it is never modified in-place
- Free baseDT after bootstrap loop in internal.survival to reduce peak
  memory during survival curve computation
- Fix multinomial.summary: replace vcov() with fastglm \$se field and
  add missing Coefficient column to prevent rbind mismatch
- Add test_coverage.R with tests targeting uncovered code paths to
  increase coverage
- Remove some no longer used variables and dead code
- Further memory reduction optimizations

## SEQTaRget v1.3.6

CRAN release: 2026-02-16

- Added a [`set.seed()`](https://rdrr.io/r/base/Random.html) call in
  [`internal.hazard()`](https://causalinference.github.io/SEQTaRget/dev/reference/internal.hazard.md)
  to make main estimate reproducible. And also implement fix to ensure
  the bootstrapping, including both standard error and percentiles, is
  deterministic given the seed.

## SEQTaRget v1.3.5

CRAN release: 2026-02-05

- The
  [`hazard_ratio()`](https://causalinference.github.io/SEQTaRget/dev/reference/hazard_ratio.md)
  function now correctly describes the estimate as “Hazard ratio”
- The bootstrapping now collects the log hazard ratio instead of the
  hazard ratio because the log hazard ratio has better normality
  properties.
- The
  [`covariates()`](https://causalinference.github.io/SEQTaRget/dev/reference/covariates.md)
  function now returns more nicely formatted output (with spaces around
  `~` and `+` symbols in the model formulae)

## SEQTaRget v1.3.4

CRAN release: 2026-01-23

- Implemented some code optimizations
  - Replace a [`table()`](https://rdrr.io/r/base/table.html) call with
    data.table’s `.N`
  - Remove all [`gc()`](https://rdrr.io/r/base/gc.html) calls
  - Use a keyed index in bootstrapping
  - Remove some uses of `copy()`

## SEQTaRget v1.3.3

CRAN release: 2026-01-08

- Found and fixed a bug which caused excused switches to be overwritten.
- Fix excusing override
  ([\#115](https://github.com/CausalInference/SEQTaRget/issues/115))
- Added visit option
  ([\#116](https://github.com/CausalInference/SEQTaRget/issues/116))
