# Changelog

## tf 0.6.0

### New features

- New `gait_mv` dataset: the `gait` hip- and knee-angle trajectories as
  a single vector-valued `tfd_mv` curve per subject
  ([\#300](https://github.com/tidyfun/tf/issues/300)).
- [`tf_crosscov()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_crosscor()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  work for vector-valued functions: `tf_crosscov(x)` returns the
  function-wise cross-covariances between all pairs of components of a
  `tf_mv` as a (functions x components x components) array,
  `tf_crosscov(x, y)` those between the components of `x` and the
  components of `y`, where either can also be a univariate `tf`
  ([\#274](https://github.com/tidyfun/tf/issues/274)).

### Changed behaviour

- [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
  and [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
  now share one canonicalization step for raw input (matrices, vectors,
  lists, long data frames and `tf` objects), so the same input gives the
  same functions, names and order in every family
  ([\#319](https://github.com/tidyfun/tf/issues/319)). In detail:
  - Functions and their names follow the order of first appearance of
    the ids in long data for all families; unused factor levels are
    ignored.
  - Names always come from `data` (rownames, ids or list names), never
    from `arg`, and are repaired the same way everywhere (`NA`, blank
    and duplicated names as in `vctrs::vec_as_names(repair = "unique")`;
    numeric-looking names are kept). Unnamed input stays unnamed, also
    for
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
    and
    [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
    (before: names `"1"`, `"2"`, …), and so do results derived from such
    objects
    (e.g. [`tf_integrate()`](https://tidyfun.github.io/tf/reference/tf_integrate.md),
    [`tf_fmean()`](https://tidyfun.github.io/tf/reference/functionwise.md),
    [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md),
    [`tf_zoom()`](https://tidyfun.github.io/tf/reference/tf_zoom.md),
    the row names of
    [`as.matrix()`](https://rdrr.io/r/base/matrix.html)). No function is
    dropped because of its name.
  - Duplicated values of a shared `arg` grid abort in every family;
    duplicated (id, arg) pairs in long data abort for
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) and
    [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) and
    are fit as replicates by
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md).
  - Domains of raw input:
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) uses a
    supplied `domain` or else the range of the supplied `arg` grid (also
    where all values at its ends are `NA`).
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
    uses a supplied `domain` or else the range of the observed `arg`s
    (without a warning);
    [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
    always uses the range of the observed `arg`s, since FPCs can’t be
    extrapolated (a wider supplied `domain` is reset with a warning; the
    domain of `tf` input is not a supplied `domain`, so `tfb_fpc(<tf>)`
    no longer warns about it). A supplied `domain` that excludes
    observed `arg`s aborts in every family.
  - Long data frames with an `id`, `arg` or `value` selector that
    doesn’t select a column abort with the same informative error in
    every family.
  - Lists follow one rule (see
    [`?tfd`](https://tidyfun.github.io/tf/reference/tfd.md)): 2-column
    matrices or data frames are (arg, value) pairs; vectors are
    evaluations on `arg` or, without `arg`, on index positions
    ([`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md), with a
    warning) or, for the tfb families, on the grid given by the vectors’
    names if all observed vectors have the same names, like the column
    names of a matrix (as before for
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)).
    Without `arg`, vectors of different lengths or (tfb) with different
    names abort instead of being re-gridded. `NULL`, `NA` and all-`NA`
    entries are `NA` functions and don’t change the grid of the other
    functions (before:
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
    aborted).
  - Empty input with `arg` gives a length-0 `tfd` prototype on the
    sorted, unique, finite `arg` values in every entry point of
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md); the tfb
    families return their length-0 prototype without basis
    ([\#323](https://github.com/tidyfun/tf/issues/323)).
  - Long data frames can be tibbles, and `id`, `arg` and `value` can mix
    names and column numbers.
  - [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
    gains a `list` method and a `domain` argument for `tf` input.
  - A list of equally sized matrices with functions in rows (and not 2
    columns) and the same column names is stacked like
    [`rbind()`](https://rdrr.io/r/base/cbind.html) in every family, with
    names from the row names and the grid from `arg` (a vector or a list
    of one vector) or the column names (before: only by
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
    also for different column names;
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) aborted).
    Matrices of different sizes or column names, or mixed with `NULL` or
    `NA` entries, abort informatively. 2-column matrices in a list are
    always (arg, value) pairs, in every family (before,
    [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
    stacked equally sized ones).
- Custom `method`s for
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) get a
  data frame whose `id` is a factor with levels in order of first
  appearance and must return one row of scores per level, in that order,
  and numeric `mu` (one value per `arg`), `efunctions` (one row per
  `arg`) and `scores` (one column per eigenfunction), as vectors,
  matrices or data frames;
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) now
  aborts with class `tf_error_fpc_scores` otherwise. Rebasing onto a
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  basis checks the dimensions of the univariate scores in the same way.
- [`fpc_wsvd()`](https://tidyfun.github.io/tf/reference/fpc_wsvd.md)
  (the default method of
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md))
  aborts with an informative error for fewer than 2 functions or when
  the centered data have no positive singular value (e.g. exactly
  constant data), and
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) for
  data observed at a single `arg` value (class `tf_error_fpc_too_few`);
  before, these failed with internal errors.
  [`fpc_wsvd()`](https://tidyfun.github.io/tf/reference/fpc_wsvd.md)
  computes the proportions of explained variance relative to the largest
  singular value, so it now also works for complete data of very small
  or large magnitude (e.g. `1e-180`)
  ([\#319](https://github.com/tidyfun/tf/issues/319)).
- Infinite values abort
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) (also
  with a custom `method`),
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md),
  [`tfb()`](https://tidyfun.github.io/tf/reference/tfb.md) and
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  onto a `tfb` (also a
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  basis) up front with class `tf_error_nonfinite_values`, naming the
  affected functions. Before, they gave `NA` functions with printed
  errors (penalized
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
  also from `tfd` and in
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)),
  internal errors (unpenalized and non-Gaussian
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md),
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)),
  all-`NA` results (`global = TRUE`) or silently fitted values (custom
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
  methods,
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  onto `tfb_fpc`, `NaN` scores for
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  onto `tfb_mfpc`).
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) still stores
  infinite values, and the constructors treat `NaN` values in their
  input as missing ([\#319](https://github.com/tidyfun/tf/issues/319)).
- `NA` functions keep their position in all basis representations
  ([\#321](https://github.com/tidyfun/tf/issues/321)):
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md),
  [`tfb()`](https://tidyfun.github.io/tf/reference/tfb.md),
  [`tfb_mv()`](https://tidyfun.github.io/tf/reference/tfb_mv.md),
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  and `vec_cast()` onto a `tfb` return `NA` entries where the input has
  `NA` functions, and fit the basis on the other functions only (before,
  they were dropped, imputed, replaced by the mean or aborted, depending
  on input type and basis). Raw input yielding `NA` functions now warns
  with class `tf_na_entries_created` like
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md); converting,
  re-evaluating or rebasing a `tf` whose `NA` functions exist already is
  silent in all families (also `tfd(<tf>)`, which warned before), only
  functions that become `NA` (no values left on the new `arg`) warn. So
  re-evaluating a `tf` on an empty `arg` gives `NA` functions (before: a
  length-0 vector;
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
  aborts), and
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  onto a
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  basis returns `NA` for curves without values on the basis’ grid
  (before: the mean). `vec_cast()` onto a `tfb` is lossy and still needs
  [`vctrs::allow_lossy_cast()`](https://vctrs.r-lib.org/reference/vctrs-conditions.html).
- Input consisting only of `NA` functions gives `NA` functions in a
  spline basis on the supplied grid for
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
  (also for summaries like [`mean()`](https://rdrr.io/r/base/mean.html))
  and for
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  onto an existing basis;
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md)
  aborts with class `tf_error_no_observed_values`
  ([\#321](https://github.com/tidyfun/tf/issues/321)).
- Spline fits that fail for single functions give `NA` functions with a
  `tf_warning_fit_failed` warning instead of printed error messages (or
  an error, for non-Gaussian families); `global = TRUE` aborts with
  class `tf_error_fit_failed` if all pilot fits fail
  ([\#321](https://github.com/tidyfun/tf/issues/321)).
- [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  fits on the curves observed in all components and returns curves that
  are `NA` in any component as `NA` in all components, instead of
  aborting;
  [`tfb_mv()`](https://tidyfun.github.io/tf/reference/tfb_mv.md) keeps
  component-specific `NA` functions
  ([\#321](https://github.com/tidyfun/tf/issues/321)).
- The `evaluator` of a `tfd` is evaluated once, where it is written (in
  the environment of the call to
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`as.tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md),
  [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md),
  [`tf_warp()`](https://tidyfun.github.io/tf/reference/tf_warp.md),
  [`tf_align()`](https://tidyfun.github.io/tf/reference/tf_align.md),
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md),
  … or `tf_evaluator<-`), and the stored function is re-used when `tfd`s
  are re-built from existing ones instead of looking up its name again
  ([\#323](https://github.com/tidyfun/tf/issues/323)). See the
  `evaluator` section of
  [`?tfd`](https://tidyfun.github.io/tf/reference/tfd.md) for the lookup
  and label rules. In detail:
  - `evaluator` also accepts `pkg::fn`, anonymous functions and
    functions passed on by wrappers or
    [`do.call()`](https://rdrr.io/r/base/do.call.html).
    `evaluator = NULL` selects the default for raw data and keeps the
    evaluator of the input where there is one (except for
    [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md),
    see below, and
    [`tf_invert()`](https://tidyfun.github.io/tf/reference/tf_invert.md),
    whose result is a new function with the default evaluator). Its
    signature (`x`, `arg`, `evaluations`, optionally `...`) is checked
    before it is stored or used.
  - [`as.tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
    [`as.tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md),
    [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md),
    [`tf_warp()`](https://tidyfun.github.io/tf/reference/tf_warp.md),
    [`tf_align()`](https://tidyfun.github.io/tf/reference/tf_align.md),
    [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md),
    [`tf_jiggle()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
    and
    [`tf_invert()`](https://tidyfun.github.io/tf/reference/tf_invert.md)
    have an explicit `evaluator` argument after `...`: it must be
    written out in full (abbreviations such as `eva =` are an error
    instead of being passed on to
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md)); an
    evaluator given by position is passed on to
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) as before.
  - The printed label is the name of the built-in evaluator if the
    function is one of them, however it was given; otherwise the string,
    bare name or `pkg::fn` that was given (with `" (local)"` appended
    for a local function masking a built-in), or `"<anonymous>"`.
  - Arithmetic compares evaluators as functions, not by their labels:
    the same function under two names gives no message, two different
    anonymous functions do.
    [`tf_combine()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
    now keeps the evaluator of its first `tfd` input (with the same
    message if the inputs differ) instead of using `tf_approx_linear`.
  - [`tf_warp()`](https://tidyfun.github.io/tf/reference/tf_warp.md),
    and
    [`tf_align()`](https://tidyfun.github.io/tf/reference/tf_align.md)
    with domain-preserving warps, store the evaluator of `x` (or the
    given one) in the result instead of `tf_approx_linear`
    ([`tf_align()`](https://tidyfun.github.io/tf/reference/tf_align.md)
    with other warps already stored that of `x`); their values are
    computed as before. So the aligned curves of
    [`tf_register()`](https://tidyfun.github.io/tf/reference/tf_register.md)
    (e.g. `method = "srvf"`, `"cc"` or domain-preserving `"affine"`
    warps) and
    [`tf_register_shape()`](https://tidyfun.github.io/tf/reference/tf_register_shape.md)
    now carry the evaluator of `x`, which is used for their later
    evaluation off the grid.
    [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md)
    applies an explicit `evaluator` to a list of `tfd`s, and
    [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
    stores a given `evaluator` also for `tfd` targets (there,
    `evaluator = NULL` stores `tf_approx_linear`, while the evaluator of
    `object` computes the values, as before);
    [`tf_jiggle()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
    stores a given `evaluator` instead of ignoring it.
    `tf_rebase(<tfb>, <tfd>, evaluator = fn)` works
    ([\#261](https://github.com/tidyfun/tf/issues/261)).
  - Objects whose stored label does not match their stored function keep
    using the stored function, except that `tfd`s re-built from objects
    with stored copies of built-in evaluators (e.g. saved with an older
    version) use the current built-in of that name.
- [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) decides
  whether raw data are regular in the same way for data frames,
  matrices, vectors and lists: the result is a `tfd_reg` whenever all
  non-`NA` functions are observed on the same grid
  ([`tfd.tf()`](https://tidyfun.github.io/tf/reference/tfd.md) with a
  list of per-function `arg`s still gives a `tfd_irreg`). Matrices and
  vectors whose missing values all sit at the same `arg`s therefore now
  give a `tfd_reg` on the reduced grid instead of a `tfd_irreg`
  ([\#314](https://github.com/tidyfun/tf/issues/314)). Their domain is
  unchanged, so e.g. `tf_integrate(tfd(c(NA, 1, 1)))` is now `NA` (the
  function is unobserved on part of its domain) instead of the integral
  over each function’s own observed range.
- Round trips through long data frames keep `NA` functions in place
  ([\#314](https://github.com/tidyfun/tf/issues/314)):
  - `as.data.frame(<tfd_irreg>, unnest = TRUE)` gives `NA` functions one
    row with `arg` and `value` `NA` (previously: no rows). Code
    computing e.g. `range(d$arg)` on such data needs `na.rm = TRUE`.
  - [`tfd.data.frame()`](https://tidyfun.github.io/tf/reference/tfd.md)
    keeps ids whose rows all have missing `value`s or `arg`s as `NA`
    functions instead of dropping them; only rows with a missing `id`
    are dropped. Values at missing `arg`s are treated as missing.
  - The long format does not store `domain` or `evaluator`: pass them to
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) to restore
    them.

### Bug fixes

- [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md)
  for `tfb` now aborts if `arg` is a list of different grids for each
  function, which a `tfb` cannot represent. Previously, all functions
  were silently evaluated on the first one. Use `tfd(object, arg = arg)`
  instead ([\#327](https://github.com/tidyfun/tf/issues/327)).
- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  and `tf_integrate(definite = FALSE)` for `tfb_spline` now store the
  `arg` they were computed on in the result. Previously,
  [`tf_arg()`](https://tidyfun.github.io/tf/reference/tfmethods.md) of
  the result still returned the `arg` of the input if these differed,
  and e.g. [`as.matrix()`](https://rdrr.io/r/base/matrix.html) failed.
- Antiderivatives of `tfb_spline` (`tf_integrate(definite = FALSE)`) are
  now correct everywhere, for all spline bases. Values at points that
  are not in
  [`tf_arg()`](https://tidyfun.github.io/tf/reference/tfmethods.md) were
  wrong and depended on which other points were evaluated in the same
  call; antiderivatives for thin plate bases (`bs = "tp"`, `"ts"`) were
  wrong on all points because integration started at the wrong point;
  and `lower` / `upper` inside the domain failed or gave wrong results.
  Basis functions are now integrated exactly (for cubic splines) instead
  of by the trapezoid rule on `arg`, so on-grid values change slightly
  as well ([\#328](https://github.com/tidyfun/tf/issues/328)).
- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  for `tfb_spline` with a new `arg` no longer moves the knots of the
  basis, which gave wrong derivatives if `arg` was spaced differently or
  covered a different range than the original grid, and failed for
  `arg`s with fewer than `k` points
  ([\#328](https://github.com/tidyfun/tf/issues/328)).
- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  for `tfb_spline` (with identity link) with a new `arg` now keeps the
  domain of the input instead of shrinking it to the range of `arg`
  ([\#328](https://github.com/tidyfun/tf/issues/328)).
- Curve, component and argument names that match formal arguments of
  [`rbind()`](https://rdrr.io/r/base/cbind.html),
  [`cbind()`](https://rdrr.io/r/base/cbind.html),
  [`c()`](https://rdrr.io/r/base/c.html),
  [`rbind.data.frame()`](https://rdrr.io/r/base/cbind.html),
  [`vctrs::data_frame()`](https://vctrs.r-lib.org/reference/data_frame.html),
  [`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html) or
  internal helpers (e.g. `"deparse.level"`, `"make.row.names"`,
  `"recursive"`, `".size"`, `".ptype"`, `"verbose"`) no longer break or
  silently corrupt `as.data.frame(unnest = TRUE)`, `x[i, j]`,
  `tf_where(return = "range")`,
  [`tf_combine()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md),
  `tf_integrate(definite = FALSE)`, the
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
  list and data frame methods,
  [`tfb()`](https://tidyfun.github.io/tf/reference/tfb.md) and
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) from
  `tfd`,
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md),
  and `tf_mv` summaries and conversions
  ([\#322](https://github.com/tidyfun/tf/issues/322)).
- Named `tf` operands of [`sum()`](https://rdrr.io/r/base/sum.html),
  [`prod()`](https://rdrr.io/r/base/prod.html) and of pointwise
  [`min()`](https://rdrr.io/r/base/Extremes.html),
  [`max()`](https://rdrr.io/r/base/Extremes.html) and
  [`range()`](https://rdrr.io/r/base/range.html) (i.e., without `depth`)
  are no longer matched to arguments of internal helpers:
  e.g. `sum(x, verbose = y)` used to silently ignore `y`, and
  `sum(x, op = y)` failed
  ([\#322](https://github.com/tidyfun/tf/issues/322)).
- `as.data.frame(unnest = TRUE)` now always has row names 1..N; for
  named `tf` vectors these used to be derived from the names (`"a.1"`,
  `"a.2"`, …) ([\#322](https://github.com/tidyfun/tf/issues/322)).
- Evaluating `tfb` objects on an empty grid via
  `tf_evaluate(x, numeric())` or `x[, numeric()]` now returns empty
  evaluations as for `tfd` instead of failing (also for non-identity
  links such as [`binomial()`](https://rdrr.io/r/stats/family.html)),
  and `as.matrix(x, arg = numeric())` returns an n x 0 matrix. Length-0
  prototypes such as
  [`tfb()`](https://tidyfun.github.io/tf/reference/tfb.md) and vectors
  of only `NA` entries without a basis
  (e.g. `rep(tfb(), length.out = 2)`) can now be evaluated on any valid
  explicit `arg` grid
  ([\#322](https://github.com/tidyfun/tf/issues/322)).
- [`tf_evaluate()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md)
  on `tfb` no longer returns evaluation vectors named by the grid
  values; this happened for `tfb_fpc` and for spline bases whose basis
  matrix has row names (e.g. `bs = "re"`), for per-curve grids and for a
  single curve on a shared grid
  ([\#322](https://github.com/tidyfun/tf/issues/322)).
- [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md),
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md),
  [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) and
  [`fpc_wsvd()`](https://tidyfun.github.io/tf/reference/fpc_wsvd.md)
  data frame methods now abort informatively for distinct ids that
  collapse to the same character label (e.g. numeric `1` and
  `1 + 1e-15`), instead of failing with a cryptic error or silently
  merging the functions
  ([\#322](https://github.com/tidyfun/tf/issues/322)).
- `tfb_spline(penalized = FALSE)` returned wrong fits for long data with
  a common grid whose rows were not sorted by `arg` within each function
  ([\#319](https://github.com/tidyfun/tf/issues/319)).
- [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) with
  a custom `method` attached the scores to the wrong ids when the ids
  were not in sorted order
  ([\#319](https://github.com/tidyfun/tf/issues/319)).
- [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md)
  of `tfb_mfpc` objects works for batches of new data that are all `NA`,
  and demoting a `tfb_mfpc` with `NA` curves (e.g. by arithmetic) no
  longer fails ([\#321](https://github.com/tidyfun/tf/issues/321)).
- Evaluators defined inside a function (given as a function or by name)
  can be used for
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`as.tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md),
  `tf_evaluator<-` and the functions that forward `...` to
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md), also after
  that function has returned; before, construction or later operations
  failed with “object not found”
  ([\#323](https://github.com/tidyfun/tf/issues/323)).
- Built-in evaluators given by name work with tf loaded but not attached
  also in `tfd(<tf>)`,
  [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md),
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md),
  [`tf_warp()`](https://tidyfun.github.io/tf/reference/tf_warp.md) and
  [`tf_align()`](https://tidyfun.github.io/tf/reference/tf_align.md)
  ([\#323](https://github.com/tidyfun/tf/issues/323)).
- [`lines()`](https://rdrr.io/r/graphics/lines.html) and
  [`points()`](https://rdrr.io/r/graphics/points.html) of `tf` and
  `tf_mv` objects without any non-`NA` function are a silent no-op
  instead of warning
  ([\#323](https://github.com/tidyfun/tf/issues/323)).
- [`tf_crosscov()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_crosscor()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  no longer fail if `y` is a single function and `x` has per-function
  `arg`s, i.e. is irregular
  ([\#318](https://github.com/tidyfun/tf/issues/318)).
- [`tf_fmean()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fvar()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fsd()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_crosscov()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_crosscor()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  compute the means of a `tfb` on each function’s own `arg` if `arg` is
  a list. Previously, all means (including those used for centering)
  were computed on the first function’s `arg`, which biased the results
  or failed with an error about integration limits; the latter also
  happened for `arg` on a subinterval of the domain
  ([\#318](https://github.com/tidyfun/tf/issues/318)).
- Function-wise summaries of `tf_mv`
  ([`tf_fmean()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fvar()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fsd()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fmax()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fmin()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fmedian()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_frange()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fwise()`](https://tidyfun.github.io/tf/reference/functionwise.md))
  use each component’s own `arg` by default. Previously, they silently
  evaluated all functions on the `arg` of a single function if all
  components were irregular with shared `arg`s and the names of the
  functions were the component names
  ([\#318](https://github.com/tidyfun/tf/issues/318)).
- [`tf_crosscov()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_crosscor()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  accept domains that differ only in storage type (integer vs. double),
  and return empty results instead of failing if one input has length 0
  and the other length 0 or 1 (with compatible domains and a valid
  `arg`) ([\#318](https://github.com/tidyfun/tf/issues/318)).
- [`tfd.data.frame()`](https://tidyfun.github.io/tf/reference/tfd.md)
  now detects duplicated `(id, arg)` pairs up front and aborts with an
  informative error naming the affected ids and `arg` values, telling
  exact duplicate rows apart from conflicting values, instead of a
  cryptic `purrr` index error from deep inside the constructor
  ([\#311](https://github.com/tidyfun/tf/issues/311)).
- [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) constructors
  now handle missing values the same way
  ([\#314](https://github.com/tidyfun/tf/issues/314)), which fixes
  several cases that created corrupt `tfd_reg` objects or errored:
  - missing evaluations are dropped together with their `arg`; entries
    without any observed value become `NA` functions. Previously,
    [`tfd.data.frame()`](https://tidyfun.github.io/tf/reference/tfd.md)
    could build a `tfd_reg` whose grid did not fit its values, e.g. with
    a leading all-`NA` function on another grid or `NA`s at `arg`s that
    only some functions have, and kept `NA`s inside `tfd_reg` objects.
  - data frames and lists of (`arg`, `value`) pairs observed on the same
    grid give a `tfd_reg` regardless of row order (see “Changed
    behaviour”).
  - [`tfd.list()`](https://tidyfun.github.io/tf/reference/tfd.md) no
    longer moves values to the wrong `arg` for vectors with `NA`s and no
    `arg` (e.g. `list(c(1, NA, 3), c(4, NA, 6))` was stored on
    `arg = 1:2`), and accepts `NA` entries and (`arg`, `value`) pairs
    without observed values next to 2-column entries.
  - the default domain is the range of all supplied finite `arg`s,
    including those of missing values and `NA` functions; only observed
    `arg`s must lie inside an explicit `domain`.
  - all-`NA` input (incl. `tfd(NA)`) gives valid vectors of `NA`
    functions on the supplied grid, and
    [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) on such
    vectors works. Data frames without any usable `id` and empty input
    give valid length-0 prototypes, also with a supplied `arg`.
    Non-numeric `arg`s and invalid explicit domains (also in
    [`tfd.tf()`](https://tidyfun.github.io/tf/reference/tfd.md), which
    used to replace them by their range) now error in the constructor.
  - [`tfd.tf()`](https://tidyfun.github.io/tf/reference/tfd.md) and
    [`is.na()`](https://rdrr.io/r/base/NA.html) handle objects from
    earlier versions that store `NA` evaluations: these are dropped
    before re-evaluating on a new `arg`, instead of being interpolated
    or turning the whole function into `NA`.
  - `NA` rows that duplicate an observed `(id, arg)` in
    [`tfd.data.frame()`](https://tidyfun.github.io/tf/reference/tfd.md)
    are dropped, as for irregular data, instead of being reported as
    duplicates.
- [`c()`](https://rdrr.io/r/base/c.html)/`vec_c()` of `tfd_reg`s no
  longer treats clearly different grids as equal, which put values at
  the wrong `arg`: single-point grids (e.g. after dropping missing
  values) must match up to float noise relative to the domain’s width,
  and multi-point grids are compared by absolute differences (at most a
  tenth of their spacing) instead of relative ones, so grids far from 0
  (e.g. `1e9 + c(0, 1, 2)` and `1e9 + c(0, 1, 3)`) are no longer merged.
- [`tf_evaluate()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md)
  on `tfd` returns stored values only for requested `arg`s that coincide
  with stored ones up to float noise relative to the domain’s width;
  previously a tolerance relative to the size of `arg` returned values
  from other `arg`s far from 0 (e.g. at `1e15 + 1` the value at `1e15`).
- `as.data.frame(<length-0 tf>, unnest = TRUE)` returns a 0-row data
  frame instead of erroring.
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) of only `NA`
  functions errors informatively, or draws an empty panel if `ylim`
  (and, for an unknown domain, `xlim`) is given.
- [`tf_combine()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
  keeps `NA` functions of irregular inputs at their position; it used to
  move functions observed only in later inputs to the end and drop
  functions missing from all inputs.
- `as.data.frame(<tf_mv>, unnest = TRUE, grids = "component")` no longer
  errors if a component has only `NA` functions.
- `tfd(list())` returns the length-0 prototype instead of erroring with
  “subscript out of bounds”
  ([\#296](https://github.com/tidyfun/tf/issues/296)).
- [`tf_evaluate()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md)
  on `tfb` objects (and hence `f[i, j]`) no longer errors when
  evaluating at a single `arg` value that is not on the original grid
  ([\#302](https://github.com/tidyfun/tf/issues/302)).
- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  on `tfd` no longer fails with “Evaluations must be inside the domain”
  for grids whose endpoints do not round-trip through
  [`colnames()`](https://rdrr.io/r/base/colnames.html),
  e.g. `seq(0, 2 * pi, length.out = 101)`
  ([\#310](https://github.com/tidyfun/tf/issues/310)).
- `as.data.frame(<tf_mv>, unnest = TRUE)` honours `interpolate = FALSE`
  on the default union grid, returning `NA` where a component was not
  observed, like [`as.matrix()`](https://rdrr.io/r/base/matrix.html)
  does ([\#303](https://github.com/tidyfun/tf/issues/303)).
- [`rep()`](https://rdrr.io/r/base/rep.html) and `[[` work on `tf_mv`
  vectors; `f[[i]]` returns the `i`-th curve as a length-1 `tf_mv`
  ([\#304](https://github.com/tidyfun/tf/issues/304)).
- `tf_evaluate(<tf_mv>, arg = list(...))` recycles a length-1 `arg` list
  to all curves, as the univariate method does
  ([\#305](https://github.com/tidyfun/tf/issues/305)).
- Cumulative
  [`tf_arclength()`](https://tidyfun.github.io/tf/reference/tf_arclength.md)
  keeps the object’s domain, so
  [`tf_reparam_arclength()`](https://tidyfun.github.io/tf/reference/tf_geom.md)
  works when `domain` is wider than `range(arg)`
  ([\#306](https://github.com/tidyfun/tf/issues/306)).
- [`tf_depth()`](https://tidyfun.github.io/tf/reference/tf_depth.md)
  returns `NA` for curves that are not completely observed on the common
  grid instead of silently returning fewer values than curves;
  `tf_depth(<tf_mv>)` no longer crashes on such input, and the
  depth-based summaries (`median`, `summary`, `fivenum`) rank the curves
  with finite depth. All-incomplete input gives an informative error
  ([\#307](https://github.com/tidyfun/tf/issues/307)).
- `max(0, f)`, `sum(0, f)` etc. with a `tf_mv` in a non-leading position
  now error, like they do for univariate `tf`, instead of returning a
  number silently computed from internal curve indices. (R only
  dispatches the `Summary` group on the first argument, so put the
  `tf_mv` first.) ([\#308](https://github.com/tidyfun/tf/issues/308))

### Internal

- Lookup constants are defined inside the functions that use them, which
  also fixes the roxygen block of
  [`summary.tf_registration()`](https://tidyfun.github.io/tf/reference/tf_registration.md)
  (`document()` exported a constant instead of the S3 method)
  ([\#316](https://github.com/tidyfun/tf/issues/316)).
- [`tf_evaluate.tfb()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md)
  with a per-curve list of `arg` values builds the basis design matrix
  once on the union of all requested values instead of once per curve.
- Internal deduplication: shared helpers for NULL-propagating
  element-wise operations (`op_or_null()`), irregular `(arg, value)`
  pairing (`irreg_pairs()`), derivative assembly, registration backends,
  printing of `tf` entries and plotting grids;
  [`tf_integrate.tfd()`](https://tidyfun.github.io/tf/reference/tf_integrate.md)
  handles `NA` entries in a single code path; `new_tfb_fpc()` reuses the
  MFPCA component assembler. No user-visible changes.

## tf 0.5.0

CRAN release: 2026-07-14

### Internal

- [`tf_rgp()`](https://tidyfun.github.io/tf/reference/tf_rgp.md) no
  longer depends on `mvtnorm` or `pracma`. GP draws are now generated by
  a direct eigen-based sampler (the symmetric square root
  `V D^{1/2} V^T` of the covariance) that reproduces the previous
  `mvtnorm::rmvnorm(method = "eigen")` draws bit-for-bit under
  [`set.seed()`](https://rdrr.io/r/base/Random.html) and handles
  rank-deficient kernels (e.g. squared-exp with zero nugget) correctly.
  `tf_smooth.tfd(method = "savgol")` now inlines a small Savitzky–Golay
  filter in place of the
  [`pracma::savgol()`](https://rdrr.io/pkg/pracma/man/savgol.html)
  dependency.

### Bug fixes

- [`tf_evaluate()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md)
  no longer returns values at the wrong positions when the requested arg
  contains duplicates
  ([\#236](https://github.com/tidyfun/tf/issues/236)).
- `tf_integrate(f, definite = FALSE)` for irregular `tfd` with n \> 1 no
  longer crashes; the antiderivative’s per-curve grids are kept as a
  list ([\#237](https://github.com/tidyfun/tf/issues/237)).
- [`Math.tfd()`](https://tidyfun.github.io/tf/reference/tfgroupgenerics.md)
  /
  [`Math.tfb()`](https://tidyfun.github.io/tf/reference/tfgroupgenerics.md)
  now forward `...` to the underlying op so `round(x, digits)`,
  `log(x, base)`, `signif(x, digits)`, etc. honor their extra arguments
  instead of silently dropping them
  ([\#246](https://github.com/tidyfun/tf/issues/246)).
- [`tf_integrate()`](https://tidyfun.github.io/tf/reference/tf_integrate.md)
  on irregular `tfd` no longer silently returns `NA` under default
  limits; for irregular input the defaults are now each curve’s own
  observed arg range (i.e., the range of its
  [`tf_arg()`](https://tidyfun.github.io/tf/reference/tfmethods.md)
  values). Pass explicit `lower` / `upper` (or an extrapolating
  evaluator) to override
  ([\#253](https://github.com/tidyfun/tf/issues/253)).

### Vector-valued functional data

This release introduces first-class support for vector-valued
(multivariate) functional data – functions whose codomain is `R^d` –
alongside the existing univariate `tfd`/`tfb` classes.

- [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md) and
  [`tfb_mv()`](https://tidyfun.github.io/tf/reference/tfb_mv.md): new
  `vctrs`-based S3 classes for vector-valued functional data, holding
  several component functions per observation on a shared domain.
  Constructors accept named lists of `tfd`/`tfb` vectors or list-columns
  of matrices.
- [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  implements multivariate functional principal component analysis (Happ
  & Greven, 2018) for `tf_mv` data: a single set of scalar scores per
  curve shared across all components, with vector-valued eigenfunctions.
  Component weighting is configurable (`"inverse_variance"` default,
  `"snr"`, `"equal"`, or user-supplied). New data can be projected onto
  a fitted basis via
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md) /
  `vec_cast()`. Accessors
  [`tf_mfpc_scores()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md),
  [`tf_mfpc_efunctions()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  and the predicate
  [`is_tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md).
- Multivariate registration:
  [`tf_register()`](https://tidyfun.github.io/tf/reference/tf_register.md)
  gains `method = "srvf_mv"` for jointly aligning the components of
  `tf_mv` curves via the multivariate SRVF framework, and
  [`tf_register_shape()`](https://tidyfun.github.io/tf/reference/tf_register_shape.md)
  provides elastic shape registration
  (rotation/translation/scale-invariant) via `fdasrvf`.
- New geometry verbs for `tf_mv` (and where meaningful for univariate
  `tf`):
  [`tf_norm()`](https://tidyfun.github.io/tf/reference/tf_geom.md),
  [`tf_inner()`](https://tidyfun.github.io/tf/reference/tf_geom.md),
  [`tf_tangent()`](https://tidyfun.github.io/tf/reference/tf_geom.md),
  [`tf_arclength()`](https://tidyfun.github.io/tf/reference/tf_arclength.md).
- Component accessors
  ([`tf_ncomp()`](https://tidyfun.github.io/tf/reference/tf_mv_methods.md),
  [`tf_components()`](https://tidyfun.github.io/tf/reference/tf_mv_methods.md),
  [`tf_component()`](https://tidyfun.github.io/tf/reference/tf_mv_methods.md)),
  [`tf_split()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
  /
  [`tf_combine()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
  extensions and `[`/`[[` methods for extracting, replacing and
  recombining components.
- Function-wise scalar summaries
  [`tf_fmean()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fvar()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_fsd()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  return component-wise matrices for `tf_mv` objects.
- [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md),
  [`tf_fwise()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_sparsify()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
  and
  [`tf_jiggle()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
  now have component-wise `tf_mv` methods;
  [`tf_sparsify()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
  and
  [`tf_jiggle()`](https://tidyfun.github.io/tf/reference/tf_jiggle.md)
  keep shared component grids by default via `same_arg = TRUE`.
- [`tf_where()`](https://tidyfun.github.io/tf/reference/tf_where.md) /
  [`tf_anywhere()`](https://tidyfun.github.io/tf/reference/tf_where.md)
  work on `tf_mv` objects with *joint* conditions across components,
  referenced by name (e.g. `tf_where(f, x > 0 & y < 1)`); there is no
  `value` column for `tf_mv` input. Components must share a common grid,
  or `arg` must be supplied explicitly.
- [`quantile()`](https://rdrr.io/r/stats/quantile.html) works on `tf_mv`
  objects, returning the *component-wise* pointwise quantiles: a `tf_mv`
  with one curve per requested probability in `probs`, exactly as
  `quantile.tf()` does per component (`na.rm` / `probs` / `type` are
  forwarded).
- [`points()`](https://rdrr.io/r/graphics/points.html) works on `tf_mv`
  objects, mirroring
  [`lines.tf_mv()`](https://tidyfun.github.io/tf/reference/plot.tf_mv.md):
  in `"trajectory"` mode (`d == 2`) it overlays the paired
  `(x(t), y(t))` points with per-curve graphical-parameter recycling; in
  `"facet"` mode it overlays each component onto the current device.
- [`tf_depth()`](https://tidyfun.github.io/tf/reference/tf_depth.md)
  gains a `tf_mv` method: a weighted componentwise aggregation of the
  (centrality) univariate depths, with a `weights` argument mirroring
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  (`"equal"` default, `"inverse_variance"`, or a numeric vector). The
  up-down ordering index `"MHI"` has no canonical vector-valued analogue
  and aborts with a pointer to
  [`tf_order()`](https://tidyfun.github.io/tf/reference/tf_order.md)
  ([\#273](https://github.com/tidyfun/tf/issues/273)).
- [`median()`](https://rdrr.io/r/stats/median.html),
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`fivenum()`](https://tidyfun.github.io/tf/reference/fivenum.md) on
  `tf_mv` now select *observed* vector-valued curves via a single
  joint-depth index (one curve across all components), fixing the
  previous component-wise “chimera” where each component could come from
  a different observation. Pointwise entries (mean, min/max, the
  central-half range) remain component-wise
  ([\#273](https://github.com/tidyfun/tf/issues/273)).
- New generic
  [`tf_order()`](https://tidyfun.github.io/tf/reference/tf_order.md)
  with a `tf_mv` method: `tf_order(f, by = "norm")` (or
  `by = <component name>`) orders vector-valued curves by an explicit
  scalar reduction. [`sort()`](https://rdrr.io/r/base/sort.html),
  [`rank()`](https://tidyfun.github.io/tf/reference/tf_order.md) and
  [`xtfrm()`](https://rdrr.io/r/base/xtfrm.html) remain permanently
  undefined for `tf_mv` – there is no canonical total order on `R^d` –
  so base
  [`sort()`](https://rdrr.io/r/base/sort.html)/[`order()`](https://rdrr.io/r/base/order.html)/[`rank()`](https://tidyfun.github.io/tf/reference/tf_order.md)
  fail fast rather than fabricate an order
  ([\#273](https://github.com/tidyfun/tf/issues/273)).

#### Contract change

- [`is_tf()`](https://tidyfun.github.io/tf/reference/tfmethods.md) now
  returns `TRUE` for `tf_mv` as well as univariate `tfd`/`tfb`. Code
  that branched on
  [`is_tf()`](https://tidyfun.github.io/tf/reference/tfmethods.md) to
  mean “univariate `tf`” should switch to the new predicate
  [`is_tf_1d()`](https://tidyfun.github.io/tf/reference/tfmethods.md).
- `"arg"` and `"id"` are reserved and cannot be used as component names
  – they collide with the grid and curve-id columns of long-format
  conversions.
- Constructing a `tf_mv` from components with differing domains now
  *warns* when widening `tfd` components to the union domain
  (evaluations outside the observed range are `NA`) and *aborts* for
  `tfb` components, where basis evaluation outside the fitted range
  would extrapolate, i.e. fabricate values.
- Component-wise operations on a `tfb_mfpc`
  ([`tf_smooth()`](https://tidyfun.github.io/tf/reference/tf_smooth.md),
  [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md),
  [`tf_zoom()`](https://tidyfun.github.io/tf/reference/tf_zoom.md),
  [`tf_integrate()`](https://tidyfun.github.io/tf/reference/tf_integrate.md),
  [`mean()`](https://rdrr.io/r/base/mean.html)/[`sd()`](https://tidyfun.github.io/tf/reference/tfsummaries.md)/[`var()`](https://tidyfun.github.io/tf/reference/tfsummaries.md),
  `Summary` group generics) now consistently demote to valid
  per-component `tfb_fpc` representations with a one-time warning, like
  arithmetic already did – previously they silently produced objects
  that abort on later use.
- [`tf_fmax()`](https://tidyfun.github.io/tf/reference/functionwise.md),
  [`tf_fmin()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  and
  [`tf_fmedian()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  on `tf_mv` return an `n x d` curves-x-components matrix like
  [`tf_fmean()`](https://tidyfun.github.io/tf/reference/functionwise.md)/[`tf_fsd()`](https://tidyfun.github.io/tf/reference/functionwise.md)
  (previously: a misnamed interleaved vector).
- [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md) and
  [`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  abort informatively when the input contains completely missing curves
  (partially missing evaluations continue to be handled by the
  soft-impute SVD); re-scoring new data with `NA` curves via
  [`tf_rebase()`](https://tidyfun.github.io/tf/reference/tf_rebase.md) /
  `vec_cast()` yields `NA` scores and `NA` entries.

#### Tabular export of components on differing grids

- `as.data.frame.tf_mv(unnest = TRUE)` gains a `grids` argument
  controlling where components are evaluated when they live on different
  argument grids: `"union"` (default, previous behavior) evaluates every
  component on each curve’s union grid, interpolating inside the
  observed range; `"component"` evaluates each component strictly on its
  own grid (or on `arg`), so no values are fabricated where a component
  was not observed – the faithful export used by `tidyfun::tf_unnest()`.
  For shared grids both agree.

### More bug fixes (pre-release review)

- Empty prototypes
  ([`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md),
  [`tfb()`](https://tidyfun.github.io/tf/reference/tfb.md),
  `tfd_mv(list())` and friends) carry the sentinel domain `c(NA, NA)`
  and now combine cleanly with populated vectors in all `vctrs` paths
  (`vec_c()`, `vec_rbind()`, [`c()`](https://rdrr.io/r/base/c.html),
  casts) – binding rows onto an initially empty `tf` column works again.
- [`tfb_mv()`](https://tidyfun.github.io/tf/reference/tfb_mv.md) on an
  existing `tfb_mv` with an explicit `basis` argument re-fits in the
  requested basis instead of silently returning the old one; changing
  the basis kind converts through
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md).
- [`tfb_mv()`](https://tidyfun.github.io/tf/reference/tfb_mv.md)/[`tfb_mfpc()`](https://tidyfun.github.io/tf/reference/tfb_mfpc.md)
  on raw lists/arrays route constructor arguments (`arg`, `domain`) and
  basis arguments to the right place instead of forwarding everything
  everywhere.
- [`tfd_mv()`](https://tidyfun.github.io/tf/reference/tfd_mv.md) on 3-d
  arrays keeps length-1 curve/arg margins and curve names.
- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  and
  [`tf_integrate()`](https://tidyfun.github.io/tf/reference/tf_integrate.md)
  on `tf_mv` accept per-component `arg` lists, consistent with
  [`tf_interpolate()`](https://tidyfun.github.io/tf/reference/tf_interpolate.md).
- `Summary` group generics on `tf_mv` no longer recycle `NA` masks
  across operands of different lengths.
- [`tf_arclength()`](https://tidyfun.github.io/tf/reference/tf_arclength.md):
  `method = "polyline"` honors `lower`/`upper` without creating
  near-duplicate vertices, and `method = "derive"` no longer NA-poisons
  irregular curves that do not span the full domain.
- Indefinite
  [`tf_integrate()`](https://tidyfun.github.io/tf/reference/tf_integrate.md)
  on irregular `tfd` snaps user-supplied limits to (almost-)coinciding
  grid points instead of constructing invalid objects.
- [`tf_register()`](https://tidyfun.github.io/tf/reference/tf_register.md)
  works for `tf_mv` inputs whose components live on different grids;
  [`tf_register_shape()`](https://tidyfun.github.io/tf/reference/tf_register_shape.md)
  returns a user-supplied `template` unchanged from
  [`tf_template()`](https://tidyfun.github.io/tf/reference/tf_registration.md);
  single-component `srvf_mv` delegates to univariate elastic
  registration and template-free single-curve registration is rejected
  with an explanation instead of crashing inside `fdasrvf`.

## tf 0.4.1

CRAN release: 2026-04-07

### Bug fixes

- replace blanket `checkmate` namespace imports with selective imports
  to avoid new R-devel warnings from upstream `rlang` exports
  (`check_string()` and `check_data_frame()`)

## tf 0.4.0

CRAN release: 2026-03-17

### New features

- [`tf_register()`](https://tidyfun.github.io/tf/reference/tf_register.md)
  & co implement registration methods (SRVF, affine, landmark,
  continuous-criterion) for aligning functions and analyzing phase
  variability. Returns a new `tf_registration` class with accessors
  [`tf_aligned()`](https://tidyfun.github.io/tf/reference/tf_registration.md),
  [`tf_inv_warps()`](https://tidyfun.github.io/tf/reference/tf_registration.md),
  [`tf_template()`](https://tidyfun.github.io/tf/reference/tf_registration.md).
- [`tf_depth()`](https://tidyfun.github.io/tf/reference/tf_depth.md) now
  implements five functional depth methods: MBD (default), MHI, FM
  (Fraiman-Muniz), FSD (Functional Spatial Depth), and RPD (Regularized
  Projection Depth). MHI ranks functions from lowest (0) to highest (1);
  all other depths are scaled from 0 (most extreme) to 1 (most central).
  MBD is now scaled to \[0, 1\] instead of \[0, 0.5\].
- [`tf_split()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
  /
  [`tf_combine()`](https://tidyfun.github.io/tf/reference/tf_splitcombine.md)
  for splitting functions into sub-domain fragments and re-combining
  them
- [`tf_rgp()`](https://tidyfun.github.io/tf/reference/tf_rgp.md) gains a
  `"brownian_bridge"` covariance option and can generate irregular data
  via the new `irreg` argument
- [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
  now converts [`fda::fd`](https://rdrr.io/pkg/fda/man/fd.html) and
  `fda::fdSmooth` objects directly
- `mgcv`-style Fourier basis constructor for use in
  [`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
- sparklines in [`print()`](https://rdrr.io/r/base/print.html) /
  [`format()`](https://rdrr.io/r/base/format.html) for all `tf` subtypes
- [`tf_where()`](https://tidyfun.github.io/tf/reference/tf_where.md) now
  defaults to `arg = tf_arg(x)`, consistent with other functions
- [`as.matrix()`](https://rdrr.io/r/base/matrix.html) for irregular
  `tfd` now always interpolates to a common grid

### Bug fixes

- [`tf_derive()`](https://tidyfun.github.io/tf/reference/tf_derive.md)
  for `tfd` objects now uses second-order accurate finite differences,
  preserving the original domain and grid
  ([\#59](https://github.com/tidyfun/tf/issues/59))
- major overhaul of NA handling: NA entries are now consistently
  represented as `NULL` internally; fixes for
  [`tf_arg()`](https://tidyfun.github.io/tf/reference/tfmethods.md),
  [`tf_evaluate()`](https://tidyfun.github.io/tf/reference/tf_evaluate.md),
  [`tf_smooth()`](https://tidyfun.github.io/tf/reference/tf_smooth.md),
  [`tfd()`](https://tidyfun.github.io/tf/reference/tfd.md) conversion,
  [`is.na()`](https://rdrr.io/r/base/NA.html), printing, and arithmetic
  with NA entries
- fix
  [`summary.tf()`](https://tidyfun.github.io/tf/reference/tfsummaries.md)
  returning wrong central range
- fix `tfd` domain enforcement for length-1 data
  ([\#139](https://github.com/tidyfun/tf/issues/139))
- fix printing for empty `tfb` objects and all-NA vectors

### Other changes

- `tf_derive` and `tf_integrate` can now handle `tfb` with non-identity
  link functions by falling back to `tfd`-calculus methods (and
  returning `tfd` objects).
- `tfd_irreg` arithmetic now operates on intersection of arg-values
  instead of failing when arg-values are not identical
- `tfb` arithmetic fix
- dropped `glue` dependency in favour of `cli` / `sprintf`; replaced
  [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) with
  informative
  [`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html)
  throughout
- use
  [`vctrs::vec_arith()`](https://vctrs.r-lib.org/reference/vec_arith.html)
  for group generics, `vctrs` utils in `[.tf`
- various internal performance improvements
- use `air` formatter for all R code

## tf 0.3.4

CRAN release: 2024-05-22

- bug fix: normalize `tf_crosscov` correctly

## tf 0.3.3

CRAN release: 2024-03-28

- `tf_rebase` behaves more consistently on (irregular) data with
  different lengths
- avoid CRAN issues by streamlining `tfb_fpc` example and skipping
  `tf_rebase` tests
