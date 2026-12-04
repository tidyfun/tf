# warn about NA functions that are not NA functions of the input already
# (`na_known`, for tf input; D2)
warn_new_na_entries <- function(is_na, na_known = NULL) {
  new_na <- if (is.null(na_known)) is_na else is_na & !na_known
  if (any(new_na)) {
    warn_na_entries_created(which(new_na))
  }
  invisible(NULL)
}

warn_na_entries_created <- function(na_indices) {
  n_entries <- length(na_indices)
  entry_label <- if (n_entries == 1) "entry" else "entries"
  function_label <- if (n_entries == 1) "function" else "functions"
  index_label <- if (n_entries == 1) "index" else "indices"
  shown_indices <- head(na_indices, 10)
  shown_string <- paste(shown_indices, collapse = ", ")
  if (n_entries > 10) {
    shown_string <- paste0(shown_string, ", ...")
  }
  cli::cli_warn(
    c(
      "{n_entries} {.code NA} {entry_label} (empty {function_label}) created.",
      i = "Affected {index_label}: {shown_string}"
    ),
    class = "tf_na_entries_created"
  )
}

assert_domain <- function(domain, .var.name = "domain") {
  assert_numeric(
    domain,
    finite = TRUE,
    any.missing = FALSE,
    sorted = TRUE,
    len = 2,
    unique = TRUE,
    .var.name = .var.name
  )
}

new_tfd <- function(
  arg = NULL,
  datalist = NULL,
  regular = TRUE,
  domain = NULL,
  evaluator,
  shared = NULL,
  ids = NULL,
  na_known = NULL,
  call = caller_env()
) {
  # `evaluator` is a resolved (function, label) pair, see R/evaluator.R:
  # nothing is looked up by name here (#323)
  evaluator <- evaluator %||% default_evaluator()
  stopifnot(is_resolved_evaluator(evaluator))
  canon <- tf_canonicalize(
    arg,
    datalist,
    domain = domain,
    regular = regular,
    shared = shared,
    ids = ids,
    call = call
  )
  new_tfd_from_canon(
    canon,
    evaluator$fun,
    evaluator$name,
    na_known = na_known
  )
}

# How missing values are handled -- the same for all constructors:
# * NA evaluations are not stored: they are dropped together with their
#   `arg`. Entries without any observed value become NA functions (`NULL`).
# * The result is regular if the caller allows it (`regular = TRUE`) and all
#   non-NA functions are observed on the same (sorted) grid.
# * The default domain is the range of all supplied (finite) `arg` values,
#   including those of missing evaluations and of NA functions. Only the
#   `arg`s of observed values must lie inside the domain.
# `na_known`: entries that were NA functions in the input already (tf input):
# only newly created NA functions warn (D2)
new_tfd_from_canon <- function(canon, evaluator_f, evaluator, na_known = NULL) {
  n <- length(canon$entries)
  is_na <- canon_is_na(canon)
  new_na <- if (is.null(na_known)) is_na else is_na & !na_known
  if (!n || all(is_na)) {
    # length-0 prototype (sentinel domain `c(NA_real_, NA_real_)` if unknown,
    # as for the S4 prototype in R/tf-s4.R) or a vector of NA functions, on
    # the supplied grid
    domain <- canon$domain %||% canon$supplied_range
    data <- vector("list", n)
    names(data) <- canon$names
    if (any(new_na)) {
      warn_na_entries_created(which(new_na))
    }
    return(new_vctr(
      data,
      arg = if (canon$regular) list(canon$grid) else numeric(0),
      domain = domain,
      evaluator = evaluator_f,
      evaluator_name = evaluator,
      class = c(if (canon$regular) "tfd_reg" else "tfd_irreg", "tfd", "tf")
    ))
  }
  assert_string(evaluator)
  # (the signature of `evaluator_f` is checked where it is resolved, see
  # R/evaluator.R)
  domain <- canon_domain(canon, "supplied")
  if (any(new_na)) {
    warn_na_entries_created(which(new_na))
  }
  if (canon$regular) {
    datalist <- map(canon$entries, "value")
    arg <- list(canon$entries[[which(!is_na)[1]]]$arg)
    class <- "tfd_reg"
  } else {
    datalist <- canon$entries
    arg <- numeric(0)
    class <- "tfd_irreg"
  }
  names(datalist) <- canon$names
  ret <- new_vctr(
    datalist,
    arg = arg,
    domain = domain,
    evaluator = evaluator_f,
    evaluator_name = evaluator,
    class = c(class, "tfd", "tf")
  )
  assert_arg(tf_arg(ret), ret)
  ret
}

#------------------------------------------------------------------------------

#' Constructors for vectors of "raw" functional data
#'
#' Various constructor methods for `tfd`-objects.\cr
#' `tfd` objects contain vectors of function evaluations at observed `arg`-values,
#' either all at the same `arg`-values (`tfd_reg`) or at different `arg`-values (`tfd_irreg`).
#' `NA`-functions are represented by `NULL`-entries in that list.
#'
#' @details
#' `tfd`-objects are list-`vctrs` of numeric vectors containing function
#' evaluations.
#'
#' **Missing values**: `NA` evaluations are not stored, they are dropped
#' together with their `arg` values. Functions without any observed value
#' become `NA` functions. For data frames, matrices, vectors and lists, the
#' result is regular (`tfd_reg`) if all non-`NA` functions are observed on the
#' same grid (`tfd.tf` with a list of `arg` vectors gives irregular data). So an `arg`
#' where *all* functions are `NA` drops out of the grid and evaluating the
#' functions there interpolates, as everywhere between grid points. The
#' default `domain` is the range of all supplied `arg` values, including those
#' of missing evaluations. When re-evaluating a `tf` on new `arg` values
#' (`tfd(x, arg = ...)`), functions that were `NA` in `x` stay `NA` silently,
#' new `NA` functions (without values on the new `arg`) give a
#' `tf_na_entries_created` warning, as for raw input.
#'
#' **Input shapes** are canonicalized the same way by `tfd()`, [tfb_spline()]
#' and [tfb_fpc()]: functions (and their names) are in the order of first
#' appearance of their `id` in long data (unused factor levels are ignored),
#' names come from `data` (row names, ids or list names, never from `arg`)
#' and are repaired with `vctrs::vec_as_names(repair = "unique")`, unnamed
#' input stays unnamed. Duplicated values in a shared `arg` grid and
#' duplicated (`id`, `arg`) pairs in long data are an error.
#' Empty input gives a length-0 prototype on the sorted, unique, finite `arg`
#' values, if any are supplied.
#'
#' **Lists** are read the same way by `tfd()`, [tfb_spline()] and
#' [tfb_fpc()]: 2-column matrices or data frames are (`arg`, value) pairs,
#' one per function. Vectors are evaluations on `arg` or, without `arg`, on
#' index positions (`tfd()`, with a warning) or, for the `tfb` constructors,
#' on the grid given by their names if all observed vectors have the same
#' names (numbers or names ending in numbers, like the column names of a
#' matrix), else on index positions. Without `arg`, observed vectors of
#' different lengths (or, for the `tfb` constructors, with different names)
#' are an error. Equally sized matrices with the same column names
#' (functions in rows) are stacked like [rbind()], on `arg` (a vector or a
#' list of one vector) or the grid given by their column names. `NULL`, `NA`
#' and all-`NA` entries are `NA` functions and don't change the grid of the
#' other functions.
#'
#' **`evaluator`**: a function with signature `function(x, arg, evaluations)`
#' that returns the functions' (approximated/interpolated) values at locations
#' `x` based on the function `evaluations` available at locations `arg`.
#' * *Forms*: a bare name (`evaluator = my_ev`), `pkg::fn`, a string naming a
#'   function (`evaluator = "my_ev"`), or any other expression that returns a
#'   function (e.g. an anonymous function). Its arguments must be `x`, `arg`
#'   and `evaluations` (in any order), optionally plus `...`.
#' * *Lookup*: the argument is evaluated once, where it is written, i.e. in the
#'   environment of the call to the tf function (`tfd()`, [as.tfd()],
#'   [tfd_mv()], [tf_interpolate()], [tf_warp()], [tf_rebase()], ...), so
#'   evaluators defined inside a function work. A bare name or a string is
#'   looked up as a *function* from there upwards, as for any function call in
#'   R (so a local function masks a built-in of the same name, and objects of
#'   that name that are not functions, including `NULL`, are skipped), and
#'   finally in \pkg{tf}'s namespace (so built-ins also work if \pkg{tf} is
#'   not attached). As before, a string may also name a variable that holds
#'   the name of the function (one level of indirection). A string is
#'   resolved where the tf function is called: if your own wrapper passes on a
#'   *name* of a function defined in its caller, it is not found -- pass the
#'   function itself instead. The same holds for methods of these generics
#'   in other packages that have their own `evaluator` argument and pass it
#'   on with `NextMethod()`. The functions that pass `evaluator` on to
#'   `tfd()` ([as.tfd()], [as.tfd_mv()], [tf_interpolate()], [tf_warp()],
#'   [tf_align()], [tf_rebase()], [tf_jiggle()], [tf_invert()]) take it as an
#'   argument after `...`, so it must be written out in full there (an
#'   abbreviation is an error). An evaluator given *by position* in their
#'   `...` is passed on to `tfd()` as before (and looked up from there, so
#'   only built-ins and functions visible from \pkg{tf} are found).
#' * *`NULL` and omission*: `evaluator = NULL` means `tf_approx_linear` for
#'   raw data (also for [tf_invert()], whose result is a new function), and
#'   the evaluator of the input for `tfd(<tfd>)`, [as.tfd()],
#'   [tf_interpolate()], [tfd_mv()] with `tfd` components, [tf_warp()],
#'   [tf_align()] and [tf_jiggle()], i.e. the same as omitting it. For
#'   [tf_rebase()] onto a `tfd`, omitting it stores the evaluator of
#'   `basis_from`, while `NULL` stores `tf_approx_linear`; in both cases the
#'   evaluator of `object` computes the values on new `arg`s.
#' * *Computing vs. storing*: re-evaluating a `tfd` on new `arg` values
#'   (`tfd(x, arg = )`, [tf_interpolate()], [tf_rebase()]) uses the explicitly
#'   given evaluator, or else the stored one of the input (for [tf_rebase()]:
#'   of `object`, not of `basis_from`, whose evaluator is only stored in the
#'   result). [tf_warp()] and [tf_align()] compute as described in their
#'   `evaluator` argument and store the evaluator of `x` (or the given one).
#' * *Storage*: the function itself is stored in the object (see
#'   [tf_evaluator()]) and used by the operations that re-build `tfd`s from
#'   existing ones (arithmetic, summaries, [tf_derive()], [tf_integrate()],
#'   [tf_smooth()], [tf_zoom()], re-evaluation with `tfd(x, arg = ...)`,
#'   [tf_rebase()], [tf_warp()], [tf_align()] and the aligned curves of
#'   [tf_register()] and [tf_register_shape()], [tf_combine()], [tf_jiggle()],
#'   [tf_sparsify()], ...). Results that are *new* functions computed from the
#'   input (e.g. warping functions, registration templates, [tf_invert()],
#'   and the norms, inner products and arc lengths of `tfd_mv`) use the default
#'   evaluator unless another one is given. When inputs with different
#'   evaluators are combined, arithmetic uses the evaluator of the longer
#'   input (or the left one if both are equally long) and [tf_combine()]
#'   that of the first `tfd` input, with a message if they differ;
#'   evaluators are compared as functions (so two `tfd`s holding the same
#'   local closure, read back from separate files, have different
#'   evaluators, since their enclosing environments differ). `c()` takes the
#'   evaluator of the common prototype that \pkg{vctrs} selects, which is not
#'   always the first input (e.g. the input with the wider domain).
#' * *Built-ins*: objects saved with an older version of \pkg{tf} carry their
#'   own copy of a built-in evaluator. Operations that construct a new `tfd`
#'   (`tfd`-`tfd` arithmetic, summaries such as `mean()`, [tf_derive()],
#'   [tf_integrate()], [tf_zoom()], [tf_smooth()], `tfd(x, arg = ...)`,
#'   [tf_rebase()], ...) use the current built-in of the stored label;
#'   operations that keep the attributes of their input (arithmetic with
#'   scalars, `Math` functions such as `exp()`, subsetting with `[`, `c()`)
#'   keep the stored copy.
#' * *Label*: a short label for printing is stored as well: the name of the
#'   built-in evaluator if the function is one of them (however it was
#'   given), otherwise the string, bare name or `pkg::fn` that was given
#'   (e.g. the argument name of a wrapper that passes it on), with
#'   `" (local)"` appended if that is the name of a built-in (a local function
#'   masking it), and `"<anonymous>"` for all other expressions.
#' * *Memory*: a function created inside another function keeps that
#'   function's environment (with all objects in it) alive as long as the
#'   `tfd` exists, and this environment is also written by
#'   `saveRDS()`/`save()`: define evaluators that would capture large objects
#'   at top level.
#'
#' Available `evaluator`-functions:
#' - `tf_approx_linear` for linear interpolation without extrapolation (i.e.,
#' [zoo::na.approx()] with `na.rm = FALSE`)  -- this is the default,
#' - `tf_approx_spline` for cubic spline interpolation, (i.e., [zoo::na.spline()]
#' with `na.rm = FALSE`),
#' - `tf_approx_fill_extend` for linear interpolation and constant extrapolation
#' (i.e., [zoo::na.fill()] with `fill = "extend"`)
#' - `tf_approx_locf` for "last observation carried forward" (i.e.,
#' [zoo::na.locf()] with `na.rm = FALSE`)
#' - `tf_approx_nocb` for "next observation carried backward" (i.e.,
#' [zoo::na.locf()] with `na.rm = FALSE, fromLast = TRUE`).
#' See `tf:::zoo_wrapper` and `tf:::tf_approx_linear`, which is simply
#' `zoo_wrapper(zoo::na.approx, na.rm = FALSE)`, for examples of
#' implementations of this.
#'
#'
#' @param data a `matrix`, `data.frame` or `list` of suitable shape, or another
#'   `tf`-object. when this argument is `NULL` (i.e. when calling `tfd()`) this
#'   returns a prototype of class `tfd`.
#' @param ... not used in `tfd`, except for `tfd.tf` -- specify `arg` and
#'   `interpolate = TRUE` to turn an irregular `tfd` into a regular one, see
#'   examples.
#' @returns a `tfd`-object (or a `data.frame`/`matrix` for the conversion
#'   functions, obviously).
#' @family tfd-class
#' @export
tfd <- function(data, ...) UseMethod("tfd")

#' @export
#' @rdname tfd
#' @description `tfd.matrix` accepts a numeric matrix with one function per
#'   *row* (!). If `arg` is not provided, it tries to guess `arg` from the
#'   column names and falls back on `1:ncol(data)` if that fails.
#' @param arg For the `list`- and `matrix`-methods:
#'   `numeric`, or list of `numeric`s. The evaluation grid.
#'   For the `data.frame`-method: the
#'   name/number of the column defining the evaluation grid.
#'   The `matrix` method
#'   will try to guess suitable `arg`-values from the column names of `data` if
#'   `arg` is not supplied. Other methods fall back on integer sequences
#'   (`1:<length of data>`) as the default if not provided.
#' @param domain range of the `arg`.
#' @param evaluator a function accepting arguments `x, arg, evaluations`. See
#'   details for [tfd()].
tfd.matrix <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  assert_numeric(data)
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  raw <- canon_split_matrix(data, arg)
  # regular iff all non-NA rows are observed on the same grid (see new_tfd())
  new_tfd(raw$arg, raw$data, regular = TRUE, domain, evaluator)
}

#' @rdname tfd
#' @export
tfd.numeric <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  if (!length(data)) {
    # no data: a length-0 prototype on the grid in `arg` (if any)
    return(new_tfd(arg, list(), regular = TRUE, domain, evaluator))
  }
  data <- t(as.matrix(data))
  # dispatch to matrix method
  args <- list(data, arg = arg, domain = domain, evaluator = evaluator)
  do.call(tfd, args)
}

# Abort informatively if long data (columns id, arg, value -- in that order)
# has more than one row for the same (id, arg) pair (#311).
check_duplicated_id_arg <- function(
  data,
  max_ids = 5,
  max_args = 5,
  cls = "tfd",
  call = caller_env()
) {
  key <- new_data_frame(list(id = data[[1]], arg = data[[2]]))
  if (!vec_duplicate_any(key)) {
    return(invisible(NULL))
  }
  data <- new_data_frame(list(
    id = data[[1]],
    arg = data[[2]],
    value = data[[3]]
  ))
  dups <- data[vec_duplicate_detect(key), , drop = FALSE]
  # (id, arg) pairs with more than one distinct value are conflicting,
  # the rest are exact duplicate rows:
  distinct_rows <- vec_unique(dups)
  conflicting_keys <- vec_unique(
    distinct_rows[
      vec_duplicate_detect(distinct_rows[c("id", "arg")]),
      c("id", "arg")
    ]
  )
  dup_keys <- vec_unique(dups[c("id", "arg")])
  key_conflicts <- vec_in(dup_keys, conflicting_keys)
  bad_ids <- vec_unique(dup_keys$id)
  n_bad <- length(bad_ids)
  shown <- bad_ids[seq_len(min(n_bad, max_ids))]
  shown_ids <- if (is.factor(shown)) as.character(shown) else shown
  # classify each duplicated (id, arg) pair separately, so mixed ids show
  # which args need aggregation and which only need deduplication:
  args_of <- function(i, conflict) {
    this <- vec_in(dup_keys$id, shown[i]) & key_conflicts == conflict
    cli::cli_vec(sort(dup_keys$arg[this]), list("vec-trunc" = max_args))
  }
  diff_args <- map(seq_along(shown), args_of, conflict = TRUE)
  same_args <- map(seq_along(shown), args_of, conflict = FALSE)
  id_bullets <- map_chr(seq_along(shown), \(i) {
    diff_txt <- sprintf("{.arg arg} {.val {diff_args[[%d]]}}", i)
    same_txt <- sprintf("{.arg arg} {.val {same_args[[%d]]}}", i)
    n_diff <- length(diff_args[[i]])
    n_same <- length(same_args[[i]])
    what <- if (n_diff > 0 && n_same > 0) {
      paste(
        diff_txt,
        "more than once with different values, and",
        same_txt,
        "in identical rows."
      )
    } else if (n_diff > 0) {
      paste(diff_txt, "more than once (with different values).")
    } else {
      paste(same_txt, "more than once (in identical rows).")
    }
    sprintf("id {.val {shown_ids[%d]}} has %s", i, what)
  })
  names(id_bullets) <- rep("x", length(id_bullets))
  n_other <- n_bad - length(shown)
  any_exact <- vec_size(dup_keys) > vec_size(conflicting_keys)
  any_conflict <- vec_size(conflicting_keys) > 0
  cli::cli_abort(
    c(
      "Can't create a {.cls {cls}} from {.arg data}: duplicated (id, arg) pairs.",
      id_bullets,
      x = if (n_other > 0) "... and {n_other} other id{?s}.",
      i = if (any_exact) {
        paste(
          "Common cause: long data with repeated (\"padded\") rows, e.g. a",
          "variable observed on a coarser grid than the others."
        )
      },
      i = if (any_exact) {
        paste(
          "Keep only distinct (id, arg, value) rows, e.g. with {.fn unique} or",
          "{.fn dplyr::distinct} on these three columns."
        )
      },
      i = if (any_conflict) {
        paste(
          "Rows with different values at the same (id, arg) must be",
          "aggregated first (e.g. averaged), or indicate an error in the data."
        )
      }
    ),
    call = call
  )
}

#' @description `tfd.data.frame` uses the first 3 columns of `data` for
#'   `id` (function ID), `arg` (argument value) and `value` (function value)
#'   by default.
#' @export
#' @rdname tfd
#' @param id The name or number of the column defining which data belong to
#'   which function.
#' @param value The name or number of the column containing the function
#'   evaluations.
tfd.data.frame <- function(
  data,
  id = 1,
  arg = 2,
  value = 3,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  raw <- canon_split_df(data, id = id, arg = arg, value = value)
  # (id, arg) pairs of observed values must be unique (#311), checked in
  # tf_canonicalize()
  new_tfd(
    raw$arg,
    raw$data,
    regular = TRUE,
    domain,
    evaluator,
    shared = FALSE,
    ids = raw$ids
  )
}

# TODO this will break for multivariate data!
#' @description `tfd.list` accepts a list of vectors of evaluations, of
#' 2-column matrices/data frames with `arg` in the first and evaluations in
#' the second column, or of matrices with functions in rows (see **Lists** in
#' the details).
#' @export
#' @rdname tfd
tfd.list <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  raw <- canon_split_list(data, arg)
  # regular iff all non-NA entries are observed on the same grid (new_tfd())
  new_tfd(
    raw$arg,
    raw$data,
    regular = TRUE,
    domain = domain,
    evaluator = evaluator,
    shared = raw$shared
  )
}

#' @export
#' @examples
#' # turn irregular to regular tfd by evaluating on a common grid:
#'
#' f <- c(
#'   tf_rgp(1, arg = seq(0, 1, length.out = 11)),
#'   tf_rgp(1, arg = seq(0, 1, length.out = 21))
#' )
#' tfd(f, arg = seq(0, 1, length.out = 21))
#'
#' set.seed(1213)
#' f <- tf_rgp(3, arg = seq(0, 1, length.out = 51)) |> tf_sparsify(0.9)
#' # does not yield regular data because linear extrapolation yields NAs
#' #   outside observed range:
#' tfd(f, arg = seq(0, 1, length.out = 101))
#' # this "works" (but may not yield sensible values..!!) for
#' #   e.g. constant extrapolation:
#' tfd(f, evaluator = tf_approx_fill_extend, arg = seq(0, 1, length.out = 101))
#' plot(f, col = 2)
#' tfd(f,
#'   arg = seq(0, 1, length.out = 151), evaluator = tf_approx_fill_extend
#' ) |> lines()
#' @rdname tfd
tfd.tf <- function(data, arg = NULL, domain = NULL, evaluator = NULL, ...) {
  # NULL: keep the stored evaluator of a tfd (its function, not a lookup of
  # its label, #323), the default for tfb
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  ) %||%
    stored_evaluator(data) %||%
    default_evaluator()
  re_eval <- !is.null(arg)
  sentinel <- (is.numeric(domain) || is.logical(domain)) &&
    length(domain) == 2 &&
    all(is.na(domain))
  if (!is.null(domain) && !sentinel) {
    # (the unknown-domain sentinel is checked in new_tfd(): only valid for
    # input without observed values, where it means "infer from the grid")
    assert_domain(domain)
  } else if (is.null(domain) && !re_eval && !anyNA(tf_domain(data))) {
    # keep the domain of the input; with new `arg`, new_tfd() infers it from
    # them; an unknown domain (vectors of NA functions) is inferred, too
    domain <- tf_domain(data)
  }
  if (!vec_size(data)) {
    # no functions: a length-0 prototype on the (normalized) new grid
    return(new_tfd(
      arg %||% tf_arg(data),
      list(),
      regular = TRUE,
      domain = domain,
      evaluator = evaluator
    ))
  }
  if (re_eval && is_tfd(data) && any(map_lgl(tf_evaluations(data), anyNA))) {
    # objects from older versions may store NA evaluations: drop them first,
    # so they are neither interpolated nor mistaken for NA functions
    data <- do.call(tfd, list(data, evaluator = evaluator))
  }
  na_mask <- is.na(data)
  arg <- ensure_list(arg %||% tf_arg(data))

  if (any(na_mask) && re_eval) {
    # process only non-NA entries, keep NULLs for NA entries
    evaluator_f <- evaluator$fun
    if (all(na_mask)) {
      evaluations <- vector("list", length(data))
      evaluations[] <- list(NULL)
    } else {
      # subset arg for per-function arg lists (length > 1) to match non-NA data
      arg_for_eval <- if (length(arg) > 1) arg[!na_mask] else arg
      non_na_evals <- tf_evaluate(
        data[!na_mask],
        arg = arg_for_eval,
        evaluator = evaluator_f
      )
      evaluations <- vector("list", length(data))
      evaluations[!na_mask] <- non_na_evals
      evaluations[na_mask] <- list(NULL)
    }
  } else if (re_eval) {
    evaluator_f <- evaluator$fun
    evaluations <- tf_evaluate(data, arg = arg, evaluator = evaluator_f)
  } else {
    evaluations <- tf_evaluations(data)
  }
  # handle NAs within non-NULL evaluations (e.g. from interpolation outside domain)
  non_null <- !map_lgl(evaluations, is.null)
  nas <- map(evaluations[non_null], \(x) which(is.na(x)))
  if (re_eval && any(lengths(nas))) {
    n <- length(evaluations)
    was_shared <- length(arg) == 1

    # normalize arg to per-function (length n) for uniform processing
    if (was_shared) {
      full_arg <- vector("list", n)
      full_arg[non_null] <- list(arg[[1]])
      full_arg[!non_null] <- list(numeric(0))
    } else {
      full_arg <- arg
    }

    # NA args of the functions that keep observed values (all-NA ones become
    # NA functions, with their own warning from new_tfd())
    na_arg_vals <- map2(full_arg[non_null], nas, \(x, y) x[y])
    partial <- lengths(nas) < lengths(evaluations[non_null])
    same_nas <- all(duplicated(na_arg_vals[partial])[-1])
    n_na <- length(unlist(nas[partial], use.names = FALSE))

    if (n_na == 0) {
      # only all-NA functions
    } else if (!same_nas || !was_shared) {
      # (per-function `arg`s give irregular data, see `regular` below)
      cli::cli_warn(c(
        i = "{n_na} evaluations were {.code NA}",
        x = "Returning irregular {.cls tfd}."
      ))
    } else {
      na_arg_string <- prettyNum(na_arg_vals[partial][[1]]) |>
        paste(collapse = ", ")
      if (nchar(na_arg_string) > options()$width) {
        na_arg_string <- substr(na_arg_string, 1, options()$width - 15) |>
          paste0("[... truncated]")
      }
      cli::cli_warn(c(
        i = "All {n_na} evaluations on {.code arg = ({na_arg_string})} were {.code NA}",
        x = "Returning regular data {.cls tfd_reg} on the reduced grid."
      ))
    }

    # new_tfd() drops the missing evaluations: functions with the same
    # missing args stay on a (reduced) common grid, all-NA ones become NA
  }
  if (re_eval && !length(unlist(arg))) {
    # no new `arg` values: NA functions (not an empty vector, D10) on the
    # domain of the input
    evaluations[] <- list(NULL)
    domain <- domain %||% tf_domain(data)
  }
  names(evaluations) <- names(data)
  new_tfd(
    arg,
    evaluations,
    regular = (length(arg) == 1),
    domain = domain,
    evaluator = evaluator,
    na_known = na_mask
  )
}

#' @rdname tfd
#' @description `tfd.default` returns class prototype when argument to tfd() is
#'   `NULL` or not a recognised class.
#' @export
tfd.default <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  if (!missing(data) && is.logical(data) && length(data) && allMissing(data)) {
    # logical NA (e.g. `tfd(NA)`): an NA function, like `tfd(NA_real_)`
    data <- if (is.matrix(data)) {
      matrix(as.numeric(data), nrow(data), dimnames = dimnames(data))
    } else {
      as.numeric(data)
    }
    args <- list(data, arg = arg, domain = domain, evaluator = evaluator)
    return(do.call(tfd, args))
  }
  if (!missing(data)) {
    cli::cli_warn(
      "Input {.arg data} not a recognized class; returning prototype of length 0."
    )
  }
  datalist <- list()
  new_tfd(
    arg = arg,
    datalist = datalist,
    domain = domain,
    regular = TRUE,
    evaluator = evaluator
  )
}

#-------------------------------------------------------------------------------

#' @rdname tfd
#' @export
as.tfd <- function(data, ...) UseMethod("as.tfd")

#' @export
as.tfd.default <- function(data, ..., evaluator) {
  check_evaluator_not_abbreviated(...)
  if (missing(evaluator)) {
    return(tfd(data, ...))
  }
  # resolved here, where the caller's environment is known (#323)
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  inject(tfd(data, ..., evaluator = !!evaluator))
}

#' @rdname tfd
#' @description `as.tfd_irreg` converts regular `tfd` or `tfb` objects into
#' irregular ones. Mainly used internally for `tf_rebase` operations etc.
#' @export
as.tfd_irreg <- function(data, ...) UseMethod("as.tfd_irreg")

#' @export
as.tfd_irreg.tfd_reg <- function(data, ...) {
  ret <- irreg_pairs(ensure_list(tf_arg(data)), tf_evaluations(data))
  attributes(ret) <- attributes(data)
  attr(ret, "arg") <- numeric(0)
  class(ret)[1] <- "tfd_irreg"
  ret
}

#' @export
as.tfd_irreg.tfd_irreg <- function(data, ...) {
  data
}

#' @export
as.tfd_irreg.tfb <- function(data, ...) {
  tfd(data) |> as.tfd_irreg()
}
