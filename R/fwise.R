#' Summarize each `tf` in a vector (function-wise)
#'
#' These functions extract (user-specified) **function-wise** summary statistics
#' from every entry in a  `tf`-vector. To summarize a vector of functions at each
#' argument value, see `?tfsummaries`. Note that most of these will tend to yield lots
#' of `NA`s for irregular `tfd` unless you set a [tf_evaluator()]-function
#' that does inter- and extrapolation for them beforehand.
#'
#' @param x  a `tf` object.
#' @param y  a `tf` object. Defaults to `x` for vector-valued `x` (`tf_mv`).
#' @param arg defaults to standard argument values of `x`: a numeric vector
#'   used for all functions, or a list with one vector per function of `x`.
#'   For vector-valued `x` (`tf_mv`), by default each component uses its own
#'   argument values; a list named by the component names of `x` gives
#'   separate `arg` for each component. A list whose names are the component
#'   names is always read as per-component, so use an unnamed list for
#'   per-function `arg`s if the names of the functions are the component
#'   names.
#' @param ... additional arguments for [purrr::as_mapper()].
#' @name functionwise
#' @family tidyfun summary functions
#' @return a list (or vector) of the same length as `x` with the respective
#'   summaries. For vector-valued functions (`tf_mv`), a matrix with one row
#'   per function and one column per component. `tf_crosscov` and
#'   `tf_crosscor` for `tf_mv` return an array with one matrix of
#'   cross-covariances/-correlations between components for each function:
#'   its dimensions are (functions, components of `x`, components of `y`).
NULL

#' @export
#' @describeIn functionwise User-specified function-wise summary statistics
#' @param .f a function or formula that is applied to each entry of `x`, see
#'   [purrr::as_mapper()] and details.
#' @details `tf_fwise` turns `x` into a list of data.frames with columns `arg`
#' and `values` internally, so the function/formula in `.f` gets a data.frame
#' `.x` with these columns, see examples below or source code for [tf_fmin()],
#' [tf_fmax()], etc.
#' @examples
#' x <- tf_rgp(3)
#' layout(t(1:3))
#' plot(x, col = 1:3)
#' #  each function's values to [0,1]:
#' x_clamp <- (x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))
#' plot(x_clamp, col = 1:3)
#' # standardize each function to have mean / integral 0 and sd 1:
#' x_std <- (x - tf_fmean(x)) / tf_fsd(x)
#' tf_fvar(x_std) == c(1, 1, 1)
#' plot(x_std, col = 1:3)
#' # Custom functions:
#' # 80%tiles of each function's values:
#' tf_fwise(x, \(.x) quantile(.x$value, 0.8)) |> unlist()
#' # minimal value of each function for t > 0.5
#' tf_fwise(x, \(.x) min(.x$value[.x$arg > 0.5])) |> unlist()
#'
#' tf_crosscor(x, -x)
#' tf_crosscov(x, x) == tf_fvar(x)
#' # vector-valued functions: (co)variances between components, per function
#' xy <- tfd_mv(list(x = x, y = x^2))
#' tf_crosscov(xy)[1, , ]
#' tf_crosscor(xy)[1, , ]
#' tf_crosscor(xy, exp(x))[, , 1]
tf_fwise <- function(x, .f, arg = tf_arg(x), ...) {
  UseMethod("tf_fwise")
}

#' @export
tf_fwise.default <- function(x, .f, arg = tf_arg(x), ...) {
  assert_tf(x)
  assert_arg(arg = arg, x = x)
  x_ <- x[, arg, matrix = FALSE]
  f_map <- as_mapper(.f, ...)
  ret <- map(x_, f_map)
  setNames(ret, names(x))
}

#' @export
tf_fwise.tf_mv <- function(x, .f, arg = tf_arg(x), ...) {
  comp_names <- attr(x, "comp_names")
  comp_args <- tf_mv_comp_args(x, if (!missing(arg)) arg)
  comp_results <- map2(tf_components(x), comp_args, function(comp, comp_arg) {
    tf_fwise(comp, .f, arg = comp_arg, ...)
  })
  ret <- map(seq_along(x), function(i) {
    vals <- map(comp_results, \(res) res[[i]])
    names(vals) <- comp_names
    vals
  })
  setNames(ret, names(x))
}

# Factory for the default methods of the function-wise scalar reductions
# tf_fmax / tf_fmin / tf_fmedian: reduce each function's values with
# `reduce_op`, unlist the per-function scalars and reattach names.
make_tf_freduce <- function(reduce_op) {
  function(x, arg = tf_arg(x), na.rm = FALSE) {
    x |>
      tf_fwise(\(.x) reduce_op(.x$value, na.rm = na.rm), arg = arg) |>
      unlist(use.names = FALSE) |>
      setNames(names(x))
  }
}

# Factory for the `.tf_mv` methods: return an n x d matrix (curves x
# components) like tf_fmean/tf_fvar/tf_fsd -- naive unlisting would
# interleave components into a misnamed length-n*d vector.
make_tf_freduce_mv <- function(freduce) {
  function(x, arg = tf_arg(x), na.rm = FALSE) {
    tf_mv_fsummary_matrix(
      x,
      \(comp, arg) freduce(comp, arg = arg, na.rm = na.rm),
      arg = if (!missing(arg)) arg
    )
  }
}

#' @export
#' @describeIn functionwise maximal value of each function
#' @inheritParams base::min
tf_fmax <- function(x, arg = tf_arg(x), na.rm = FALSE) UseMethod("tf_fmax")

#' @export
tf_fmax.default <- make_tf_freduce(max)

#' @export
#' @describeIn functionwise component-wise maxima of each vector-valued function
tf_fmax.tf_mv <- make_tf_freduce_mv(tf_fmax)

#' @export
#' @describeIn functionwise minimal value of each function
#' @inheritParams base::min
tf_fmin <- function(x, arg = tf_arg(x), na.rm = FALSE) UseMethod("tf_fmin")

#' @export
tf_fmin.default <- make_tf_freduce(min)

#' @export
#' @describeIn functionwise component-wise minima of each vector-valued function
tf_fmin.tf_mv <- make_tf_freduce_mv(tf_fmin)

#' @export
#' @describeIn functionwise median value of each function
#' @inheritParams base::min
tf_fmedian <- function(x, arg = tf_arg(x), na.rm = FALSE) {
  UseMethod("tf_fmedian")
}

#' @export
tf_fmedian.default <- make_tf_freduce(stats::median)

#' @export
#' @describeIn functionwise component-wise medians of each vector-valued function
tf_fmedian.tf_mv <- make_tf_freduce_mv(tf_fmedian)

#' @export
#' @describeIn functionwise range of values of each function
#' @inheritParams base::range
tf_frange <- function(x, arg = tf_arg(x), na.rm = FALSE, finite = FALSE) {
  f_range <- \(.x) range(.x$value, na.rm = na.rm, finite = finite)
  # don't pass on the default: tf_fwise.tf_mv() uses each component's own `arg`
  if (missing(arg)) {
    return(tf_fwise(x, f_range))
  }
  tf_fwise(x, f_range, arg = arg)
}

#' @export
#' @describeIn functionwise mean of each function:
#'   \eqn{\tfrac{1}{|T|}\int_T x_i(t) dt}
tf_fmean <- function(x, arg = tf_arg(x)) {
  UseMethod("tf_fmean")
}

#' @export
tf_fmean.default <- function(x, arg = tf_arg(x)) {
  assert_tf(x)
  assert_arg(arg = arg, x = x)
  # tfd() instead of tf_interpolate(): the tfb-method of the latter only keeps
  # the first of several per-function `arg`s (#327)
  x_ <- tfd(x, arg = arg)
  arg <- ensure_list(arg)
  # integrate over the range of `arg` explicitly: re-gridding with tfd() keeps
  # the domain of `x` (#319)
  lower <- fwise_limit(arg, x, 1)
  upper <- fwise_limit(arg, x, 2)
  tf_integrate(x_, lower = lower, upper = upper) / (upper - lower)
}

# integration limits for function-wise summaries: the range of `arg` (the
# domain for NA functions without `arg`)
fwise_limit <- function(arg, x, i) {
  map_dbl(arg, \(a) if (length(a)) range(a)[i] else tf_domain(x)[i])
}

#' @export
#' @describeIn functionwise component-wise means of each vector-valued function
tf_fmean.tf_mv <- function(x, arg = tf_arg(x)) {
  tf_mv_fsummary_matrix(x, tf_fmean, arg = if (!missing(arg)) arg)
}

#' @export
#' @describeIn functionwise variance of each function:
#'   \eqn{\tfrac{1}{|T|}\int_T (x_i(t) - \bar x_i)^2 dt}, where
#'   \eqn{\bar x_i = \tfrac{1}{|T|}\int_T x_i(t) dt} is the mean of function
#'   \eqn{i}
tf_fvar <- function(x, arg = tf_arg(x)) {
  UseMethod("tf_fvar")
}

#' @export
tf_fvar.default <- function(x, arg = tf_arg(x)) {
  assert_tf(x)
  assert_arg(arg = arg, x = x)
  arg <- ensure_list(arg)
  # integrate over the range of `arg` explicitly, see tf_fmean.default()
  lower <- fwise_limit(arg, x, 1)
  upper <- fwise_limit(arg, x, 2)
  x_ <- tfd(x, arg = arg) # cast to tfd to avoid repeatedly casting back to tfb
  x_c <- x_ - tf_fmean(x_)
  tf_integrate(x_c^2, lower = lower, upper = upper) / (upper - lower)
}

#' @export
#' @describeIn functionwise component-wise variances of each vector-valued function
tf_fvar.tf_mv <- function(x, arg = tf_arg(x)) {
  tf_mv_fsummary_matrix(x, tf_fvar, arg = if (!missing(arg)) arg)
}

#' @export
#' @describeIn functionwise standard deviation of each function:
#'   \eqn{\sqrt{\tfrac{1}{|T|}\int_T (x_i(t) - \bar x_i)^2 dt}}
tf_fsd <- function(x, arg = tf_arg(x)) {
  UseMethod("tf_fsd")
}

#' @export
tf_fsd.default <- function(x, arg = tf_arg(x)) {
  tf_fvar(x, arg) |> sqrt()
}

#' @export
#' @describeIn functionwise component-wise standard deviations of each vector-valued function
tf_fsd.tf_mv <- function(x, arg = tf_arg(x)) {
  tf_mv_fsummary_matrix(x, tf_fsd, arg = if (!missing(arg)) arg)
}

# `arg = NULL`: each component on its own grid, see tf_mv_comp_args()
tf_mv_fsummary_matrix <- function(x, .f, arg = NULL) {
  comps <- tf_components(x)
  comp_names <- attr(x, "comp_names")
  if (!length(comps)) {
    return(matrix(
      numeric(0),
      nrow = vec_size(x),
      ncol = 0L,
      dimnames = list(names(x), comp_names)
    ))
  }
  vals <- map2(comps, tf_mv_comp_args(x, arg), \(comp, comp_arg) {
    .f(comp, arg = comp_arg)
  })
  ret <- bind_list(vals, "cbind")
  dimnames(ret) <- list(names(x), comp_names)
  ret
}

# `arg`s for each component of a tf_mv `x`: the components' own grids if `arg`
# is NULL (= not supplied by the user), else `arg` as resolved by
# tf_mv_component_arg(). Methods must not use `tf_arg(x)` as the default:
# for all-irregular components sharing their grids, that is a per-function
# list, which tf_mv_component_arg() mistakes for a per-component list if the
# names of the functions are the component names.
tf_mv_comp_args <- function(x, arg = NULL) {
  comp_names <- attr(x, "comp_names")
  if (is.null(arg)) {
    return(map(tf_components(x), tf_arg))
  }
  map(comp_names, \(nm) tf_mv_component_arg(arg, nm, comp_names)) |>
    setNames(comp_names)
}

tf_mv_component_arg <- function(arg, nm, comp_names) {
  if (
    is.list(arg) &&
      length(arg) == length(comp_names) &&
      !is.null(names(arg)) &&
      !anyDuplicated(names(arg)) &&
      setequal(names(arg), comp_names)
  ) {
    arg[[nm]]
  } else {
    arg
  }
}

#' @export
#' @describeIn functionwise cross-covariances between two functional vectors:
#'   \eqn{\tfrac{1}{|T|}\int_T (x_i(t) - \bar x_i) (y_i(t)-\bar y_i) dt}.
#'   These are computed *within* each pair of functions \eqn{x_i, y_i}, on the
#'   `arg` of `x`, not across the functions in `x` and `y`. An `x` or `y` of
#'   length 1 is recycled.
#'   For vector-valued functions (`tf_mv`), `tf_crosscov(x)` returns the
#'   cross-covariances between all pairs of components of each function, and
#'   `tf_crosscov(x, y)` those between the components of `x` and the
#'   components of `y`, see Value. Either of `x` and `y` can also be a
#'   univariate `tf`, which counts as a single component. Each pair of
#'   components is evaluated on the `arg` of the component of `x`, so entries
#'   `[, j, k]` and `[, k, j]` can differ if the two components have
#'   different `arg`s.
tf_crosscov <- function(x, y, arg = tf_arg(x)) {
  UseMethod("tf_crosscov")
}

#' @export
tf_crosscov.default <- function(x, y, arg = tf_arg(x)) {
  # check same domain, arg
  assert_tf(x)
  assert_tf(y)
  if (is_tf_mv(y)) {
    return(tf_mv_crosspairs(x, y, if (!missing(arg)) arg, tf_crosscov))
  }
  moments <- fwise_cross_moments(x, y, arg)
  moments$xy / moments$len
}

# function-wise centered second moments of `x` and `y` on `arg`:
# integrals of the squared centered functions and of their product, and the
# lengths of the integration intervals.
fwise_cross_moments <- function(x, y, arg, variances = FALSE) {
  if (length(x) != length(y) && length(x) != 1 && length(y) != 1) {
    cli::cli_abort(
      "{.arg x} or {.arg y} must have length 1 or the same lengths."
    )
  }
  assert_arg(arg = arg, x = x)
  assert_same_domain_xy(x, y)
  if (!length(x) || !length(y)) {
    return(list(xy = numeric(0), xx = numeric(0), yy = numeric(0), len = 0))
  }
  arg <- ensure_list(arg)
  # recycle a single function in `y` so it can be evaluated on per-function
  # `arg`s of `x`
  if (length(y) == 1 && length(arg) > 1) {
    y <- unname(y)[rep(1, length(arg))]
  }
  # evaluate on the common `arg` once (as tfd, to avoid repeatedly casting back
  # to tfb) and center there
  center <- function(f) {
    f_ <- tfd(f, arg = arg)
    f_ - tf_fmean(f_)
  }
  x_c <- center(x)
  y_c <- center(y)
  # integrate over the range of `arg` explicitly, see tf_fmean.default()
  lower <- fwise_limit(arg, x, 1)
  upper <- fwise_limit(arg, x, 2)
  integrate <- \(f) tf_integrate(f, lower = lower, upper = upper)
  list(
    xy = integrate(x_c * y_c),
    xx = if (variances) integrate(x_c^2),
    yy = if (variances) integrate(y_c^2),
    len = upper - lower
  )
}

#' @export
#' @describeIn functionwise cross-correlation between two functional vectors:
#'   `tf_crosscov(x, y) / (tf_fsd(x) * tf_fsd(y))` for univariate `x` and `y`,
#'   with all three terms computed on the `arg` of `x`. Same interface as
#'   `tf_crosscov()`; not meaningful for (numerically) constant functions.
tf_crosscor <- function(x, y, arg = tf_arg(x)) {
  UseMethod("tf_crosscor")
}

#' @export
tf_crosscor.default <- function(x, y, arg = tf_arg(x)) {
  assert_tf(x)
  assert_tf(y)
  if (is_tf_mv(y)) {
    return(tf_mv_crosspairs(x, y, if (!missing(arg)) arg, tf_crosscor))
  }
  # center x and y only once instead of separately for covariance & variances
  moments <- fwise_cross_moments(x, y, arg, variances = TRUE)
  len <- moments$len
  (moments$xy / len) / sqrt((moments$xx / len) * (moments$yy / len))
}

#' @export
#' @rdname functionwise
tf_crosscov.tf_mv <- function(x, y = x, arg = tf_arg(x)) {
  tf_mv_crosspairs(x, y, if (!missing(arg)) arg, tf_crosscov)
}

#' @export
#' @rdname functionwise
tf_crosscor.tf_mv <- function(x, y = x, arg = tf_arg(x)) {
  tf_mv_crosspairs(x, y, if (!missing(arg)) arg, tf_crosscor)
}

# function-wise cross-(co)variances/-correlations `.f` between all pairs of
# components of `x` and `y`, at least one of which is a `tf_mv` (a univariate
# `tf` counts as a single unnamed component).
# Returns an array with dims (functions, components of x, components of y).
# Each pair is evaluated on the `arg` of the respective component of `x`, just
# like the univariate methods use the `arg` of `x`; `arg = NULL` means: each
# component on its own grid.
tf_mv_crosspairs <- function(x, y, arg, .f) {
  assert_tf(x)
  assert_tf(y)
  assert_same_domain_xy(x, y)
  n_x <- vec_size(x)
  n_y <- vec_size(y)
  if (n_x != n_y && n_x != 1 && n_y != 1) {
    cli::cli_abort(
      "{.arg x} or {.arg y} must have length 1 or the same lengths."
    )
  }
  x_names <- if (is_tf_mv(x)) attr(x, "comp_names")
  y_names <- if (is_tf_mv(y)) attr(y, "comp_names")
  x_comps <- if (is_tf_mv(x)) tf_components(x) else list(x)
  y_comps <- if (is_tf_mv(y)) tf_components(y) else list(y)
  x_args <- if (is_tf_mv(x)) tf_mv_comp_args(x, arg) else
    list(arg %||% tf_arg(x))
  n <- if (n_x == 1) n_y else n_x
  f_names <- if (n_x == n) names(x) else names(y)
  dims <- c(n, length(x_comps), length(y_comps))
  walk2(x_comps, x_args, \(x_comp, x_arg) assert_arg(arg = x_arg, x = x_comp))
  if (!length(x_comps) && !is.null(arg)) {
    # no component to validate an explicit `arg` against: use `x` itself, with
    # the domain of `y` if that of `x` is still unknown
    x_check <- x
    if (unknown_domain(x) && !unknown_domain(y)) {
      attr(x_check, "domain") <- tf_domain(y)
    }
    assert_arg(arg = arg, x = x_check)
  }
  if (!all(dims)) {
    return(array(
      numeric(0),
      dim = dims,
      dimnames = list(f_names[seq_len(n)], x_names, y_names)
    ))
  }
  # arrays fill their first dims fastest: loop over the components of y, then x
  pairs <- map(y_comps, function(y_comp) {
    map2(x_comps, x_args, \(x_comp, x_arg) .f(x_comp, y_comp, arg = x_arg))
  })
  array(
    as.numeric(unlist(pairs, use.names = FALSE)),
    dim = dims,
    dimnames = list(f_names, x_names, y_names)
  )
}

assert_same_domain_xy <- function(x, y) {
  if (!same_domains(x, y)) {
    cli::cli_abort(c(
      "{.arg x} and {.arg y} must have the same domain.",
      "i" = paste0(
        "Domains are [{tf_domain(x)[1]}, {tf_domain(x)[2]}] and ",
        "[{tf_domain(y)[1]}, {tf_domain(y)[2]}]."
      )
    ))
  }
  invisible(TRUE)
}
