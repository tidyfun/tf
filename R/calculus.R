# compute derivatives of data in rows by centered finite differences.
# uses the second-order accurate formula for non-uniform grids from
# numpy.gradient (see Fornberg, 1988).
derive_matrix <- function(data, arg, order) {
  n <- length(arg)
  if (n < 2) {
    cli::cli_abort("Must have at least 2 grid points for differentiation.")
  }
  for (i in seq_len(order)) {
    deriv <- matrix(NA_real_, nrow = nrow(data), ncol = n)
    if (n == 2) {
      # only forward difference possible
      deriv[, 1] <- deriv[, 2] <- (data[, 2] - data[, 1]) / (arg[2] - arg[1])
    } else {
      # boundaries: 2nd-order accurate one-sided differences (non-uniform grid)
      # left boundary
      dx1 <- arg[2] - arg[1]
      dx2 <- arg[3] - arg[2]
      a <- -(2 * dx1 + dx2) / (dx1 * (dx1 + dx2))
      b <- (dx1 + dx2) / (dx1 * dx2)
      cc <- -dx1 / (dx2 * (dx1 + dx2))
      deriv[, 1] <- a * data[, 1] + b * data[, 2] + cc * data[, 3]
      # right boundary
      dx1 <- arg[n - 1] - arg[n - 2]
      dx2 <- arg[n] - arg[n - 1]
      a <- dx2 / (dx1 * (dx1 + dx2))
      b <- -(dx2 + dx1) / (dx1 * dx2)
      cc <- (2 * dx2 + dx1) / (dx2 * (dx1 + dx2))
      deriv[, n] <- a * data[, n - 2] + b * data[, n - 1] + cc * data[, n]
      # interior: 2nd-order accurate central differences (non-uniform grid)
      dx1 <- arg[2:(n - 1)] - arg[1:(n - 2)]
      dx2 <- arg[3:n] - arg[2:(n - 1)]
      a <- -dx2 / (dx1 * (dx1 + dx2))
      b <- (dx2 - dx1) / (dx1 * dx2)
      cc <- dx1 / (dx2 * (dx1 + dx2))
      nr <- nrow(data)
      deriv[, 2:(n - 1)] <-
        data[, 1:(n - 2)] *
        rep(a, each = nr) +
        data[, 2:(n - 1)] * rep(b, each = nr) +
        data[, 3:n] * rep(cc, each = nr)
    }
    data <- deriv
  }
  list(data = data, arg = arg)
}

# trapezoidal quadrature
quad_trapez <- function(arg, evaluations) {
  c(0, 0.5 * diff(arg) * (head(evaluations, -1) + evaluations[-1]))
}
#-------------------------------------------------------------------------------

#' Invert a `tf` vector
#'
#' Computes the functional inverse of each function in the `tf` vector, such that
#' if \eqn{y = f(x)}, then \eqn{x = f^{-1}(y)}.
#'
#' @param x a `tf` vector.
#' @param ... optional arguments for the returned object, see [tfd()] / [tfb()]
#' @returns a `tf` vector of the inverted functions.
#'
#' @export
#' @examples
#' arg <- seq(0, 2, length.out = 50)
#' x <- tfd(rbind(2 * arg, arg^2), arg = arg)
#' x_inv <- tf_invert(x)
#' layout(t(1:2))
#' plot(x, main = "original functions", ylab = "")
#' plot(x_inv, main = "inverted functions", ylab = "", points = FALSE)
tf_invert <- function(x, ...) {
  UseMethod("tf_invert")
}

#' @export
tf_invert.tfd <- function(x, ...) {
  assert_tfd(x)
  assert_monotonic(x)

  arg <- ensure_list(tf_arg(x))
  if (length(x) > 1 && length(arg) == 1) {
    arg <- rep(arg, length(x))
  }
  tfd(arg, arg = tf_evaluations(x), ...)
}

#' @export
tf_invert.tfb <- function(x, ...) {
  basis <- if (is_tfb_spline(x)) "spline" else "fpc"
  ret <- x |> as.tfd() |> tf_invert() |> as.tfb(basis = basis, ...)
  cli::cli_warn(
    message = "{.fn tf_invert} for {.cls tfb} returns object with default basis."
  )
  ret
}


# Trapezoidal quadrature weights for a possibly-irregular grid.
#
# Contract: given a sorted numeric grid `arg` of length n, returns a length-n
# weight vector `w` such that for a function sampled on `arg` with values `v`,
# `sum(w * v)` is the trapezoidal-rule approximation of the integral over
# `[arg[1], arg[n]]`. Interior weights are the average of the two adjacent
# `diff(arg)` spacings; boundary weights are half of the single adjacent
# spacing. The result is invariant to a constant shift of `arg`.
trapezoid_weights <- function(arg) {
  delta <- c(0, diff(arg))
  0.5 * c(delta[-1] + head(delta, -1), tail(delta, 1))
}

# Reinsert NULL entries for previously missing functions while preserving tf attrs.
#
# Contract: `tf_non_na` is a (possibly zero-length) `tf` carrying the desired
# output attributes (e.g. a freshly rebased `tfb`); `na_entries` is the logical
# mask of the full-length result; `names_out` are the final names. When some
# entries are non-NA, those slots are filled from `unclass(tf_non_na)` in order.
# When every entry is NA, pass `ref_tfb` to supply the attributes (since
# `tf_non_na` would itself be empty and carry no useful attributes); by default
# `ref_tfb` falls back to `tf_non_na`.
restore_na_entries <- function(
  tf_non_na,
  na_entries,
  names_out,
  ref_tfb = tf_non_na
) {
  if (!any(na_entries)) {
    return(setNames(tf_non_na, names_out))
  }
  ret <- vector("list", length(na_entries))
  if (any(!na_entries)) {
    ret[!na_entries] <- unclass(tf_non_na)
  }
  ret[na_entries] <- list(NULL)
  attrs <- attributes(ref_tfb)
  attrs$names <- NULL
  attributes(ret) <- attrs
  names(ret) <- names_out
  ret
}

#-------------------------------------------------------------------------------

#' Differentiating functional data: approximating derivative functions
#'
#' Derivatives of `tf`-objects use finite differences of the evaluations for
#' `tfd` and finite differences of the basis functions for `tfb`.
#'
#' The derivatives of `tfd` objects use second-order accurate central differences
#' for interior points and second-order accurate one-sided differences at
#' boundaries, following the non-uniform grid formulas from `numpy.gradient`
#' with `edge_order=2` (Fornberg, 1988).
#' Domain and grid of the returned object are identical to the input. Unless the
#' `tfd` has a rather fine and regular grid, representing the data in a suitable
#' basis representation with [tfb()] and then computing the derivatives (or
#' integrals) of those is usually preferable.
#'
#' Note that, for spline bases like `"cr"` or `"tp"` which are constrained to
#' begin/end linearly, computing *second* derivatives will produce artefacts at
#' the outer limits of the functions' domain due to these boundary constraints.
#' Basis `"bs"` does not have this problem for sufficiently high orders (but
#' tends to yield slightly less stable fits).
#' @param f a `tf`-object
#' @param order order of differentiation. Maximal value for `tfb_spline` is 2.
#' For `tfb_spline`-objects, `order = -1` yields integrals (used internally).
#' @param arg grid to use for the finite differences.
#' @param ... not used
#' @returns a `tf` (with the same `arg` for `tfd`-inputs, possibly different
#'   `basis` for `tfb`-inputs, see details).
#' @references `r format_bib("fornberg1988generation")`
#' @examples
#' arg <- seq(0, 1, length.out = 31)
#' x <- tfd(rbind(arg^2, sin(2 * pi * arg)), arg = arg)
#' dx <- tf_derive(x)
#' x
#' dx
#' tf_arg(dx)
#' @export
#' @family tidyfun calculus functions
tf_derive <- function(f, arg, order = 1, ...) UseMethod("tf_derive")

#' @export
tf_derive.default <- function(f, arg, order = 1, ...) .NotYetImplemented()

#' @export
#' @describeIn tf_derive row-wise finite differences
tf_derive.matrix <- function(f, arg, order = 1, ...) {
  if (missing(arg)) {
    arg <- unlist(find_arg(f), use.names = FALSE)
  }
  assert_numeric(
    arg,
    any.missing = FALSE,
    finite = TRUE,
    len = ncol(f),
    sorted = TRUE,
    unique = TRUE
  )
  ret <- derive_matrix(data = f, order = order, arg = arg)
  structure(ret[[1]], arg = ret[[2]])
}

#' @export
#' @describeIn tf_derive derivatives by finite differencing of function evaluations.
tf_derive.tfd <- function(f, arg = tf_arg(f), order = 1, ...) {
  assert_count(order)
  na_entries <- is.na(f)
  data <- as.matrix(f, arg, interpolate = TRUE)
  # the exact grid; parsing colnames() back loses digits and can push an
  # endpoint outside the domain (#310)
  arg <- attr(data, "arg")
  derived <- derive_matrix(data[!na_entries, , drop = FALSE], arg, order)
  derived_like(f, derived$data, derived$arg, na_entries)
}

# assemble the derivative of the non-NA entries of `f` as a tfd carrying f's
# domain and evaluator, with the NA entries reinserted
derived_like <- function(f, data, arg, na_entries) {
  ret <- tfd(data, arg, domain = tf_domain(f))
  tf_evaluator(ret) <- attr(f, "evaluator_name")
  restore_na_entries(ret, na_entries, names(f))
}

#' @export
#' @describeIn tf_derive element-wise finite differencing for irregular grids.
#'   Falls back to `tf_derive.tfd` (interpolating to a common grid) if an
#'   explicit `arg` vector is supplied.
tf_derive.tfd_irreg <- function(f, arg, order = 1, ...) {
  if (!missing(arg)) {
    return(tf_derive.tfd(f, arg = arg, order = order, ...))
  }
  cli::cli_inform(c(
    x = "Differentiating over irregular grids can be unstable."
  ))
  assert_count(order)
  na_entries <- is.na(f)
  args <- tf_arg(f)
  evals <- tf_evaluate(f)
  derived_data <- vector("list", length(f))
  for (i in which(!na_entries)) {
    d <- derive_matrix(rbind(evals[[i]]), args[[i]], order)
    derived_data[[i]] <- d$data[1, ]
  }
  derived_like(f, derived_data[!na_entries], args[!na_entries], na_entries)
}

#' @export
#' @describeIn tf_derive derivatives by finite differencing of spline basis functions.
tf_derive.tfb_spline <- function(f, arg = tf_arg(f), order = 1, ...) {
  # TODO: make this work for iterated application tf_derive(tf_derive(fb))
  if (!is.null(attr(f, "basis_deriv"))) {
    cli::cli_abort(
      "Can't integrate or derive previously integrated or derived {.cls tfb_spline}."
    )
  }
  assert_choice(order, choices = c(-1, 1, 2))
  assert_arg(arg, f)
  if (attr(f, "family")$link != "identity") {
    cli::cli_inform(c(
      i = "Using {.cls tfd} fallback for calculus on {.cls tfb_spline} with non-identity link.",
      i = "Returning derivatives/integrals on response scale as {.cls tfd}."
    ))
    f_tfd <- tfd_on_arg(f, arg)
    if (order == -1) {
      dots <- list(...)
      return(tf_integrate(
        f_tfd,
        arg = arg,
        lower = dots$lower %||% min(arg),
        upper = dots$upper %||% max(arg),
        definite = FALSE
      ))
    }
    return(tf_derive(f_tfd, arg = arg, order = order))
  }
  s_args <- attr(f, "basis_args")
  s_call <- as.call(c(quote(s), quote(arg), s_args))
  s_spec <- eval(s_call)
  spec_object <- smooth.construct(
    s_spec,
    data = data_frame0(arg = arg),
    knots = NULL
  )
  eps <- min(diff(arg)) / 1000
  basis_constructor <- smooth_spec_wrapper(
    spec_object,
    deriv = order,
    eps = eps
  )
  attr(f, "basis") <- basis_constructor
  attr(f, "basis_label") <- deparse1(s_call, width.cutoff = 60)
  attr(f, "basis_args") <- s_args
  attr(f, "basis_matrix") <- basis_constructor(arg)
  attr(f, "basis_deriv") <- order
  attr(f, "domain") <- range(arg)
  f
}

#' @export
#' @describeIn tf_derive derivatives by finite differencing of FPC basis functions.
tf_derive.tfb_fpc <- function(f, arg = tf_arg(f), order = 1, ...) {
  efunctions <- environment(attr(f, "basis"))$efunctions
  environment(attr(f, "basis")) <- new.env()
  new_basis <- if (order > 0) {
    tf_derive(efunctions, arg = arg, order = order)
  } else {
    tf_integrate(efunctions, arg = arg, definite = FALSE, ...)
  }
  environment(attr(f, "basis"))$efunctions <- new_basis
  attr(f, "basis_matrix") <- t(as.matrix(new_basis))
  attr(f, "arg") <- tf_arg(new_basis)
  attr(f, "domain") <- range(tf_arg(new_basis))
  f
}

#-------------------------------------------------------------------------------

#' Integrals and anti-derivatives of functional data
#'
#' Integrals of `tf`-objects are computed by simple quadrature (trapezoid rule).
#' By default the scalar definite integral
#' \eqn{\int^{upper}_{lower}f(s)ds} is returned (option `definite = TRUE`),
#' alternatively for `definite = FALSE` the *anti-derivative* on
#' `[lower, upper]`, e.g. a `tfd` or `tfb` object representing \eqn{F(t) \approx
#' \int^{t}_{lower}f(s)ds}, for \eqn{t \in}`[lower, upper]`, is returned.
#' @inheritParams tf_derive
#' @param arg (optional) grid to use for the quadrature.
#' @param lower lower limits of the integration range. For `definite = TRUE`, this
#'   can be a vector of the same length as `f`.
#' @param upper upper limits of the integration range (but see `definite` arg /
#'   description). For `definite = TRUE`, this can be a vector of the same length
#'   as `f`.
#' @param definite should the definite integral  be returned (default) or the
#'   antiderivative. See description.
#' @returns For `definite = TRUE`, the definite integrals of the functions in
#'   `f`. For `definite = FALSE` and `tf`-inputs, a `tf` object containing their
#'   anti-derivatives
#' @details
#' When `f` is irregular **and** `lower` / `upper` are not supplied explicitly,
#' they default to each curve's own observed arg range (i.e., the range of its
#' `tf_arg()` values) rather than the (shared) domain endpoints; for regular `tfd`
#' the defaults remain the domain endpoints.
#' Without this per-curve default, curves that do not span the full domain
#' would silently NA-poison the trapezoidal sum, because the default linear
#' evaluator does not extrapolate. Pass explicit `lower` / `upper` to integrate
#' over a fixed sub-interval, or switch to an extrapolating evaluator
#' (e.g. [tf_approx_fill_extend()]) to integrate over the full domain.
#'
#' Re-evaluating a `tfd` on a sub-interval of its domain (`tfd(x, arg = ...)`,
#' [tf_interpolate()]) keeps the domain, so the default limits of a regular
#' `tfd` can lie outside of its `arg`: such integrals are `NA`, with a warning
#' of class `tf_warning_integration_limits`. Supply `lower` and `upper` (e.g.
#' `range(tf_arg(f))`), or restrict the domain with `tfd(f, domain = ...)` or
#' [tf_zoom()]. For `tfb`, the basis is evaluated at limits outside of `arg`.
#' @examples
#' arg <- seq(0, 1, length.out = 11)
#' x <- tfd(rbind(arg, arg^2), arg = arg)
#' tf_integrate(x)
#' anti <- tf_integrate(x, definite = FALSE)
#' tf_arg(anti)
#' @export
#' @family tidyfun calculus functions
tf_integrate <- function(f, arg, lower, upper, ...) {
  UseMethod("tf_integrate")
}

# reuse a grid point that (almost) coincides with `value`: returns the nearest
# point of `grid` if it is closer than the grid's resolution, else `value`
# itself. Guards against float mismatches between user-supplied limits and
# grid values (e.g. 0.3 vs seq()'s 0.30000000000000004) that would otherwise
# introduce (almost-)duplicate arg values.
snap_to_grid <- function(value, grid) {
  if (length(grid) < 2) {
    return(value)
  }
  resolution <- get_resolution(grid)
  nearest <- grid[which.min(abs(grid - value))]
  if (abs(nearest - value) < resolution) nearest else value
}

#' @rdname tf_integrate
#' @export
tf_integrate.default <- function(f, arg, lower, upper, ...) .NotYetImplemented()

#' @rdname tf_integrate
#' @export
tf_integrate.tfd <- function(
  f,
  arg = tf_arg(f),
  lower = tf_domain(f)[1],
  upper = tf_domain(f)[2],
  definite = TRUE,
  ...
) {
  assert_arg(arg, f)
  arg <- ensure_list(arg)
  default_lower <- missing(lower)
  default_upper <- missing(upper)
  assert_limit(lower, f)
  assert_limit(upper, f)
  if (is_irreg(f) && (default_lower || default_upper)) {
    # For irregular data, the default linear evaluator does not extrapolate.
    # Using global domain endpoints when curves don't reach them yields NA
    # for the boundary evaluations and NA-poisoned integrals. Fall back to
    # each curve's own arg range for any defaulted limit.
    per_curve_range <- map(ensure_list(tf_arg(f)), range)
    if (default_lower) {
      lower <- map_dbl(per_curve_range, 1)
    }
    if (default_upper) {
      upper <- map_dbl(per_curve_range, 2)
    }
  }
  limits <- cbind(lower, upper)
  if (nrow(limits) > 1) {
    if (!definite && !is_irreg(f)) {
      .NotYetImplemented()
    } # needs vd-data
    limits <- limits |> split(seq_len(nrow(limits)))
  }
  # a user-supplied limit may float-mismatch a grid point (e.g. 0.3 vs
  # seq()'s 0.30000000000000004): reuse the (almost-)coinciding grid point as
  # the limit instead of inserting an (almost-)duplicate arg value, which
  # would construct an invalid tfd that later aborts with
  # "(Almost) non-unique `arg` values detected".
  limits <- map2(
    arg,
    ensure_list(limits),
    \(x, y) map_dbl(as.numeric(y), snap_to_grid, grid = x)
  )
  arg <- map2(
    arg,
    limits,
    \(x, y) c(y[1], x[x > y[1] & x < y[2]], y[2])
  )
  # quadrature only for the non-NA entries; NA entries are reinserted below
  na_entries <- is.na(f)
  arg_non_na <- if (length(arg) == 1) arg else arg[!na_entries]
  quads <- if (any(!na_entries)) {
    map2(
      arg_non_na,
      tf_evaluate(f[!na_entries], arg_non_na),
      \(x, y) quad_trapez(arg = x, evaluations = y)
    )
  } else {
    list()
  }
  warn_integration_limits(f[!na_entries], quads, arg_non_na)
  if (definite) {
    ret <- rep(NA_real_, length(f))
    ret[!na_entries] <- map_dbl(quads, sum)
    return(setNames(ret, names(f)))
  }
  data_list <- map(quads, cumsum)
  names(data_list) <- names(f)[!na_entries]
  # for irregular `f`, `arg` holds per-curve grids and must stay a list;
  # flattening would yield an unsorted vector and fail `tfd.list`'s checks.
  arg_out <- if (length(arg_non_na) == 1) arg_non_na[[1]] else arg_non_na
  # with per-curve limits (irregular f, default args) `limits` is a list of
  # 2-vectors; collapse to a single [min(lower), max(upper)] domain.
  lims <- do.call(rbind, unname(limits))
  domain_out <- c(min(lims[, 1]), max(lims[, 2]))
  ret <- tfd(
    data = data_list,
    arg = arg_out,
    domain = domain_out,
    evaluator = !!attr(f, "evaluator_name")
  )
  restore_na_entries(ret, na_entries, names(f))
}

# warn (once) if functions are NA because the limits of integration lie
# outside the range of their observed `arg` (re-gridded objects keep their
# domain, #319)
warn_integration_limits <- function(f, quads, arg) {
  if (!length(quads)) {
    return(invisible(NULL))
  }
  f_arg <- ensure_list(tf_arg(f))
  arg <- rep_len(arg, length(quads))
  f_arg <- rep_len(f_arg, length(quads))
  outside <- pmap_lgl(list(quads, arg, f_arg), \(q, a, fa) {
    anyNA(q) && (min(a) < min(fa) || max(a) > max(fa))
  })
  if (!any(outside)) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    c(
      "{sum(outside)} function{?s} {?is/are} not observed up to the limits of
        integration: {?its/their} integral{?s} {?is/are} {.code NA}.",
      i = "Supply {.arg lower} and {.arg upper} (e.g. the range of
        {.code tf_arg(f)}), or restrict the domain with
        {.code tfd(f, domain = ...)} or {.fn tf_zoom}."
    ),
    class = "tf_warning_integration_limits"
  )
}

#' @rdname tf_integrate
#' @export
tf_integrate.tfb <- function(
  f,
  arg = tf_arg(f),
  lower = tf_domain(f)[1],
  upper = tf_domain(f)[2],
  definite = TRUE,
  ...
) {
  assert_arg(arg, f)
  assert_limit(lower, f)
  assert_limit(upper, f)
  if (definite) {
    # re-gridding keeps the domain (#319): add the limits that `arg` doesn't
    # reach to the grid, so the basis is evaluated there (limits inside the
    # range of `arg` are interpolated as before)
    limits <- c(lower, upper)
    grid <- map(ensure_list(arg), \(a) {
      lim <- map_dbl(limits, snap_to_grid, grid = a)
      sort_unique(c(a, lim[lim < min(a) | lim > max(a)]))
    })
    if (length(grid) == 1) {
      grid <- grid[[1]]
    }
    return(tf_integrate(
      tfd(f, arg = grid),
      lower = lower,
      upper = upper,
      arg = grid
    ))
  }
  limits <- cbind(lower, upper)
  if (nrow(limits) > 1) {
    .NotYetImplemented()
  } # needs vd-data
  arg <- c(
    limits[1],
    arg[arg > limits[1] & arg < limits[2]],
    limits[2]
  )
  tf_derive(f, order = -1, arg = arg, lower = lower, upper = upper)
}
