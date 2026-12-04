#' Change (basis) representation of a `tf`-object
#'
#' Apply the representation of one `tf`-object to another; i.e. re-express it in
#' the other's basis, on its grid, etc.\cr
#' Useful for making different functional data objects compatible so they can
#' be combined, compared or computed with.
#'
#' This uses double dispatch (S3) internally, so the methods defined below are
#' themselves generics for methods `tf_rebase.tfd.tfd`,
#' `tf_rebase.tfd.tfb_spline`, `tf_rebase.tfd.tfb_fpc`, `tf_rebase.tfb.tfd`,
#' `tf_rebase.tfb.tfb` that dispatch on `object_from`.
#'
#' @param object a `tf` object whose representation should be changed.
#' @param basis_from  the `tf` object with the desired basis, `arg`, `evaluator`, etc.
#' @param arg optional new `arg` values, defaults to those of `basis_from`.
#' @param ... forwarded to the `tfb` or `tfd` constructors. For a `tfd`
#'   result, an `evaluator` (written out in full, in the forms accepted by
#'   [tfd()]) is stored in the result instead of that of `basis_from`;
#'   `evaluator = NULL` means the default `tf_approx_linear`. For a `tfd`
#'   `object`, this evaluator also computes the values on the new `arg`;
#'   without it, the stored evaluator of `object` does (not that of
#'   `basis_from`).
#' @returns a `tf`-vector containing the data of `object` in the same representation
#'   as `basis_from` (potentially modified by the arguments given in `...`).
#' @examples
#' x <- tf_rgp(3)
#' xb <- tfb(x, k = 8, penalized = FALSE, verbose = FALSE)
#' tf_rebase(tf_rgp(3), xb)
#'
#' @export
tf_rebase <- function(object, basis_from, arg = tf_arg(basis_from), ...) {
  UseMethod("tf_rebase", object)
}

#-------------------------------------------------------------------------------
#' @export
#' @method tf_rebase tfd
#' @describeIn tf_rebase re-express a `tfd`-vector in the same representation as
#'    some other  `tf`-vector
tf_rebase.tfd <- function(object, basis_from, arg = tf_arg(basis_from), ...) {
  UseMethod("tf_rebase.tfd", basis_from)
}

#' @export
tf_rebase.tfd.tfd <- function(
  object,
  basis_from,
  arg = tf_arg(basis_from),
  ...,
  evaluator
) {
  assert_domain_x_in_to(x = object, to = basis_from)
  check_evaluator_not_abbreviated(...)
  # an explicit evaluator is resolved where the user wrote it, used to
  # re-evaluate `object` and stored; NULL: `object`'s evaluator computes (as
  # before), the default is stored (#323)
  has_evaluator <- !missing(evaluator)
  explicit <- if (has_evaluator) {
    resolve_evaluator(enquo(evaluator), \() evaluator, env = caller_env())
  }

  default_arg <- identical(arg, tf_arg(basis_from))

  if (
    is_irreg(basis_from) &&
      vec_size(basis_from) != 0 &&
      vec_size(basis_from) != vec_size(object)
  ) {
    if (vec_size(object) != 1) {
      cli::cli_abort(
        "Can't rebase {.cls tfd} with irregular {.cls tfd} of incompatible size."
      )
    }
    # if <object> is length 1, extrapolate it to *all* eval points of
    # basis_from by default
    if (default_arg) {
      arg <- sort_unique(arg, simplify = TRUE)
      cli::cli_inform(
        "Using all {length(arg)} unique time points from {.arg basis_from} for new {.arg arg}."
      )
      default_arg <- FALSE
    }
  }

  if (!identical(tf_arg(object), arg)) {
    # (an evaluator given by position in `...` reaches tfd(), as before)
    object <- if (is.null(explicit)) {
      tfd(object, arg, domain = tf_domain(basis_from), ...)
    } else {
      inject(tfd(
        object,
        arg,
        domain = tf_domain(basis_from),
        ...,
        evaluator = !!explicit
      ))
    }
  }
  if (is_irreg(basis_from)) {
    object <- as.tfd_irreg(object)
  }
  attr(object, "domain") <- tf_domain(basis_from)
  stored <- if (has_evaluator) {
    explicit %||% default_evaluator()
  } else {
    stored_evaluator(basis_from)
  }
  set_stored_evaluator(object, stored)
}

#' @export
tf_rebase.tfd.tfb_spline <- function(
  object,
  basis_from,
  arg = tf_arg(basis_from),
  ...
) {
  assert_same_domains(object, basis_from)
  assert_arg(arg, basis_from)
  arg <- if (is.list(arg)) {
    if (length(arg) != 1L) {
      cli::cli_abort(
        "{.arg arg} must be a single evaluation grid for {.cls tfb_spline}."
      )
    }
    arg[[1L]]
  } else {
    arg
  }
  abort_nonfinite_tf(object, "tfb_spline")
  dots <- list(...)
  basis_args <- attr(basis_from, "basis_args")
  dots$penalized <- dots$penalized %||% !is.na(basis_args$sp)
  # NA functions stay NA functions, at their positions (#321)
  na_entries <- is.na(object)
  names_out <- names(object)
  if (all(na_entries)) {
    return(rebase_all_na(basis_from, na_entries, names_out, arg))
  }
  object <- object[!na_entries]
  # messages about single functions name their position in the input
  names(object) <- names_out[!na_entries] %||% as.character(which(!na_entries))

  # Fit on object's NATIVE arg values, reusing basis_from's mgcv spec -- no
  # pre-interpolation (that would compound interpolation error on top of basis
  # approximation error). spec_override skips mgcv's unique-args-vs-k check
  # so the under-determined case (n_obs <= k) succeeds via the penalty.
  fit <- do.call(
    new_tfb_spline,
    c(
      list(
        data = tf_2_df(object),
        domain = tf_domain(basis_from),
        sp = basis_args$sp,
        family = attr(basis_from, "family"),
        spec_override = environment(attr(basis_from, "basis"))$spec
      ),
      dots
    )
  )

  # Re-home onto the requested arg plus basis_from's closure / labels: the
  # coefficients ARE the spline function in basis-coordinate space; the stored
  # basis_matrix is just cached evaluation at the stored arg. With default arg,
  # this still makes `same_basis(result, basis_from)` TRUE so downstream
  # arithmetic stays warning-free; custom arg gets a correctly matched cache.
  attr(fit, "arg") <- arg
  attr(fit, "basis") <- attr(basis_from, "basis")
  attr(fit, "basis_matrix") <- attr(basis_from, "basis")(arg)
  attr(fit, "basis_args") <- attr(basis_from, "basis_args")
  attr(fit, "basis_label") <- attr(basis_from, "basis_label")
  attr(fit, "family_label") <- attr(basis_from, "family_label")
  restore_na_entries(fit, na_entries, names_out)
}

#' @export
tf_rebase.tfd.tfb_fpc <- function(
  object,
  basis_from,
  arg = tf_arg(basis_from),
  ...
) {
  assert_same_domains(object, basis_from)
  assert_arg(arg, object)
  abort_nonfinite_tf(object, "tfb_fpc")
  # NA functions stay NA functions, at their positions (#321); so do
  # functions without values on `arg`
  na_entries <- is.na(object)
  names_out <- names(object)
  per_function <- is.list(arg) && length(arg) > 1
  if (!all(na_entries)) {
    kept <- which(!na_entries)
    arg_kept <- if (per_function) arg[kept] else arg
    object_on_arg <- withCallingHandlers(
      tf_interpolate(object[kept], arg = arg_kept),
      # (reported below, with positions in `object`)
      tf_na_entries_created = \(w) invokeRestart("muffleWarning")
    )
    new_na <- is.na(object_on_arg)
    if (any(new_na)) {
      warn_na_entries_created(kept[new_na])
    }
    na_entries[kept[new_na]] <- TRUE
    object_on_arg <- object_on_arg[!new_na]
    if (per_function) arg_kept <- arg_kept[!new_na]
  }
  if (all(na_entries)) {
    return(rebase_all_na(basis_from, na_entries, names_out, arg))
  }
  fit <- new_tfb_fpc(
    data = tf_2_df(object_on_arg),
    basis_from = basis_from,
    domain = tf_domain(basis_from),
    arg = arg_kept,
    ...
  )
  restore_na_entries(fit, na_entries, names_out)
}

# NA functions in the basis of `basis_from`, evaluated on `arg` (#321)
rebase_all_na <- function(basis_from, na_entries, names_out, arg) {
  ret <- restore_na_entries(
    basis_from[0],
    na_entries,
    names_out,
    ref_tfb = basis_from
  )
  arg <- sort_unique(unlist(arg, use.names = FALSE))
  arg_from <- tf_arg(basis_from)
  if (length(arg) == length(arg_from) && all(arg == arg_from)) {
    return(ret)
  }
  attr(ret, "arg") <- arg
  attr(ret, "basis_matrix") <- if (length(arg)) {
    attr(basis_from, "basis")(arg)
  } else {
    attr(basis_from, "basis_matrix")[0, , drop = FALSE]
  }
  if (is_tfb_fpc(basis_from) && length(arg) > 1) {
    # as new_tfb_fpc() for data on `arg`: FPCs aren't extrapolated (a single
    # `arg` defines no domain: keep the basis' domain, as for an empty `arg`)
    attr(ret, "domain") <- range(arg)
  }
  ret
}

#-------------------------------------------------------------------------------
#' @export
#' @method tf_rebase tfb
#' @describeIn tf_rebase re-express a `tfb`-vector in the same representation as
#'   some other `tf`-vector.
tf_rebase.tfb <- function(object, basis_from, arg = tf_arg(basis_from), ...) {
  UseMethod("tf_rebase.tfb", basis_from)
}

#' @export
tf_rebase.tfb.tfd <- function(
  object,
  basis_from,
  arg = tf_arg(basis_from),
  ...,
  evaluator
) {
  assert_domain_x_in_to(x = object, to = basis_from)
  check_evaluator_not_abbreviated(...)
  # an explicit evaluator is resolved where the user wrote it (NULL: the
  # default), otherwise the stored evaluator of `basis_from` is reused
  # (#261, #323)
  explicit <- if (!missing(evaluator)) {
    resolve_evaluator(enquo(evaluator), \() evaluator, env = caller_env()) %||%
      default_evaluator()
  }
  tfd_args <- modifyList(list(domain = tf_domain(basis_from)), list(...))
  tfd_args["evaluator"] <- list(explicit %||% stored_evaluator(basis_from))
  do.call(tfd, append(tfd_args, list(data = object, arg = arg)))
}

#' @export
tf_rebase.tfb.tfb <- function(
  object,
  basis_from,
  arg = tf_arg(basis_from),
  ...
) {
  assert_same_domains(object, basis_from) # no extrapolation of basis
  tf_rebase(tfd(object), basis_from, arg = arg, ...)
}
