#' Evaluate `tf`-vectors for given argument values
#'
#' Also used internally by the `[`-operator for `tf` data (see `?tfbrackets`) to
#' evaluate `object`, see examples.
#'
#' @param object a `tf`, or a `data.frame`-like object with `tf` columns.
#' @param arg optional evaluation grid (vector or list of vectors).
#'   Defaults to `tf_arg(object)`, implicitly.
#' @param evaluator optional. The function to use for inter/extrapolating the
#'  `tfd`. Defaults to `tf_evaluator(object)`.
#'  See e.g. [tf_approx_linear()] for details.
#' @param ... not used.
#' @returns A list of numeric vectors containing the function
#'   evaluations on `arg`.
#' @export
#' @family tidyfun inter/extrapolation functions
#' @examples
#' f <- tf_rgp(3, arg = seq(0, 1, length.out = 11))
#' tf_evaluate(f) |> str()
#' tf_evaluate(f, arg = 0.5) |> str()
#' # equivalent, as matrix:
#' f[, 0.5]
#' new_grid <- seq(0, 1, length.out = 6)
#' tf_evaluate(f, arg = new_grid) |> str()
#' # equivalent, as matrix:
#' f[, new_grid]
tf_evaluate <- function(object, arg, ...) UseMethod("tf_evaluate")

#' @export
#' @rdname tf_evaluate
tf_evaluate.default <- function(object, arg, ...) .NotYetImplemented()

#' @export
#' @rdname tf_evaluate
tf_evaluate.tfd <- function(
  object,
  arg,
  evaluator = tf_evaluator(object),
  ...
) {
  if (missing(arg) || is.null(arg)) {
    return(tf_evaluations(object))
  }
  arg <- ensure_list(arg)
  assert_arg(arg, object, check_unique = FALSE)
  tol <- arg_tolerance(tf_domain(object))
  ret <- pmap(
    list(arg, ensure_list(tf_arg(object)), tf_evaluations(object)),
    function(x, y, z) {
      if (!length(z)) {
        return(rep(NA_real_, length(x)))
      }
      evaluate_tfd_once(
        new_arg = x,
        arg = y,
        evaluations = z,
        evaluator = evaluator,
        tol = tol
      )
    }
  )

  setNames(ret, names(object))
}

evaluate_tfd_once <- function(
  new_arg,
  arg,
  evaluations,
  evaluator,
  tol = arg_tolerance(new_arg, arg)
) {
  # args that coincide with stored ones up to float noise return the stored
  # values; the tolerance scales with the domain's (or grid's) width, not with
  # |arg|, so distinct args far from 0 (e.g. 1e15 and 1e15 + 1) are not mixed up
  seen <- match_arg(new_arg, arg, tol)
  if (length(new_arg) == length(arg) && identical(seen, seq_along(arg))) {
    return(evaluations)
  }
  seen_index <- na.omit(seen)
  seen <- !is.na(seen)
  ret <- rep(NA_real_, length(new_arg))
  ret[seen] <- evaluations[seen_index]
  if (any(!seen)) {
    # evaluator may sort/uniquify its input (see zoo_wrapper); evaluate on
    # the unique sorted unseen args, then map back so duplicated `new_arg`
    # values land at the correct positions.
    unseen <- new_arg[!seen]
    u <- sort_unique(unseen)
    vals <- evaluator(u, arg = arg, evaluations = evaluations)
    ret[!seen] <- vals[match(unseen, u)]
  }
  ret
}

#' @export
#' @rdname tf_evaluate
tf_evaluate.tfb <- function(object, arg, ...) {
  if (missing(arg) || is.null(arg)) {
    return(tf_evaluations(object))
  }
  arg <- ensure_list(arg)
  assert_arg(arg, object, check_unique = FALSE)
  na_entries <- is.na(object)
  if (all(na_entries)) {
    # no basis evaluation (also for length 0): prototypes and vectors of only
    # NA entries may carry no basis (#322)
    ret <- map(rep_len(arg, length(object)), \(a) rep(NA_real_, length(a)))
  } else if (length(arg) == 1) {
    arg <- unlist(arg, use.names = FALSE)
    ret <- vector("list", length(object))
    evals <- evaluate_tfb_once(
      x = arg,
      arg = tf_arg(object),
      coefs = do.call(cbind, unname(coef(object[!na_entries]))),
      basis = attr(object, "basis"),
      X = attr(object, "basis_matrix")
    )
    # one column per curve, also for a single `arg` value or an empty `arg`
    # (then every curve gets numeric(0), like for tfd) (#322)
    dimnames(evals) <- NULL
    ret[!na_entries] <- map(seq_len(ncol(evals)), \(i) evals[, i])
    if (any(na_entries)) {
      ret[na_entries] <- list(rep(NA_real_, length(arg)))
    }
  } else {
    # build the design matrix once on the union of all requested args (one
    # basis() call instead of one per curve), then index the rows per curve
    arg_union <- sort_unique(arg, simplify = TRUE)
    X_union <- tfb_design_rows(
      x = arg_union,
      arg = tf_arg(object),
      basis = attr(object, "basis"),
      X = attr(object, "basis_matrix")
    )
    # (row names of stored basis matrices must not name the evaluations)
    dimnames(X_union) <- NULL
    ret <- map2(arg, unname(coef(object)), function(x, z) {
      if (!length(z) || anyNA(z)) {
        return(rep(NA_real_, length(x)))
      }
      drop(X_union[match(x, arg_union), , drop = FALSE] %*% z)
    })
  }
  family <- attr(object, "family")
  # (prototypes have no usable family; inverse links are applied to NA
  # evaluations as well, but some (e.g. logit's C code) reject empty input)
  has_family <- is.list(family) || is.environment(family)
  if (!is_tfb_fpc(object) && has_family && is.function(family$linkinv)) {
    ret <- map(ret, \(e) if (length(e)) family$linkinv(e) else e)
  }
  setNames(ret, names(object))
}

# Rows of the basis design matrix for arg values `x`: reuse the stored rows
# of `X` for values on the original grid `arg`, call `basis()` only for the rest.
tfb_design_rows <- function(x, arg, basis, X) {
  seen <- match(x, arg)
  seen_index <- na.omit(seen)
  seen <- !is.na(seen)
  if (all(seen)) {
    return(X[seen_index, , drop = FALSE])
  }
  # drop = FALSE: a single off-grid `x` must stay a 1-row matrix (#302)
  Xnew <- X[rep(1, length(x)), , drop = FALSE]
  if (any(seen)) {
    Xnew[seen, ] <- X[seen_index, , drop = FALSE]
  }
  Xnew[!seen, ] <- basis(x[!seen])
  Xnew
}

# returns a [length(x), ncol(coefs)] matrix (never dropped to a vector)
evaluate_tfb_once <- function(x, arg, coefs, basis, X) {
  tfb_design_rows(x, arg, basis, X) %*% coefs
}
