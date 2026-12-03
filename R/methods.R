#' Utility functions for `tf`-objects
#'
#' A bunch of methods & utilities that do what they say: get or set the
#' respective attributes of a `tf`-object.
#'
#' @param f an `tf` object.
#' @param x an `tf` object.
#' @returns either the respective attribute or, for setters (assignment functions),
#'   the input object with modified properties.
#' @examples
#' x <- tf_rgp(3)
#' tf_arg(x)
#' tf_evaluations(x)
#' tf_count(x)
#' tf_domain(x)
#' tf_evaluator(x)
#' tf_evaluate(x, 0.25)
#' tf_evaluator(x) <- tf_approx_none
#' tf_evaluate(x, 0.25)
#' c(is_tf(x), is_tfd(x), is_reg(x), is_irreg(x))
#'
#' xb <- tfb(x, k = 4, penalized = FALSE, verbose = FALSE)
#' tf_basis(xb)
#' tf_basis(xb)(c(0, .1, .2))
#' c(is_tfb(xb), is_tfb_spline(xb), is_tfb_fpc(xb))
#' @rdname tfmethods
#' @family tidyfun utility functions
#' @export
tf_arg <- function(f) UseMethod("tf_arg")

#' @export
tf_arg.default <- function(f) .NotYetImplemented()

#' @export
tf_arg.tfd_irreg <- function(f) {
  map(f, \(x) if (is.null(x)) numeric(0) else x$arg)
}

#' @export
tf_arg.tfd_reg <- function(f) attr(f, "arg")[[1]]

#' @export
tf_arg.tfb <- function(f) attr(f, "arg")

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
tf_evaluations <- function(f) UseMethod("tf_evaluations")

#' @export
tf_evaluations.default <- function(f) .NotYetImplemented()

#' @export
tf_evaluations.tfd_reg <- function(f) {
  vec_data(f)
}

#' @export
tf_evaluations.tfd_irreg <- function(f) {
  map(f, \(x) if (is.null(x)) NULL else x$value)
}

#' @export
tf_evaluations.tfb <- function(f) {
  evals <- map(f, \(x) {
    if (is.null(x)) {
      return(NULL)
    }
    drop(attr(f, "basis_matrix") %*% x) |> unname()
  })
  if (!is_tfb_fpc(f) && vec_size(f) > 0) {
    evals <- map(evals, \(x) {
      if (is.null(x)) {
        return(NULL)
      }
      attr(f, "family")$linkinv(x)
    })
  }
  evals
}

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
tf_count <- function(f) UseMethod("tf_count")

#' @export
tf_count.default <- function(f) .NotYetImplemented()

#' @export
tf_count.tfd_irreg <- function(f) {
  ret <- lengths(tf_evaluations(f))
  ret[is.na(f)] <- 0
  ret
}

#' @export
tf_count.tfd_reg <- function(f) length(tf_arg(f))

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
tf_domain <- function(f) {
  assert_tf(f)
  attr(f, "domain")
}

#' @rdname tfmethods
#' @export
`tf_domain<-` <- function(x, value) {
  assert_tf(x)
  assert_numeric(
    value,
    any.missing = FALSE,
    len = 2,
    unique = TRUE,
    sorted = TRUE
  )
  cli::cli_warn(c(
    x = "This changes the functions' domain but not their argument values!",
    i = "To restrict functions to a part of their domain, use {.fn tf_zoom}."
  ))
  attr(x, "domain") <- value
  x
}

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
tf_evaluator <- function(f) {
  assert_tfd(f)
  attr(f, "evaluator")
}

#' @rdname tfmethods
#' @param value **for `tf_evaluator<-`:** a function that can be used to
#'   interpolate a `tfd`, or the name of one (a string), accepted in the same
#'   forms as the `evaluator` argument of [tfd()]: the function is resolved
#'   in the calling environment and stored in `x`, so locally defined
#'   evaluators work (their enclosing environment is kept alive and saved
#'   with `x`, see [tfd()]). Needs to accept vector arguments
#'   `x`, `arg`, `evaluations` and return evaluations of the function defined by
#'   `arg`, `evaluations` at `x`. \cr
#'   **for `tf_arg<-`:** (list of) new `arg`-values. \cr
#'   **for `tf_domain<-`:** sorted numeric vector with the 2 new endpoints of
#'   the domain. \cr
#' @export
`tf_evaluator<-` <- function(x, value) {
  # `value` arrives evaluated; its expression gives the label (#323)
  evaluator <- as_resolved_evaluator(
    value,
    expr = substitute(value),
    env = parent.frame()
  )
  if (is.null(evaluator)) {
    cli::cli_abort(
      "{.arg value} must be a function or the name of a function, not {.code NULL}."
    )
  }
  assert_tfd(x)
  assert_set_equal(formalArgs(evaluator$fun), c("x", "arg", "evaluations"))
  attr(x, "evaluator_name") <- evaluator$name
  attr(x, "evaluator") <- evaluator$fun
  x
}

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @param as_tfd should the basis be returned as a `tfd`-vector evaluated on
#'   `tf_arg(f)`? Defaults to `FALSE`, which returns the matrix of basis functions
#'    (columns) evaluated on `tf_arg(f)` (rows).
#' @export
tf_basis <- function(f, as_tfd = FALSE) {
  assert_tfb(f)
  basis <- attr(f, "basis")
  if (!as_tfd) {
    return(basis)
  }
  tf_arg(f) |>
    basis() |>
    t() |>
    tfd(arg = tf_arg(f))
}

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
`tf_arg<-` <- function(x, value) {
  cli::cli_warn(c(
    x = "This changes arguments without changing the corresponding function values!",
    i = "In order to re-evaluate functions on a new grid, use {.fn tf_interpolate}."
  ))
  UseMethod("tf_arg<-")
}

#' @rdname tfmethods
#' @export
`tf_arg<-.tfd_irreg` <- function(x, value) {
  assert_arg(value, x, check_unique = FALSE)
  value <- ensure_list(value)
  if (length(value) == 1) {
    value <- rep(value, length(x))
  }
  ret <- irreg_pairs(value, tf_evaluations(x))
  attributes(ret) <- attributes(x)
  ret
}

#' @rdname tfmethods
#' @export
`tf_arg<-.tfd_reg` <- function(x, value) {
  assert_arg(value, x, check_unique = FALSE)
  if (length(unlist(value, use.names = FALSE)) != length(tf_arg(x))) {
    cli::cli_abort(
      "{.code length(arg)} not the same as original -- use {.fn tf_interpolate}."
    )
  }
  if (length(ensure_list(value)) != 1) {
    cli::cli_abort(
      "Can't assign irregular argument list to {.cls {class(x)[1]}}."
    )
  }

  attr(x, "arg") <- ensure_list(value)
  x
}

#' @rdname tfmethods
#' @export
`tf_arg<-.tfb` <- `tf_arg<-.tfd_reg`

# TODO: add pipe-able modify_xx that call assignment functions on their first arg

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @param object a `tfb` object.
#' @param ... not used.
#' @export
#' @importFrom stats coef
coef.tfb <- function(object, ...) {
  nms <- names(object)
  attributes(object) <- NULL
  names(object) <- nms
  object
}

#' @export
#' @rdname tfmethods
rev.tf <- function(x) {
  x[rev(seq_along(x))]
}

#' @export
#' @rdname tfmethods
rev.tf_mv <- rev.tf

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
is.na.tf <- function(x) {
  # NA functions are stored as NULL; objects from older versions may also
  # store NA evaluations, so check all values only if the first one is NA
  map_lgl(unclass(x), \(x) is.null(x) || (is.na(x[1]) && allMissing(x)))
}

#' @rdname tfmethods
#' @export
is.na.tfd_irreg <- function(x) {
  map_lgl(unclass(x), \(x) {
    is.null(x) ||
      is.null(x$value) ||
      (is.na(x$value[1]) && allMissing(x$value))
  })
}

#-------------------------------------------------------------------------------

#' @rdname tfmethods
#' @export
is_tf <- function(x) inherits(x, "tf")

#' @rdname tfmethods
#' @description `is_tf_1d()` distinguishes *univariate* `tf` vectors (length-`n`
#'   samples of `f: R -> R`) from any `tf` vector. Returns `TRUE` for `tfd` /
#'   `tfb` and `FALSE` for `tfd_mv` / `tfb_mv`. Useful as a dispatch / guard
#'   predicate inside helpers that assume scalar per-arg evaluations.
#' @export
is_tf_1d <- function(x) inherits(x, "tf") && !inherits(x, "tf_mv")

#' @rdname tfmethods
#' @export
is_tfd <- function(x) inherits(x, "tfd")

#' @rdname tfmethods
#' @export
is_reg <- function(x) inherits(x, "tfd_reg")

#' @rdname tfmethods
#' @export
is_tfd_reg <- is_reg

#' @rdname tfmethods
#' @export
is_irreg <- function(x) inherits(x, "tfd_irreg")

#' @rdname tfmethods
#' @export
is_tfd_irreg <- is_irreg

#' @rdname tfmethods
#' @export
is_tfb <- function(x) inherits(x, "tfb")

#' @rdname tfmethods
#' @export
is_tfb_spline <- function(x) inherits(x, "tfb_spline")

#' @rdname tfmethods
#' @export
is_tfb_fpc <- function(x) inherits(x, "tfb_fpc")

#' @rdname tfmethods
#' @export
is_tf_mv <- function(x) inherits(x, "tf_mv")

#' @rdname tfmethods
#' @export
is_tfd_mv <- function(x) inherits(x, "tfd_mv")

#' @rdname tfmethods
#' @export
is_tfb_mv <- function(x) inherits(x, "tfb_mv")
