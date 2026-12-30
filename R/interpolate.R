#' Re-evaluate `tf`-objects on a new grid of argument values.
#'
#' @description Change the internal representation of a `tf`-object so that it
#' uses a different grid of argument values (`arg`). Useful for
#'
#' - thinning out dense grids to make data smaller
#' - filling out sparse grids to make derivatives/integrals and locating extrema
#'  or zero crossings more accurate (... *if* the interpolation works well ...)
#' - making irregular functional data into (more) regular data.
#'
#' For `tfd`-objects, this is just syntactic sugar for `tfd(object, arg = arg)`.
#' To inter/extrapolate more reliably and avoid `NA`s, call
#' `tf_interpolate` with `evaluator = tf_approx_fill_extend`.\cr
#' For `tfb`-objects, this re-evaluates basis functions on the new grid which can
#' speed up subsequent computations if they all use that grid.
#' NB: **To reliably impute very irregular data on a regular, common grid,
#' you'll be better off doing FPCA-based imputation or other model-based
#' approaches in most cases.**
#'
#' @param object an object inheriting from `tf`.
#' @param arg a vector of argument values on which to evaluate the functions in
#'   `object`, or a list of such vectors, one for each function. `tfb`-objects
#'   have one common grid for all functions, so different `arg`s for each
#'   function are an error for these: use `tfd(object, arg = arg)` instead.
#' @param ...  additional arguments handed over to `tfd` or `tfb`, for the
#'   construction of the returned object.
#' @param evaluator for `tfd`: the evaluator used to compute the values on
#'   `arg` and stored in the result, in the forms accepted by [tfd()]. If
#'   omitted or `NULL`, the stored evaluator of `object` is used. Must be
#'   written out in full.
#' @returns a `tfd` or `tfb` object on the new grid given by `arg`.
#' @seealso [tf_rebase()], which is more general.
#' @family tidyfun inter/extrapolation functions
#' @export
#' @examples
#' \donttest{
#' # thinning out a densely observed tfd
#' dense <- tf_rgp(10, arg = seq(0, 1, length.out = 1001))
#' less_dense <- tf_interpolate(dense, arg = seq(0, 1, length.out = 101))
#' dense
#' less_dense
#' # filling out sparse data (use a suitable evaluator-function!)
#' sparse <- tf_rgp(10, arg = seq(0, 5, length.out = 11))
#' plot(sparse, points = TRUE)
#' # change evaluator for better interpolation
#' tfd(sparse, evaluator = tf_approx_spline) |>
#'   tf_interpolate(arg = seq(0, 5, length.out = 201)) |>
#'   lines(col = 2, lty = 2)
#'
#' set.seed(1860)
#' sparse_irregular <- tf_rgp(5) |>
#'   tf_sparsify(0.5) |>
#'   tf_jiggle()
#' tf_interpolate(sparse_irregular, arg = seq(0, 1, length.out = 51))
#' }
tf_interpolate <- function(object, arg, ...) UseMethod("tf_interpolate")

#' @export
#' @rdname tf_interpolate
#' @family tidyfun setters
tf_interpolate.tfb <- function(object, arg, ...) {
  assert_arg(arg, object)
  if (is.list(arg)) {
    # a tfb has a single common grid. Compared exactly, not up to tolerance:
    # anything else would silently evaluate on the wrong grid (#327)
    arg <- unique(map(arg, as.double))
    if (length(arg) > 1L) {
      cli::cli_abort(c(
        "Can't use different {.arg arg} for each function in a {.cls tfb}.",
        i = "Use {.code tfd(object, arg = arg)} instead."
      ))
    }
    arg <- arg[[1]]
  }
  attr(object, "arg") <- arg
  attr(object, "basis_matrix") <- attr(object, "basis")(arg)
  object
}

#' @export
#' @rdname tf_interpolate
#' @family tidyfun setters
tf_interpolate.tfd <- function(object, arg, ..., evaluator) {
  check_evaluator_not_abbreviated(...)
  if (missing(evaluator)) {
    return(tfd(object, arg = arg, ...))
  }
  # resolved here, where the caller's environment is known (#323)
  evaluator <- resolve_evaluator(
    enquo(evaluator),
    \() evaluator,
    env = caller_env()
  )
  inject(tfd(object, arg = arg, ..., evaluator = !!evaluator))
}

#' @export
#' @rdname tf_interpolate
tf_interpolate.tf_mv <- function(object, arg, ..., evaluator) {
  check_evaluator_not_abbreviated(...)
  comp_names <- attr(object, "comp_names")
  has_evaluator <- !missing(evaluator)
  if (has_evaluator) {
    # resolved once, before the loop over the components (#323)
    evaluator <- resolve_evaluator(
      enquo(evaluator),
      \() evaluator,
      env = caller_env()
    )
  }
  comps <- imap(tf_components(object), function(comp, nm) {
    comp_arg <- tf_mv_component_arg(arg, nm, comp_names)
    if (has_evaluator) {
      inject(tf_interpolate(comp, arg = comp_arg, ..., evaluator = !!evaluator))
    } else {
      tf_interpolate(comp, arg = comp_arg, ...)
    }
  })
  new_tf_mv(comps, domain = tf_domain(object), mfpc = attr(object, "mfpc"))
}

# #' @export
# #' @rdname tf_interpolate
# tf_interpolate.tfd_irreg <- function(object, arg, force = FALSE, ...) {
#   stopifnot(!missing(arg))
#   ret <- suppressWarnings(tfd(object, arg = arg, ...))
#   if (force & is_irreg(ret) & !is.list(arg)) {
#     # fill up NAs through LOCF/NOCB
#     ret <- suppressWarnings(tfd(ret, arg = arg, evaluator = tf_approx_fill_extend))
#     tf_evaluator(ret) <- list(...)$evaluator %||% attributes(object)$evaluator_name
#   }
#   if (is_irreg(ret)) {
#     warning("tf_interpolate did not create regular data on the supplied <arg>-values.")
#   }
#   ret
# }
