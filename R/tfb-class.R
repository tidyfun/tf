#' Constructors for functional data in basis representation
#'
#' Various constructors for `tfb`-vectors from different kinds of inputs.
#'
#' `tfb` is a wrapper for functions that set up spline-, principal component- or
#' wavelet-based representations of functional data. For all three, the input
#' data \eqn{x_i(t)} are represented as weighted sums of a set of common basis
#' functions \eqn{B_k(t); k = 1,\dots, K} identical for all observations and
#' weight or coefficient vectors \eqn{b_i = (b_{i1}, \dots, b_{iK})} estimated
#' for each observation: \eqn{x_i(t) \approx \sum_k B_k(t) b_{ik}}. Depending on
#' the value of `basis`, the basis functions \eqn{B(t)} will either be `spline`
#' functions or the first few estimated eigenfunctions of the covariance
#' operator of the \eqn{x(t)} (`fpc`) or wavelets (`wavelet`).
#'
#' See **[tfb_spline()]** for more details on spline basis representation (the
#' default). See **[tfb_fpc()]** for using an functional principal component
#' representation with an orthonormal basis estimated from the data instead.
#'
#' **`NA` functions** (entries without any observed value, `NULL` entries of
#' `tf` input) keep their position and are `NA` in the result: the basis is
#' estimated from the other functions. Raw input (matrices, data frames,
#' lists) that yields `NA` functions gives a `tf_na_entries_created` warning,
#' like [tfd()]; converting a `tf` with `NA` entries does not. For input that
#' consists only of `NA` functions, [tfb_spline()] returns `NA` functions in a
#' spline basis set up on the supplied `arg` values (and aborts if it can't
#' set one up), while [tfb_fpc()] aborts: FPCs can't be estimated without data.
#' Failed spline fits of single functions become `NA` functions with a
#' `tf_warning_fit_failed` warning.
#'
#' @param data a `matrix`, `data.frame` or `list` of suitable shape, or another
#'   `tf`-object containing functional data.
#' @param basis either "`spline`" (see [tfb_spline()], the default) or "`fpc`"
#'   (see [tfb_fpc()]).
#'   (`wavelet` not implemented yet)
#' @param ... further arguments for [tfb_spline()] or [tfb_fpc()].
#' @returns a `tfb`-object (or a `data.frame`/`matrix` for the conversion
#'   functions, obviously).
#' @examples
#' arg <- seq(0, 1, length.out = 21)
#' x <- tfd(rbind(sin(2 * pi * arg), cos(2 * pi * arg)), arg = arg)
#' xb <- tfb(x, k = 8, penalized = FALSE)
#' xb
#'
#' as.tfb(x, basis = "spline", k = 8)
#' @rdname tfb
#' @family tfb-class
#' @export
tfb <- function(
  data = data_frame0(),
  basis = c("spline", "fpc", "wavelet"),
  ...
) {
  # nocov start
  basis <- match.arg(basis)
  if (vec_size(data) == 0) {
    ret <-
      switch(
        basis,
        spline = new_tfb_spline(numeric(0), ...),
        fpc = new_tfb_fpc(numeric(0), ...)
      ) #TODO: wavelet?
    return(ret)
  }
  switch(
    basis,
    spline = tfb_spline(data, ...),
    fpc = tfb_fpc(data, ...),
    wavelet = tfb_wavelet(data, ...)
  )
  # nocov end
}

# nocov start
#' @rdname tfb
tfb_wavelet <- function(data, ...) .NotYetImplemented()

# ------------------------------------------------------------------------------

#' @rdname tfb
#' @export
#' @family tfb-class
as.tfb <- function(data, basis = c("spline", "fpc"), ...) tfb(data, basis, ...)
# nocov end
