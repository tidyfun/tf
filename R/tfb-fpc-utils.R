#' Eigenfunctions via weighted, regularized SVD
#'
#' Compute (truncated) orthonormal eigenfunctions and scores
#' for (partially missing) data on a common (potentially non-equidistant) grid.
#'
#' Performs a weighted SVD with trapezoidal quadrature weights s.t. returned
#' vectors represent (evaluations of)
#' orthonormal eigen*functions* \eqn{\phi_j(t)}, not eigen*vectors*
#' \eqn{\phi_j = (\phi_j(t_1), \dots, \phi_j(t_n))}, specifically:\cr
#' \eqn{\int_T \phi_j(t)^2 dt \approx \sum_i \Delta_i \phi_j(t_i)^2 = 1}
#' given quadrature weights \eqn{\Delta_i}, not
#' \eqn{\phi_j'\phi_j = \sum_i \phi_j(t_i)^2 = 1};\cr
#' \eqn{\int_T \phi_j(t) \phi_k(t) dt = 0} not
#' \eqn{\phi_j'\phi_k = \sum_i \phi_j(t_i)\phi_k(t_i) = 0}.\cr
#' For incomplete data, this uses a soft-impute iterative-SVD scheme
#' (see references). Note that this will not work well for data on a common grid
#' if more than a few percent of data points are missing, and it breaks down
#' completely for truly irregular data with no/few common timepoints, even if
#' observed very densely. For such data, either re-evaluate on a common grid
#' first or use more advanced FPCA approaches like `refund::fpca_sc()`,
#' see last example for [tfb_fpc()]
#'
#' @param data numeric matrix of function evaluations
#'   (each row is one curve, no NAs).
#' @param arg numeric vector of argument values.
#' @param pve percentage of variance explained.
#' @returns a list with entries
#' - `mu` estimated mean function (numeric vector)
#' - `efunctions` estimated FPCs (numeric matrix, columns represent FPCs)
#' - `scores` estimated FPC scores (one row per observed curve)
#' - `npc` how many FPCs were returned for the given `pve` (integer)
#' - `scoring_function` a function that returns FPC scores for new data
#'    and given eigenfunctions, see `tf:::.fpc_wsvd_scores` for an example.
#' @author Fabian Scheipl
#' @references the soft-impute SVD algorithm for incomplete data is described in
#' `r format_bib("mazumder2010")`
#' @family tfb-class
#' @family tfb_fpc-class
#' @examples
#' arg <- seq(0, 1, length.out = 41)
#' data <- t(sapply(seq(0, 2 * pi, length.out = 10),
#'                  function(p) sin(2 * pi * arg + p)))
#' fpc <- fpc_wsvd(data, arg = arg, pve = 0.99)
#' fpc$npc
#' @export
fpc_wsvd <- function(data, arg, pve = 0.995) {
  UseMethod("fpc_wsvd")
}

#' @rdname fpc_wsvd
#' @export
fpc_wsvd.matrix <- function(data, arg, pve = 0.995) {
  assert_matrix(data, mode = "numeric", min.cols = 2, min.rows = 1)
  assert_numeric(arg, any.missing = FALSE, sorted = TRUE, len = ncol(data))
  assert_number(pve, lower = 0, upper = 1)
  if (nrow(data) < 2) {
    cli::cli_abort(
      c(
        "Can't estimate FPCs from fewer than 2 functions.",
        i = "{.arg data} contains {nrow(data)} non-{.code NA} function{?s}."
      ),
      class = "tf_error_fpc_too_few"
    )
  }

  if (any(is.infinite(data))) {
    cli::cli_abort(
      c(
        "Can't estimate FPCs from non-finite values.",
        i = "{.arg data} contains {sum(is.infinite(data))} infinite value{?s}."
      ),
      class = "tf_error_fpc_nonfinite"
    )
  }

  # trapezoid integration weights:
  weights <- trapezoid_weights(arg)
  mean <- colMeans(data, na.rm = TRUE)
  # no variation around the mean: deviations from the mean at the level of
  # rounding errors of the mean (invariant to translation and scaling of the
  # values, and to the scale of `arg`)
  deviation <- max(abs(t(data) - mean), na.rm = TRUE)
  if (
    !isTRUE(deviation > 8 * .Machine$double.eps * max(abs(mean), na.rm = TRUE))
  ) {
    cli::cli_abort(
      "Can't estimate FPCs: the functions in {.arg data} don't vary around their mean.",
      class = "tf_error_fpc_too_few"
    )
  }

  data_wc <- t((t(data) - mean) * sqrt(weights))

  nas <- is.na(data)
  pc <- if (!any(nas)) {
    svd(data_wc, nu = 0, nv = min(dim(data)))
  } else {
    cli::cli_inform(
      "Using soft-impute SVD on {round(mean(nas) * 100, 1)}% missing data."
    )
    if (pve + mean(nas) > 1) {
      cli::cli_inform(c(
        x = "High {.arg pve} combined with high missingness likely to yield bad FPC estimates."
      ))
    }
    simpute_svd(data_wc)
  }

  if (!isTRUE(max(pc$d) > 0)) {
    cli::cli_abort(
      "Can't estimate FPCs: the functions in {.arg data} don't vary around their mean.",
      class = "tf_error_fpc_too_few"
    )
  }
  pve_observed <- cumsum(pc$d^2) / sum(pc$d^2)
  use <- min(which(pve_observed >= pve))

  efunctions <- pc$v[, 1:use] / sqrt(weights)

  if (any(nas)) {
    # slightly smooth efunctions from incomplete data to reduce artefacts
    efunctions <- apply(
      efunctions,
      2,
      \(ef) lowess(x = arg, y = ef, f = 0.15)$y
    )
  }
  evalues <- (pc$d[1:use])^2
  scores <- .fpc_wsvd_scores(data, efunctions, mean, weights) #!!

  list(
    mu = mean,
    efunctions = efunctions,
    scores = scores,
    npc = use,
    evalues = evalues,
    error_variance = cumsum((pc$d^2)[-(1:use)]),
    scoring_function = .fpc_wsvd_scores
  )
}

# extract scoring function for reuse in tf_rebase
# performs simple (weighted) LS fit of data onto the eigenfunctions.
.fpc_wsvd_scores <- function(data_matrix, efunctions, mean, weights) {
  w_mat <- matrix(
    weights,
    ncol = length(weights),
    nrow = nrow(data_matrix),
    byrow = TRUE
  )
  w_mat[is.na(data_matrix)] <- 0
  data_matrix[is.na(data_matrix)] <- 0
  data_wc <- t((t(data_matrix) - mean) * sqrt(t(w_mat)))
  t(qr.coef(qr(efunctions), t(data_wc) / sqrt(weights)))
}

#' @rdname fpc_wsvd
#' @export
fpc_wsvd.data.frame <- function(data, arg, pve = 0.995) {
  data_mat <- df_2_mat(data)
  fpc_wsvd.matrix(data_mat, arg = attr(data_mat, "arg"), pve = pve)
}

#---------------------------------------------------------------------------

fpc_wrapper <- function(efunctions) {
  function(arg) {
    t(efunctions[, arg, interpolate = TRUE, matrix = TRUE])
  }
}
