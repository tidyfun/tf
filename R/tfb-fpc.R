# the return value of an FPCA `method`: numeric mu (one value per arg),
# efunctions (one row per arg) and scores (one column per efunction), as
# vectors / matrices (also from data frames or 1-row / 1-column matrices for
# mu); returns the normalized spec.
check_fpc_spec <- function(spec, arg, call = caller_env()) {
  as_num_matrix <- function(x) {
    if (is.data.frame(x)) x <- as.matrix(x)
    if (is.numeric(x)) as.matrix(x)
  }
  ef <- if (is.list(spec)) as_num_matrix(spec$efunctions)
  sc <- if (is.list(spec)) as_num_matrix(spec$scores)
  mu <- if (is.list(spec)) as_num_matrix(spec$mu)
  ok <- !is.null(ef) &&
    !is.null(sc) &&
    !is.null(mu) &&
    min(dim(mu)) == 1 &&
    length(mu) == length(arg) &&
    nrow(ef) == length(arg) &&
    ncol(sc) == ncol(ef)
  if (!ok) {
    cli::cli_abort(
      c(
        "FPCA {.arg method} must return numeric {.field mu}, {.field efunctions} and {.field scores} of matching dimensions.",
        i = "{.field mu}: one value per {.arg arg}; {.field efunctions}: one row per {.arg arg}; {.field scores}: one column per eigenfunction."
      ),
      class = "tf_error_fpc_scores",
      call = call
    )
  }
  spec$mu <- as.numeric(mu)
  # (the names of the eigenfunctions belong to the basis, e.g. for scoring)
  dimnames(ef) <- list(NULL, colnames(ef))
  spec$efunctions <- ef
  spec$scores <- unname(sc)
  spec
}

new_tfb_fpc <- function(
  data,
  domain = NULL,
  method = NULL,
  basis_from = NULL,
  ...
) {
  if (all(dim(data) == 0)) {
    ret <- new_vctr(
      data,
      # sentinel domain of empty prototypes, see new_tfd()
      domain = domain %||% c(NA_real_, NA_real_),
      arg = numeric(),
      score_variance = numeric(),
      class = c("tfb_fpc", "tfb", "tf")
    )
    return(ret)
  }
  if (!is.null(method) && !is.null(basis_from)) {
    cli::cli_abort(
      "Can't specify both {.arg method} {.emph and} {.arg basis_from} for {.fn new_tfb_fpc}."
    )
  }
  arg <- sort_unique(data$arg)
  # functions are identified by `data$id`: score rows follow its levels (in
  # order of first appearance for non-factor ids)
  if (!is.factor(data$id)) {
    data$id <- factor(data$id, levels = unique(data$id))
  }
  ids <- levels(data$id)
  # FPCs are functions: they can't be estimated from a single argument value
  # (single observations of *some* functions are fine, they're imputed)
  if (is.null(basis_from) && length(arg) < 2) {
    cli::cli_abort(
      c(
        "Can't estimate FPCs from evaluations at a single {.arg arg} value.",
        i = "All functions in {.arg data} are observed only at {.val {arg}}."
      ),
      class = "tf_error_fpc_too_few"
    )
  }

  # a supplied domain wider than the observed args is reset (the
  # constructors abort for a supplied domain that excludes observed args);
  # an inferred domain is the observed range.
  if (
    !is.null(domain) && (domain[1] < arg[1] || domain[2] > arg[length(arg)])
  ) {
    cli::cli_warn(c(
      x = "{.arg domain} for {.cls tfb_fpc} can't be larger than observed arg-range -- extrapolating FPCs is a bad idea.",
      i = "{.arg domain} reset to [{min(arg)}, {max(arg)}]."
    ))
  }
  domain <- range(arg)

  if (is.null(basis_from)) {
    fpc_args <- get_args(list(...), method)
    fpc_args <- c(fpc_args, list(data = data, arg = arg))
    fpc_spec <- do.call(method, fpc_args)
    fpc_spec <- check_fpc_spec(fpc_spec, arg)
    basis_matrix <- cbind(fpc_spec$mu, fpc_spec$efunctions)
    basis_label <- paste0(fpc_spec$npc, " FPCs")
    score_variance <- fpc_spec$evalues
    scoring_function <- fpc_spec$scoring_function
    scores <- as.matrix(fpc_spec$scores)
    if (nrow(scores) != length(ids)) {
      cli::cli_abort(
        c(
          "{.arg method} must return one row of {.field scores} per function.",
          x = "Got {nrow(scores)} row{?s} for {length(ids)} function{?s}.",
          i = "Score rows must be ordered like {.code levels(data$id)}."
        ),
        class = "tf_error_fpc_scores"
      )
    }
  } else {
    basis_matrix <- tf_basis(basis_from)(arg) |> as.matrix()
    basis_label <- attr(basis_from, "basis_label")
    score_variance <- attr(basis_from, "score_variance")
    scoring_function <- attr(basis_from, "scoring_function")

    # trapezoid integration weights: #TODO generally appropriate or just for wsvd?
    weights <- trapezoid_weights(arg)
    scores <- scoring_function(
      df_2_mat(data),
      basis_matrix[, -1],
      basis_matrix[, 1],
      weights
    ) #!!
  }
  # scoring_function expects data, weights, mean, efunctions -- for tf_rebase
  new_tfb_fpc_shared(
    basis_matrix = basis_matrix,
    scores = scores,
    arg = arg,
    domain = domain,
    evalues = score_variance,
    ids = ids,
    scoring_function = scoring_function,
    basis_label = basis_label
  )
}

#-------------------------------------------------------------------------------

#' Functional data in FPC-basis representation
#'
#' These functions perform a (functional) principal component analysis (FPCA) of
#' the input data and return an `tfb_fpc` `tf`-object that uses the empirical
#' eigenfunctions as basis functions for representing the data. The default
#' ("`method = fpc_wsvd`") uses a (truncated) weighted SVD for complete
#' data on a common grid and a nuclear-norm regularized (truncated) weighted SVD
#' for partially missing data on a common grid, see [fpc_wsvd()].
#' The latter is likely to break down for high PVE and/or high amounts of
#' missingness.\cr
#'
#' For the FPC basis, any factorization method that accepts a `data.frame` with
#' columns `id`, `arg`, `value` containing the functional data and returns a
#' list with eigenfunctions and FPC scores structured like the return object
#' of [fpc_wsvd()] can be used for the `method` argument, see example below.
#' The `id` column of that data frame is a factor whose levels are the
#' functions in order of first appearance in the input (their names, or their
#' positions for unnamed input); `method` must return one row of `scores` per
#' level, in the order of `levels(data$id)`.
#' Note that the mean function, with a fixed "score" of 1 for all functions,
#' is used as the first basis function for all FPC bases.
#'
#' The `domain` of a `tfb_fpc` is the range of the observed `arg` values:
#' eigenfunctions can't be extrapolated. A supplied `domain` that is wider is
#' reset to that range (with a warning), one that excludes observed `arg`
#' values is an error. Infinite values abort (class
#' `tf_error_nonfinite_values`). **Lists** are read as described in the
#' details of [tfd()].
#'
#' @export
#' @param method the function to use that computes eigenfunctions and scores.
#'   Defaults to [fpc_wsvd()], which is quick and easy but returns completely
#'   unsmoothed eigenfunctions unlikely to be suited for noisy data. See details.
#' @param ... arguments to the `method` which computes the
#'   (regularized/smoothed) FPCA - see e.g. [fpc_wsvd()].
#'   Unless set by the user, uses proportion of variance explained
#'   `pve = 0.995` to determine the truncation levels.
#' @inheritParams tfb
#' @returns an object of class `tfb_fpc`, inheriting from `tfb`.
#'   The basis used by `tfb_fpc` is a `tfd`-vector containing the estimated
#'   mean and eigenfunctions.
#' @seealso [fpc_wsvd()] for FPCA options.
#' @rdname tfb_fpc
#' @export
#' @family tfb-class
#' @family tfb_fpc-class
tfb_fpc <- function(data, ...) UseMethod("tfb_fpc")

#' @rdname tfb_fpc
#' @export
#' @inheritParams tfd.data.frame
#' @examplesIf rlang::is_installed("refund")
#' set.seed(13121)
#' x <- tf_rgp(25, nugget = .02)
#' x_pc <- tfb_fpc(x, pve = .9)
#' x_pc
#' plot(x, lwd = 3)
#' lines(x_pc, col = 2, lty = 2)
#' x_pc_full <- tfb_fpc(x, pve = .995)
#' x_pc_full
#' lines(x_pc_full, col = 3, lty = 2)
#' # partially missing data on common grid:
#' x_mis <- x |> tf_sparsify(dropout = .05)
#' x_pc_mis <- tfb_fpc(x_mis, pve = .9)
#' x_pc_mis
#' plot(x_mis, lwd = 3)
#' lines(x_pc_mis, col = 4, lty = 2)
#' # extract FPC basis --
#' # first "eigenvector" in black is (always) the mean function
#' x_pc |> tf_basis(as_tfd = TRUE) |> plot(col = 1:5)
#' \donttest{
#' # Apply FPCA for sparse, irregular data using refund::fpca.sc:
#' set.seed(99290)
#' # create small, sparse, irregular data:
#' x_irreg <- x[1:8] |>
#'   tf_jiggle() |> tf_sparsify(dropout = 0.3)
#' plot(x_irreg)
#' x_df <- x_irreg |>
#'   as.data.frame(unnest = TRUE)
#' # wrap refund::fpca_sc for use as FPCA method in tfb_fpc --
#' # 1. define scoring function (simple weighted LS fit)
#' fpca_scores <- function(data_matrix, efunctions, mean, weights) {
#'   w_mat <- matrix(weights, ncol = length(weights), nrow = nrow(data_matrix),
#'                   byrow = TRUE)
#'   w_mat[is.na(data_matrix)] <- 0
#'   data_matrix[is.na(data_matrix)] <- 0
#'   data_wc <- t((t(data_matrix) - mean) * sqrt(t(w_mat)))
#'   t(qr.coef(qr(efunctions), t(data_wc) / sqrt(weights)))
#' }
#' # 2. define wrapper for fpca_sc:
#' fpca_sc_wrapper <- function(data, arg, pve = 0.995, ...) {
#'   data_mat <- tfd(data) |> as.matrix(interpolate = TRUE)
#'   fpca <- refund::fpca.sc(
#'     Y = data_mat, argvals = attr(data_mat, "arg"), pve = pve, ...
#'   )
#'   c(fpca[c("mu", "efunctions", "scores", "npc")],
#'     scoring_function = fpca_scores)
#' }
#' x_pc <- tfb_fpc(x_df, method = fpca_sc_wrapper)
#' lines(x_pc, col = 2, lty = 2)
#' }
tfb_fpc.data.frame <- function(
  data,
  id = 1,
  arg = 2,
  value = 3,
  domain = NULL,
  method = fpc_wsvd,
  ...
) {
  raw <- canon_split_df(data, id = id, arg = arg, value = value)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    shared = raw$shared,
    ids = raw$ids,
    cls = "tfb_fpc"
  )
  tfb_fpc_from_canon(canon, method = method, ...)
}

#' @rdname tfb_fpc
#' @export
tfb_fpc.matrix <- function(
  data,
  arg = NULL,
  domain = NULL,
  method = fpc_wsvd,
  ...
) {
  raw <- canon_split_matrix(data, arg)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    shared = raw$shared,
    ids = raw$ids,
    cls = "tfb_fpc"
  )
  tfb_fpc_from_canon(canon, method = method, ...)
}

#' @rdname tfb_fpc
#' @export
tfb_fpc.list <- function(
  data,
  arg = NULL,
  domain = NULL,
  method = fpc_wsvd,
  ...
) {
  raw <- canon_split_list(data, arg, matrix_rules = TRUE)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    shared = raw$shared,
    ids = raw$ids,
    cls = "tfb_fpc"
  )
  tfb_fpc_from_canon(canon, method = method, ...)
}

#' @rdname tfb_fpc
#' @export
tfb_fpc.numeric <- function(
  data,
  arg = NULL,
  domain = NULL,
  method = fpc_wsvd,
  ...
) {
  if (!length(data)) {
    return(tfb_fpc.list(list(), arg = arg, domain = domain, ...))
  }
  data <- t(as.matrix(data))
  tfb_fpc(data = data, arg = arg, method = method, domain = domain, ...)
}

#' @rdname tfb_fpc
#' @export
tfb_fpc.tf <- function(
  data,
  arg = NULL,
  method = fpc_wsvd,
  ...,
  domain = NULL
) {
  # TODO: major computational shortcuts possible here for tfb-inputs:
  #   reduced rank, direct inner prods of basis functions etc...
  raw <- canon_split_tf(data, arg)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    cls = "tfb_fpc"
  )
  tfb_fpc_from_canon(canon, method = method, ..., na_known = is.na(data))
}

#' @export
#' @describeIn tfb_fpc convert `tfb`: default method, returning prototype when
#'   data is NULL
tfb_fpc.default <- function(
  data,
  arg = NULL,
  domain = NULL,
  method = fpc_wsvd,
  ...
) {
  if (!missing(data) && is.logical(data) && length(data) && allMissing(data)) {
    # logical NA (e.g. `tfb_fpc(NA)`): NA functions, as for tfd()
    data <- if (is.matrix(data)) {
      matrix(as.numeric(data), nrow(data), dimnames = dimnames(data))
    } else {
      as.numeric(data)
    }
    return(tfb_fpc(data, arg = arg, domain = domain, method = method, ...))
  }
  if (!missing(data)) {
    cli::cli_inform(
      "Input {.arg data} not a recognized class; returning prototype of length 0."
    )
  }

  new_tfb_fpc(data = numeric(0), method = method, domain = domain, ...)
}

# fit a tfb_fpc to the observed functions of a canonical object (see
# R/canonicalize.R) and put NA functions back in place; empty input gives a
# length-0 prototype. `na_known`: see tfb_spline_from_canon().
tfb_fpc_from_canon <- function(canon, method = fpc_wsvd, ..., na_known = NULL) {
  if (!length(canon$entries)) {
    return(new_tfb_fpc(numeric(0), domain = canon$domain))
  }
  abort_nonfinite_values(canon$entries, canon$names, "tfb_fpc")
  is_na <- canon_is_na(canon)
  warn_new_na_entries(is_na, na_known)
  if (all(is_na)) {
    abort_no_observed("tfb_fpc")
  }
  fit <- new_tfb_fpc(
    canon_long(canon),
    domain = canon$domain,
    method = method,
    ...
  )
  restore_na_entries(fit, is_na, canon$names)
}
