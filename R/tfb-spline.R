new_tfb_spline <- function(
  data, # data.frame with id, arg, value
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = FALSE,
  ...,
  spec_override = NULL,
  domain_checked = FALSE
) {
  if (vec_size(data) == 0) {
    ret <- new_vctr(
      data,
      # sentinel domain of empty prototypes, see new_tfd()
      domain = c(NA_real_, NA_real_),
      arg = numeric(),
      family = character(),
      class = c("tfb_spline", "tfb", "tf")
    )
    return(ret)
  }

  domain <- domain %||% range(data$arg)
  arg_u <- uniquecombs(data$arg, ordered = TRUE)

  # canonical input (tfb_spline_from_canon()) comes with a domain validated by
  # tf_canonicalize(); only direct internal callers need these checks
  if (!domain_checked) {
    assert_numeric(
      domain,
      finite = TRUE,
      any.missing = FALSE,
      sorted = TRUE,
      len = 2,
      unique = TRUE
    )
    u_args <- unlist(arg_u, use.names = FALSE)
    if (domain[1] > min(u_args) || max(u_args) > domain[2]) {
      cli::cli_abort("Evaluations must be inside the domain.")
    }
  }

  # explicit factor-conversion to avoid reordering:
  data$id <- factor(data$id, unique(as.character(data$id)))

  dots <- list(...)
  gam_args <- dots[names(dots) %in% c(formalArgs(gam), formalArgs(bam))]
  if (!has_name(gam_args, "sp")) {
    gam_args$sp <- -1
  }

  n_evaluations <- table(data$id)
  arg_list <- split(data$arg, data$id)
  # (replicated args are fit like irregular data: the regular path expects one
  # value per unique arg)
  regular <- all(duplicated(arg_list)[-1]) && !anyDuplicated(arg_list[[1]])

  if (is.null(spec_override)) {
    s_args <- dots[names(dots) %in% formalArgs(s)]
    if (!has_name(s_args, "bs")) {
      s_args$bs <- "cr"
    }
    if (s_args$bs == "ad") {
      cli::cli_warn(c(
        x = "Adaptive smooths with ({.code bs = 'ad'}) not implemented yet.",
        i = "Return value uses {.code bs = 'cr'} instead."
      ))
      s_args$bs <- "cr"
    }
    if (!has_name(s_args, "k")) {
      s_args$k <- min(25, nrow(arg_u))
    }
    s_call <- as.call(c(quote(s), quote(arg), s_args))
    s_spec <- eval(s_call)
    spec_object <- smooth.construct(
      s_spec,
      data = data_frame0(arg = arg_u$x),
      knots = NULL
    )
    spec_object$call <- s_call
  } else {
    # Reuse a pre-built mgcv spec (used by tf_rebase.tfd.tfb_spline to project
    # onto an existing basis without re-constructing it). Skips mgcv's
    # unique-args-vs-k check, which is exactly what we want when fewer
    # unique args than knots are available and the penalty handles the rest.
    spec_object <- spec_override
    spec_object$X <- PredictMat(
      spec_object,
      data = data_frame0(arg = arg_u$x)
    )
    s_args <- list(bs = spec_object$bs.dim, k = spec_object$bs.dim)
    s_call <- spec_object$call %||% as.call(c(quote(s), quote(arg), s_args))
  }

  if (is.null(gam_args$family)) {
    gam_args$family <- stats::gaussian()
  }
  if (is.character(gam_args$family)) {
    gam_args$family <- get(
      gam_args$family,
      mode = "function",
      envir = parent.frame()
    )
  }
  if (is.function(gam_args$family)) {
    gam_args$family <- gam_args$family()
  }

  ls_fit <- gam_args$family$family == "gaussian" &
    gam_args$family$link == "identity"

  underdetermined <- n_evaluations <= spec_object$bs.dim
  if (!penalized) {
    if (any(underdetermined)) {
      cli::cli_abort(
        c(
          "Can't compute spline coefficients for too sparse data: At least as many basis functions as evaluations for {sum(underdetermined)} of {vec_size(underdetermined)} entries in
        input data.",
          ">" = "Use {.code penalized = TRUE} or reduce {.arg k} for spline interpolation.",
          "i" = "Affected entries: {names(n_evaluations[underdetermined])}"
        )
      )
    }
    fit <-
      fit_unpenalized(
        data = data,
        spec_object = spec_object,
        arg_u = arg_u,
        gam_args = gam_args,
        regular = regular,
        ls_fit = ls_fit
      )
  } else {
    if (any(underdetermined)) {
      cli::cli_warn(
        c(
          "Sparse data: Spline interpolation may be unreliable/infeasible for functions with fewer evaluations than basis functions, {sum(underdetermined)} of {vec_size(underdetermined)} entries affected.",
          ">" = "Check results and consider reducing {.arg k} for spline interpolation.",
          "i" = "Affected entries: {names(n_evaluations[underdetermined])}"
        )
      )
    }
    fit <-
      fit_penalized(
        data = data,
        spec_object = spec_object,
        arg_u = arg_u,
        gam_args = gam_args,
        regular = regular,
        global = global,
        ls_fit = ls_fit
      )
    if (global && verbose) {
      cli::cli_inform(
        "Using global smoothing parameter {.code sp = {round(fit$sp[!is.na(fit$sp)][1], 3)}} estimated on subsample of curves."
      )
    }
  }
  fit <- failed_fits(fit)
  if (!regular) {
    arg_u <- data_frame0(x = arg_u$x)
    spec_object$X <- PredictMat(
      spec_object,
      data = data_frame0(arg = arg_u$x)
    )
  }
  if (isTRUE(any(fit$pve < 0.5, na.rm = TRUE))) {
    cli::cli_warn(c(
      x = "Smooth fit captures less than half of input data variability for {sum(fit$pve < .5, na.rm = TRUE)} entries.",
      i = "Consider increasing basis dimension {.arg k} (or decreasing penalization ({.arg sp}))."
    ))
    verbose <- TRUE
  }
  if (verbose) {
    pve_summary <- utils::capture.output(summary(round(100 * fit$pve, 1)))
    cli::cli_inform(c(
      "Percentage of input data variability preserved in basis representation",
      "({if (!ls_fit) 'on inverse link-scale '}per functional observation, approximate):",
      pve_summary[1],
      pve_summary[2]
    ))
  }

  basis_constructor <- smooth_spec_wrapper(spec_object)
  # sp: from fit for global/set, -1 for local smoothing/given as -1, NA for unpen
  if (isTRUE(dots$sp != -1) || global) {
    s_args$sp <- fit$sp[!is.na(fit$sp)][1] |> unname()
  } else if (penalized) {
    s_args$sp <- -1
  } else {
    s_args$sp <- NA
  }
  s_args <- s_args[sort(names(s_args))] # for uniform basis_label for compare_tf_attrib
  s_call <- as.call(c(quote(s), quote(arg), s_args))

  family <- eval(gam_args$family)
  if (family$family == "gaussian" && family$link == "identity") {
    family_label <- ""
  } else {
    family_label <- sprintf("(%s with %s-link)", family$family, family$link)
  }

  ret <- new_vctr(
    fit[["coef"]],
    domain = domain,
    basis = basis_constructor,
    basis_label = deparse1(s_call, width.cutoff = 60),
    basis_args = s_args,
    basis_matrix = spec_object$X,
    arg = arg_u$x,
    family = family,
    family_label = family_label,
    class = c("tfb_spline", "tfb", "tf")
  )
  assert_arg(tf_arg(ret), ret)
  ret
}

#-------------------------------------------------------------------------------

#' Spline-based representation of functional data
#'
#' Represent curves as a weighted sum of spline basis functions.
#'
#' The basis to be used is set up via a call to [mgcv::s()] and all the spline
#' bases discussed in [mgcv::smooth.terms()] are available, in principle.
#' Depending on the value of the `penalized`- and `global`-flags, the
#' coefficient vectors for each observation are then estimated via fitting a GAM
#' (separately for each observation, if `!global`) via [mgcv::magic()] (least
#' square error, the default) or [mgcv::gam()] (if a `family` argument was
#' supplied) or unpenalized least squares / maximum likelihood.
#'
#' After the "smoothed" representation is computed, the amount of smoothing that
#' was performed is reported in terms of the "percentage of variability
#' preserved", which is the variance (or the explained deviance, in the general
#' case if `family` was specified) of the smoothed function values divided by the variance of the original
#' values (the null deviance, in the general case). Reporting can be switched off
#' with `verbose = FALSE`.
#'
#' The `...` arguments supplies arguments to both the
#' spline basis (via [mgcv::s()]) and the estimation (via
#' [mgcv::magic()] or [mgcv::gam()]), the most important arguments are:
#'
#' - **`k`**: how many basis functions should the spline basis use, default is 25.
#' - **`bs`**: which type of spline basis should be used, the default is cubic
#' regression splines (`bs = "cr"`)
#' - **`family`** argument: use this if minimizing squared errors is not
#' a reasonable criterion for the representation accuracy (see
#' [mgcv::family.mgcv()] for what's available) and/or if function values are
#' restricted to be e.g. positive (`family = Gamma()/tw()/...`), in
#' \eqn{[0,1]}  (`family = betar()`), etc.
#' - **`sp`**: numeric value for the smoothness penalty weight, for manually
#' setting the amount of smoothing for all curves, see [mgcv::s()]. This
#' (drastically) reduces computation time. Defaults to `-1`, i.e., automatic
#' optimization of `sp` using [mgcv::magic()] (LS fits) or [mgcv::gam()] (GLM),
#' source code in `R/tfb-spline-utils.R`.
#'
#' If **`global == TRUE`**, this uses a small subset of curves (10`%` of curves,
#' at least 5, at most 100; non-random sample using every j-th curve in the
#' data) on which smoothing parameters per curve are estimated and then takes
#' the mean of the log smoothing parameter of those as `sp` for all curves. This
#' is much faster than optimizing for each curve on large data sets. For very
#' sparse or noisy curves, estimating a common smoothing parameter based on the
#' data for all curves simultaneously is likely to yield better results, this is
#' *not* what's implemented here.
#'
#' Input is canonicalized like for [tfd()] (order, names, empty input, see
#' there). Unlike [tfd()], replicated (`id`, `arg`) pairs in long data are
#' allowed and fitted as replicates. Without a supplied `domain`, the domain is
#' the range of the observed `arg` values; a supplied `domain` must contain
#' them. Infinite values abort (class `tf_error_nonfinite_values`); `NaN` is
#' a missing value.
#'
#' **Lists** (also for [tfb_fpc()]): 2-column matrices or data frames are
#' (`arg`, value) pairs, one per function. Vectors are evaluations on `arg`
#' or, without `arg`, on the grid given by their names if all observed
#' vectors have the same names (numbers or names ending in numbers, like the
#' column names of a matrix), else on index positions; without `arg`,
#' observed vectors of different lengths or with different names are an
#' error. Equally sized matrices with the same column names (functions in
#' rows) are stacked like [rbind()], on `arg` or the grid given by their
#' column names. `NULL`, `NA` and all-`NA` entries are `NA` functions and
#' don't change the grid of the other functions.
#'
#' @param penalized `TRUE` (default) estimates regularized/penalized basis
#'   coefficients via [mgcv::magic()] or [mgcv::gam.fit()], `FALSE` yields
#'   ordinary least squares / ML estimates for basis coefficients. `FALSE` is
#'   much faster but will overfit for noisy data if `k` is (too) large.
#' @param global Defaults to `FALSE`. If `TRUE` and `penalized = TRUE`, all
#'   functions share the same smoothing parameter (see details).
#' @param verbose `TRUE` (default) outputs statistics about the fit achieved by
#'   the basis and other diagnostic messages.
#' @param ...  arguments to the calls to [mgcv::s()] setting up the basis (and
#'   to [mgcv::magic()] or [mgcv::gam.fit()] if `penalized = TRUE`). Uses `k =
#'   25` cubic regression spline basis functions (`bs = "cr"`) by default, but
#'   should be set appropriately by the user. See details and examples in the
#'   vignettes.
#' @inheritParams tfb
#' @returns a `tfb`-object
#' @seealso [mgcv::smooth.terms()] for spline basis options.
#' @examples
#' arg <- seq(0, 1, length.out = 21)
#' mat <- rbind(sin(2 * pi * arg), cos(2 * pi * arg))
#' fit <- tfb_spline(mat, arg = arg, k = 8, penalized = FALSE, verbose = FALSE)
#' fit
#' @family tfb-class
#' @family tfb_spline-class
#' @export
tfb_spline <- function(data, ...) UseMethod("tfb_spline")

#' @export
#' @inheritParams tfd.data.frame
#' @describeIn tfb_spline convert data frames
tfb_spline.data.frame <- function(
  data,
  id = 1,
  arg = 2,
  value = 3,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  raw <- canon_split_df(data, id = id, arg = arg, value = value)
  # replicated (id, arg) pairs are allowed: the smoother fits all of them
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    duplicates = "allow",
    shared = raw$shared,
    ids = raw$ids,
    cls = "tfb_spline"
  )
  tfb_spline_from_canon(
    canon,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert matrices
tfb_spline.matrix <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  raw <- canon_split_matrix(data, arg, na_arg_padding = TRUE)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    cls = "tfb_spline"
  )
  tfb_spline_from_canon(
    canon,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert matrices
tfb_spline.numeric <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  if (!length(data)) {
    return(tfb_spline.list(list(), arg = arg, domain = domain, ...))
  }
  data <- t(as.matrix(data))
  tfb_spline(
    data = data,
    arg = arg,
    domain = domain,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert lists
tfb_spline.list <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  raw <- canon_split_list(data, arg, matrix_rules = TRUE)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    duplicates = "allow",
    shared = raw$shared,
    ids = raw$ids,
    cls = "tfb_spline"
  )
  tfb_spline_from_canon(
    canon,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert `fd` objects. Almost exact re-representation for
#'    objects using Fourier- or B-spline bases, other `fda`-style bases are not implemented here.
tfb_spline.fd <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = FALSE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  check_installed("fda")
  bs <- switch(
    data$basis$type,
    bspline = "bs",
    fourier = "fourier",
    {
      cli::cli_warn(c(
        "exact {.cls fd} conversion not implemented for this {.pkg fda} basis type.",
        x = "Using {.pkg mgcv} basis {.val bs}, original basis type was {.val {data$basis$type}}.",
        i = "Only {.pkg fda}-compatible B-Spline and Fourier bases are implemented in {.pkg tf}."
      ))
      "bs"
    }
  )
  xt <- list()
  if (bs == "fourier") {
    xt$period <- data$basis$params
  }
  domain <- domain %||% data$basis$rangeval
  if (is.null(arg)) {
    arg <- seq(domain[1], domain[2], length.out = 100)
    if (verbose) {
      cli::cli_inform(
        "No {.arg arg} provided, using {length(arg)} equally spaced points over domain [{domain[1]}, {domain[2]}]."
      )
    }
  }
  k <- data$basis$nbasis
  if (bs == "bs" && k < 4) {
    k <- 4
    cli::cli_warn(
      "No. of basis functions {.arg k} set to 4 (was {data$basis$nbasis})."
    )
  }
  # use (unpenalized) fit to *smoothed* data by default, not to data$y!
  smoothed <- t(fda::eval.basis(arg, data$basis) %*% data$coefs)
  raw <- canon_split_matrix(smoothed, arg)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain,
    cls = "tfb_spline"
  )
  tfb_spline_from_canon(
    canon,
    domain = domain,
    penalized = penalized,
    global = global,
    verbose = verbose,
    k = k,
    bs = bs,
    xt = xt,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert `fdSmooth` objects. Almost exact re-representation for
#'    objects using Fourier- or B-spline bases, other `fda`-style bases are not implemented here.
tfb_spline.fdSmooth <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = FALSE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  arg <- arg %||% as.numeric(data$argvals)
  tfb_spline.fd(
    data = data$fd,
    arg = arg,
    domain = domain,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...
  )
}

#' @export
#' @describeIn tfb_spline convert `tfd` (raw functional data)
tfb_spline.tfd <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  raw <- canon_split_tf(data, arg)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain %||% tf_domain(data),
    cls = "tfb_spline"
  )
  tfb_spline_from_canon(
    canon,
    penalized = penalized,
    global = global,
    verbose = verbose,
    ...,
    na_known = is.na(data)
  )
}

#' @export
#' @describeIn tfb_spline convert `tfb`: modify basis representation, smoothing.
tfb_spline.tfb <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  dots <- list(...)
  # re-use the spline spec of a tfb_spline (tfb_fpc have none)
  s_args <- modifyList(
    attr(data, "basis_args") %||% list(),
    dots[names(dots) %in% formalArgs(s)]
  )
  raw <- canon_split_tf(data, arg)
  canon <- tf_canonicalize(
    raw$arg,
    raw$data,
    domain = domain %||% tf_domain(data),
    cls = "tfb_spline"
  )
  do.call(
    tfb_spline_from_canon,
    c(
      list(canon),
      global = global,
      penalized = penalized,
      s_args,
      verbose = verbose,
      list(na_known = unname(is.na(data)))
    )
  )
}

#' @export
#' @describeIn tfb_spline convert `tfb`: default method, returning prototype
#'   when data is missing
tfb_spline.default <- function(
  data,
  arg = NULL,
  domain = NULL,
  penalized = TRUE,
  global = FALSE,
  verbose = TRUE,
  ...
) {
  if (!missing(data) && is.logical(data) && length(data) && allMissing(data)) {
    # logical NA (e.g. `tfb_spline(NA)`): NA functions, as for tfd()
    data <- if (is.matrix(data)) {
      matrix(as.numeric(data), nrow(data), dimnames = dimnames(data))
    } else {
      as.numeric(data)
    }
    return(tfb_spline(
      data,
      arg = arg,
      domain = domain,
      penalized = penalized,
      global = global,
      verbose = verbose,
      ...
    ))
  }
  cli::cli_warn(
    "Input {.arg data} not from a recognized class; returning prototype of length 0."
  )

  new_tfb_spline(
    numeric(0),
    domain = domain,
    penalized = penalized,
    global = global,
    ...
  )
}

# fit a tfb_spline to the observed functions of a canonical object (see
# R/canonicalize.R) and put NA functions back in place; empty input gives a
# length-0 prototype. Warns about NA functions created from the input, not
# about those that were NA functions of `tf` input already (`na_known`, D2).
tfb_spline_from_canon <- function(canon, domain = NULL, ..., na_known = NULL) {
  if (!length(canon$entries)) {
    return(new_tfb_spline(numeric(0)))
  }
  abort_nonfinite_values(canon$entries, canon$names, "tfb_spline")
  is_na <- canon_is_na(canon)
  warn_new_na_entries(is_na, na_known)
  if (all(is_na)) {
    return(tfb_spline_all_na(canon, domain = domain, ...))
  }
  fit <- new_tfb_spline(
    canon_long(canon),
    domain = domain %||% canon_domain(canon, "observed"),
    ...,
    domain_checked = TRUE
  )
  restore_na_entries(fit, is_na, canon$names)
}

# a vector of NA functions in a spline basis set up on the supplied grid (and
# domain): aborts if no such basis can be set up.
tfb_spline_all_na <- function(canon, domain = NULL, ...) {
  domain <- domain %||% canon$domain %||% canon$supplied_range
  grid <- canon$grid
  dots <- list(...)
  dots$verbose <- FALSE
  basis <- NULL
  if (!anyNA(domain) && length(grid) > 1) {
    basis <- tryCatch(
      suppressWarnings(suppressMessages(do.call(
        new_tfb_spline,
        c(
          list(
            # (each grid point twice, so that unpenalized fits are not
            # underdetermined: only the basis is used)
            data_frame0(
              id = factor(rep("1", 2 * length(grid))),
              arg = rep(grid, each = 2),
              value = rep(0, 2 * length(grid))
            ),
            domain = domain
          ),
          dots
        )
      ))),
      error = function(e) NULL
    )
  }
  if (is.null(basis)) {
    cli::cli_abort(
      c(
        "Can't compute a {.cls tfb_spline} representation: {.arg data} contains no observed values.",
        i = "All functions in {.arg data} are {.code NA} and no spline basis can be set up from the supplied {.arg arg} and {.arg domain}."
      ),
      class = "tf_error_no_observed_values"
    )
  }
  n <- length(canon$entries)
  restore_na_entries(basis[0], rep(TRUE, n), canon$names, ref_tfb = basis)
}
