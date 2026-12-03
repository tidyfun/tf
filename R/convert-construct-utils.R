#-------------------------------------------------------------------------------

# replaces functionality of tf_unnest.tf
# turn a tf object into a data.frame evaluated on arg with cols id-arg-value
# `na_rows`: give NA functions without evaluation points a placeholder row
# (arg = NA, value = NA), so that tfd.data.frame() can restore them. Only for
# data frames handed to users (as.data.frame(unnest = TRUE)) and callers that
# need every position (tf_combine); other internal consumers (tfb
# constructors, tf_rebase, ...) can't handle rows with arg = NA. (NA functions
# of regular data always have rows with value = NA on the grid.)
tf_2_df <- function(tf, arg, interpolate = TRUE, na_rows = FALSE, ...) {
  assert_tf(tf)
  # tf_2_df is the univariate (id, arg, value) builder. For a tf_mv, hand off
  # to the multivariate-aware as.data.frame.tf_mv() instead of running the
  # hard-coded scalar-column path on a multi-component object.
  if (!is_tf_1d(tf)) {
    return(as.data.frame(
      tf,
      unnest = TRUE,
      arg = if (missing(arg)) NULL else arg,
      interpolate = interpolate,
      ...
    ))
  }
  if (!length(tf)) {
    return(data.frame(
      id = factor(character()),
      arg = numeric(),
      value = numeric()
    ))
  }
  if (missing(arg)) {
    arg <- tf_arg(tf)
  }
  arg <- ensure_list(arg)
  assert_arg(arg, tf)

  evals <- tf[, arg, matrix = FALSE, interpolate = interpolate]
  if (na_rows) {
    # NA functions without any arg to evaluate on (e.g. in irregular data)
    # (observed functions evaluated on an empty `arg` get no rows):
    empty <- map_int(evals, nrow) == 0 & is.na(tf)
    evals[empty] <- list(data.frame(arg = NA_real_, value = NA_real_))
  }
  # unname: curve names like "make.row.names" must not be matched to formals
  # of rbind() (#322); ids are taken from names(tf) below
  tmp <- do.call(rbind, unname(evals))
  ids <- unique_id(names(tf)) %||% seq_along(tf)
  id <- rep(ids, times = map_int(evals, nrow))
  # factor id avoids reordering of rows in tfb_fpc constructor and elsewhere..
  tmp$id <- factor(id, levels = unique(id))
  tmp[, c("id", "arg", "value")]
}

# from refund
df_2_mat <- function(data, binning = FALSE, maxbins = 1000) {
  data <- data[complete.cases(data), ]
  # a factor id fixes the row layout: one row PER LEVEL, so curves whose
  # rows were all dropped as incomplete (all-NA curves) stay row-aligned
  # (only if the id level exists: NA functions of irregular data have no rows
  # in tf_2_df() output and hence no level)
  # with the input (their row is all-NA). A non-factor id gets one row per
  # id actually present.
  if (is.factor(data$id)) {
    nobs <- nlevels(data$id)
    newid <- as.numeric(data$id)
  } else {
    assert_unambiguous_ids(data$id, call = rlang::caller_env())
    nobs <- vec_unique_count(data$id)
    newid <- as.numeric(as.factor(data$id))
  }
  bins <- sort_unique(data$arg)
  if (binning && (length(bins) > maxbins)) {
    binvalues <- seq(
      (1 - 0.001 * sign(bins[1])) * bins[1],
      (1 + 0.001 * sign(bins[length(bins)])) * bins[length(bins)],
      length.out = maxbins + 1
    )
    bins <- binvalues
    binvalues <- head(stats::filter(binvalues, c(0.5, 0.5)), -1)
  } else {
    binvalues <- bins
    bins <- c(
      (1 - 0.001 * sign(bins[1])) * bins[1],
      bins[-length(bins)],
      (1 + 0.001 * sign(bins[length(bins)])) * bins[length(bins)]
    )
    if (bins[1] == 0) {
      bins[1] <- -0.001
    }
    if (bins[length(bins)] == 0) {
      bins[length(bins)] <- 0.001
    }
  }
  newindex <- cut(data$arg, breaks = bins, include.lowest = TRUE)
  data_mat <- matrix(NA, nrow = nobs, ncol = nlevels(newindex))
  colnames(data_mat) <- binvalues
  attr(data_mat, "arg") <- binvalues
  data_mat[cbind(newid, as.numeric(newindex))] <- data$value
  data_mat
}

#-------------------------------------------------------------------------------

# Function ids become factor levels / names via as.character(). Ids that are
# distinct as values but identical as labels (numeric ids differing only by
# float noise, e.g. 1 and 1 + 1e-15, or 0.1 + 0.2 and 0.3) would either crash
# factor() ("duplicated levels") or be silently merged into one function.
# Abort instead of guessing which was meant (#322).
assert_unambiguous_ids <- function(id, call = rlang::caller_env()) {
  # labels of these are injective
  injective <- is.factor(id) ||
    is.character(id) ||
    (!is.object(id) && (is.integer(id) || is.logical(id)))
  if (injective) {
    return(invisible(id))
  }
  ids <- unique(id)
  ids <- ids[!is.na(ids)]
  labels <- as.character(ids)
  if (!anyDuplicated(labels)) {
    return(invisible(id))
  }
  clash <- labels %in% labels[duplicated(labels)]
  clashing <- unique(labels[clash])
  cli::cli_abort(
    c(
      "Function ids must be distinct as labels.",
      x = "{sum(clash)} different id values collapse to the
        {cli::qty(length(clashing))}label{?s} {.val {clashing}} when
        converted to character.",
      i = "Supply unambiguous ids, e.g. rounded values or integer codes such
        as {.code match(id, unique(id))}. Converting them with
        {.fn as.character} does not help: it merges the colliding ids."
    ),
    call = call
  )
}

#-------------------------------------------------------------------------------
# input homogenizers for tfb_spline:

df_2_df <- function(data, id = 1, arg = 2, value = 3) {
  data <- na.omit(data[, c(id, arg, value)])
  assert_data_frame(data, min.rows = 1)
  assert_numeric(data[[arg]])
  assert_numeric(data[[value]])
  colnames(data) <- c("id", "arg", "value")
  assert_unambiguous_ids(data$id, call = rlang::caller_env())
  data
}

mat_2_df <- function(x, arg) {
  assert_matrix(x)
  assert_numeric(arg)
  assert_true(length(arg) == ncol(x))

  id <- unique_id(rownames(x)) %||% seq_len(nrow(x))
  # use plain factor() rather than ordered() so id has the same class as the
  # other coercion paths (tf_2_df also uses factor()); avoids silent
  # ordered-factor surprises downstream.
  id <- factor(id, levels = unique(id))
  t_x <- t(x)
  df_2_df(data_frame0(
    # use t(x) here so that order of vector remains unchanged...
    id = id[col(t_x)],
    arg = arg[row(t_x)],
    value = as.vector(t_x)
  ))
}

#-------------------------------------------------------------------------------

tf_2_fd <- function(x, ..., nbasis = NULL, lambda = 0) {
  rlang::check_installed("fda")

  domain <- tf_domain(x)
  arg <- tf_arg(x)
  y_mat <- t(as.matrix(x))
  nbasis <- nbasis %||% min(25, round(length(arg) / 4))

  basis <- fda::create.bspline.basis(
    rangeval = domain,
    nbasis = nbasis,
    norder = 4
  )
  param <- fda::fdPar(basis, lambda = lambda)
  fda::smooth.basis(argvals = arg, y = y_mat, fdParobj = param, ...)$fd
}
