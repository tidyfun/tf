# used for Summary group generics and stats-methods...
# op has to be a string!
summarize_tf <- function(..., op = NULL, eval = FALSE, verbose = TRUE) {
  summarize_tf_list(list(...), op = op, eval = eval, verbose = verbose)
}

# worker of summarize_tf(), taking the operands as a list `dots`: tf elements
# are the operands (whatever their names, so that e.g. `sum(x, verbose = y)`
# can't match a formal (#322)), all other elements are forwarded to `op`.
summarize_tf_list <- function(dots, op = NULL, eval = FALSE, verbose = TRUE) {
  # only univariate tf vectors flow through this scalar-evaluations summary
  # path; tf_mv inputs have their own .tf_mv group-generic in R/ops-mv.R and
  # must not be silently absorbed into the as.matrix() + apply() reduction
  # below (which assumes 2-d [curve, arg] not 3-d [curve, arg, component]).
  funs <- map_lgl(dots, is_tf_1d)
  op_args <- dots[!funs]
  funs <- dots[funs]
  op_call <- function(x) do.call(op, c(list(x), op_args))
  # unname: names of tf operands (e.g. `sum(x, recursive = y)`) must not be
  # matched to formals of c() (#322)
  funs <- do.call(c, unname(funs))
  # setting interpolate = TRUE would return more useful results for tfd_irreg
  # - not done here for transparency reasons.
  m <- suppressWarnings(as.matrix(funs))
  value <- apply(m, 2, op_call) |> unname() |> list()

  args <- c(value, arg = list(attr(m, "arg")), domain = list(tf_domain(funs)))
  if (eval) {
    ret <- do.call(tfd, c(args, list(evaluator = stored_evaluator(funs))))
    empty <- length(ret) == 0
    if (empty) {
      ret <- c(ret, NA)
    }

    if (is_irreg(funs) && !is_irreg(ret)) {
      ret <- as.tfd_irreg(ret)
    }
    if (!is_irreg(funs) && is_irreg(ret)) {
      ret <- as.tfd(ret)
    }

    na_rm <- dots$na.rm %||% FALSE
    if ((empty || is_irreg(ret) && !na_rm) && verbose) {
      if (empty) {
        warn_text <- "NA created."
      } else {
        warn_text <- "Returning irregular {.cls tfd}."
      }
      cli::cli_warn(
        message = c(
          x = warn_text,
          i = "{round(mean(is.na(unlist(value))),2)*100}% of results of argument-wise {.code {op}} were {.code NA}",
          `>` = "Set {.code na.rm = TRUE} and/or interpolate irregular inputs to a regular grid first."
        )
      )
    }
    return(unname(ret))
  }
  do.call(
    tfb,
    c(args, penalized = FALSE, verbose = FALSE, attr(funs, "basis_args"))
  ) |>
    unname()
}
#-------------------------------------------------------------------------------

#' Functions that summarize `tf` objects across argument values
#'
#' These will return a `tf` object containing the respective *functional*
#' statistic. See [tf_fwise()] for scalar summaries
#' (e.g. `tf_fmean` for means, `tf_fmax` for max. values) of each entry
#' in a `tf`-vector.
#'
#' @param x a `tf` object.
#' @param ... optional additional arguments.
#' @returns a `tf` object with the computed result.\cr
#'   **`summary.tf`** returns a `tf`-vector with the mean function, the functional
#'   median, the *pointwise* min and max of `x`, and the *pointwise* min and max
#'   of the central half of the functions in `x`, as defined by the chosen
#'   `depth` (default `"MBD"`, see [tf_depth()]).
#' @examples
#' set.seed(123)
#' x <- tf_rgp(1) * 1:5
#' mean(x)
#' median(x, depth = "pointwise")
#' sd(x)
#' var(x)
#' summary(x)
#' @name tfsummaries
#' @family tidyfun summary functions
#' @seealso [tf_fwise()]
NULL

#' @export
#' @rdname tfsummaries
mean.tf <- function(x, ...) {
  summarize_tf(x, op = "mean", eval = is_tfd(x), ...)
}

#' @param depth method used to determine the most central element in `x`, i.e.,
#'   the median. One of the functional data depths available via [tf_depth()],
#'   `"pointwise"` for a pointwise median function, or a custom depth function
#'   that takes a `tf` vector and returns a numeric vector of depth values.
#' @importFrom stats median
#' @export
#' @rdname tfsummaries
median.tf <- function(x, na.rm = FALSE, depth = "MBD", ...) {
  if (!na.rm && anyNA(x)) {
    return(tf_na_like(x))
  }
  x <- x[!is.na(x)]
  if (is.character(depth) && length(depth) == 1 && depth == "pointwise") {
    return(summarize_tf(x, na.rm = na.rm, op = "median", eval = is_tfd(x), ...))
  }
  prepared <- depth_data(x, depth, na.rm = TRUE, ...)
  med <- prepared$x[which(prepared$d == max(prepared$d, na.rm = TRUE))]
  if (length(med) > 1) {
    cli::cli_inform(c(
      x = "{length(med)} observations with maximal depth, returning their mean."
    ))
    ret <- mean(med)
  } else {
    ret <- med
  }
  unname(ret)
}

#' @inheritParams stats::sd
#' @export
#' @rdname tfsummaries
sd <- function(x, na.rm = FALSE) UseMethod("sd")

#' @importFrom stats sd
#' @export
#' @rdname tfsummaries
sd.default <- stats::sd

#' @export
#' @rdname tfsummaries
sd.tf <- function(x, na.rm = FALSE) {
  summarize_tf(x, na.rm = na.rm, op = "sd", eval = is_tfd(x))
}

#' @inheritParams stats::var
#' @export
#' @rdname tfsummaries
var <- function(x, y = NULL, na.rm = FALSE, use) UseMethod("var")

#' @importFrom stats var
#' @export
#' @rdname tfsummaries
var.default <- stats::var

#' @export
#' @rdname tfsummaries
var.tf <- function(x, y = NULL, na.rm = FALSE, use) {
  if (!is.null(y)) {
    cli::cli_abort(c(
      "{.fn var} on {.cls tf} does not support a second argument {.arg y}.",
      "i" = "{.fn tf_crosscov} and {.fn tf_crosscor} compute cross-(co)variances within pairs of functions, not across them."
    ))
  }
  summarize_tf(x, na.rm = na.rm, op = "var", eval = is_tfd(x))
}

#' @param object a `tfd` object
#' @param depth depth method used for computing the median and central region.
#'   See [tf_depth()] for available methods, or pass a custom depth function.
#'   Defaults to `"MBD"`.
#' @export
#' @rdname tfsummaries
summary.tf <- function(object, ..., depth = "MBD") {
  nms <- c("min", "lower_mid", "median", "mean", "upper_mid", "max")
  if (length(object) == 0) {
    return(setNames(c(object, rep(NA, 6)), nms))
  }
  if (all(is.na(object))) {
    return(setNames(object[rep(1, 6)], nms))
  }
  prepared <- depth_data(object, depth, na.rm = TRUE, ...)
  central <- which(prepared$d >= stats::median(prepared$d, na.rm = TRUE))

  c(
    min = min(object, na.rm = TRUE),
    lower_mid = min(prepared$x[central], na.rm = TRUE),
    median = median(object, na.rm = TRUE, depth = depth, ...),
    mean = mean(object, na.rm = TRUE),
    upper_mid = max(prepared$x[central], na.rm = TRUE),
    max = max(object, na.rm = TRUE)
  )
}

#' Tukey's Five Number Summary for `tf` vectors
#'
#' Computes a depth-based five number summary for functional data: the
#' observations with minimum, lower-hinge, median, upper-hinge, and maximum
#' depth values.
#'
#' @param x a `tf` vector (or numeric for the default method).
#' @param na.rm logical; if `TRUE`, `NA` observations are removed first.
#' @param depth depth method for ordering. See [tf_depth()]. Defaults to
#'   `"MHI"` for an up-down ordering.
#' @param ... passed to [tf_depth()].
#' @returns **`fivenum.tf`**: a named `tf` vector of length 5.\cr
#'   **`fivenum.default`**: see [stats::fivenum()].
#' @examples
#' set.seed(1)
#' f <- tf_rgp(7)
#' fivenum(f)
#' @export
#' @family tidyfun summary functions
#' @name fivenum
fivenum <- function(x, na.rm = FALSE, ...) UseMethod("fivenum")

#' @importFrom stats fivenum
#' @export
#' @rdname fivenum
fivenum.default <- function(x, na.rm = FALSE, ...) {
  stats::fivenum(x, na.rm = na.rm, ...)
}

#' @export
#' @rdname fivenum
fivenum.tf <- function(x, na.rm = FALSE, depth = "MHI", ...) {
  nms <- c("min", "lower_hinge", "median", "upper_hinge", "max")
  if (!na.rm && anyNA(x)) {
    return(tf_na_like(x))
  }
  prepared <- depth_data(x, depth, na.rm = na.rm, ...)
  if (is.null(prepared$d)) {
    ret <- setNames(c(prepared$x, rep(NA, 5)), nms)
    return(ret[seq_len(min(length(ret), 5))])
  }
  # curves without a finite depth (irregular data not complete on the common
  # grid) cannot be ranked and are left out
  finite <- is.finite(prepared$d)
  ranked <- prepared$x[finite]
  o <- order(prepared$d[finite])
  ret <- ranked[o[fivenum_positions(length(ranked))]]
  setNames(ret, nms)
}

# Order-statistic positions for a depth-based five-number summary; for small
# samples the nearest available order statistic is reused.
fivenum_positions <- function(n) {
  pmax(
    1L,
    c(1L, floor((n + 1) / 4), floor((n + 1) / 2), floor(3 * (n + 1) / 4), n)
  )
}

#-------------------------------------------------------------------------------
# Vector-valued (tf_mv) summaries.
# Pointwise entries (min / mean / max, and the min/max of the central half) are
# computed component-wise via the existing tf_mv group generics; the depth-based
# selections (median, central region, five-number order statistics) use the
# *joint* depth (`tf_depth.tf_mv`), so one index selects the same observed curve
# across all components (no chimera). See tidyfun/tf#273.

#' @export
#' @rdname tfsummaries
summary.tf_mv <- function(object, ..., depth = "MBD") {
  nms <- c("min", "lower_mid", "median", "mean", "upper_mid", "max")
  if (vec_size(object) == 0 || all(is.na(object))) {
    # vec_init, not `[NA_integer_]`: NA subscripts are a hard error for tf_mv.
    ret <- if (vec_size(object) == 0) {
      vctrs::vec_init(object, 6)
    } else {
      object[rep(1L, 6)]
    }
    names(ret) <- nms
    return(ret)
  }
  complete <- object[!is.na(object)]
  d <- tf_depth(complete, depth = depth, na.rm = FALSE, ...)
  central <- complete[which(d >= stats::median(d, na.rm = TRUE))]
  ret <- vctrs::vec_c(
    min(object, na.rm = TRUE),
    min(central, na.rm = TRUE),
    unname(complete[depth_median_index(d)]),
    mean(object, na.rm = TRUE),
    max(central, na.rm = TRUE),
    max(object, na.rm = TRUE)
  )
  names(ret) <- nms
  ret
}

#' @export
#' @rdname fivenum
fivenum.tf_mv <- function(x, na.rm = FALSE, depth = "MBD", ...) {
  nms <- c("min", "lower_hinge", "median", "upper_hinge", "max")
  if (!na.rm && any(is.na(x))) {
    ret <- tf_na_like(x)[rep(1L, 5)]
    names(ret) <- nms
    return(ret)
  }
  complete <- x[!is.na(x)]
  if (vec_size(complete) == 0) {
    # vec_init, not `[NA_integer_]`: NA subscripts are a hard error for tf_mv.
    ret <- vctrs::vec_init(complete, 5)
    names(ret) <- nms
    return(ret)
  }
  d <- tf_depth(complete, depth = depth, na.rm = FALSE, ...)
  finite <- is.finite(d)
  ranked <- complete[finite]
  o <- base::order(d[finite])
  ret <- ranked[o[fivenum_positions(vec_size(ranked))]]
  names(ret) <- nms
  ret
}

#-------------------------------------------------------------------------------
#' @rdname tfgroupgenerics
#' @export
Summary.tf <- function(...) {
  not_defined <- switch(.Generic, all = , any = TRUE, FALSE)
  if (not_defined) {
    cli::cli_abort("{(.Generic)} not defined for {.cls tf} objects.")
  }
  # min, max, range have dedicated methods that accept a depth argument
  switch(
    .Generic,
    min = return(min.tf(...)),
    max = return(max.tf(...)),
    range = return(range.tf(...))
  )
  dots <- split_verbose(list(...))
  summarize_tf_list(
    dots$operands,
    op = .Generic,
    eval = is_tfd(..1),
    verbose = dots$verbose
  )
}

# Split a non-tf element named `verbose` (a control argument of
# summarize_tf()) off the operands of a summary method; tf elements are
# operands whatever their name (#322).
split_verbose <- function(dots) {
  is_verbose <- names2(dots) == "verbose" & !map_lgl(dots, is_tf)
  list(
    operands = dots[!is_verbose],
    verbose = if (any(is_verbose)) dots[[which(is_verbose)[1]]] else TRUE
  )
}

# Single dispatcher for the four cum* Math-group operations across tfd / tfb.
# Each cum* S3 method below is a thin wrapper that forwards .Generic.
cum_tf <- function(op, ..., eval) {
  summarize_tf(..., op = op, eval = eval)
}

#' @rdname tfgroupgenerics
#' @export
cummax.tfd <- function(...) cum_tf("cummax", ..., eval = TRUE)

#' @rdname tfgroupgenerics
#' @export
cummin.tfd <- function(...) cum_tf("cummin", ..., eval = TRUE)

#' @rdname tfgroupgenerics
#' @export
cumsum.tfd <- function(...) cum_tf("cumsum", ..., eval = TRUE)

#' @rdname tfgroupgenerics
#' @export
#' @family tidyfun compute
cumprod.tfd <- function(...) cum_tf("cumprod", ..., eval = TRUE)

#' @rdname tfgroupgenerics
#' @export
cummax.tfb <- function(...) cum_tf("cummax", ..., eval = FALSE)

#' @rdname tfgroupgenerics
#' @export
cummin.tfb <- function(...) cum_tf("cummin", ..., eval = FALSE)

#' @rdname tfgroupgenerics
#' @export
cumsum.tfb <- function(...) cum_tf("cumsum", ..., eval = FALSE)

#' @rdname tfgroupgenerics
#' @export
cumprod.tfb <- function(...) cum_tf("cumprod", ..., eval = FALSE)
