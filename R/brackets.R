# Shared bracket helpers -------------------------------------------------------
# Extraction-only helpers used by both `[.tf` and `[.tf_mv`. They must not
# collapse or simplify the intentional four-mode dispatch of `[.tf`; each caller
# keeps its own matrix-`i` decomposition and result-shaping (see #263).

# Contract: normalise a bracket row-index `i` to positive integer locations
# against `x`, enforcing the package's strict bracket rules (no NA, no unknown
# names, no out-of-bounds; `missing = "error"`). A missing `i` selects every
# element. `matrix_i = TRUE` is the decomposed-matrix case (`i` is already the
# integer function-index column of a 2-column matrix): it is nameless and must
# be a plain positive integer position, so negatives/zeros/NA are rejected.
tf_bracket_i <- function(x, i, matrix_i = FALSE) {
  if (missing(i)) {
    return(seq_along(x))
  }
  if (matrix_i) {
    num_as_location(
      i,
      n = vec_size(x),
      missing = "error",
      negative = "error",
      zero = "error"
    )
  } else {
    vec_as_location(
      i,
      n = vec_size(x),
      names = names(x),
      missing = "error"
    )
  }
}

# Contract: compute the default `arg` grid `j` when the caller omits `j` but
# still asks for evaluations (i.e. `matrix` was given). `grid` is the object's
# native argument grid (`tf_arg()` for `tf`, per-curve grids for `tf_mv`).
# `matrix = TRUE` requires a single shared vector, so a per-curve (list) grid is
# collapsed to its sorted union; otherwise the per-curve grid is kept as-is.
# The tf_mv caller relies on `tf_mv_curve_grids()` ALWAYS returning a list --
# an atomic grid from that path would silently skip the union-collapse here.
tf_bracket_j <- function(grid, matrix) {
  if (isTRUE(matrix) && is.list(grid)) {
    # drop duplicated per-curve grids first: for a grid shared by all n curves
    # this collapses the union to a single sort() instead of sorting n copies
    sort_unique(vec_unique(grid), simplify = TRUE)
  } else {
    grid
  }
}

#' Accessing, evaluating, subsetting and subassigning `tf` vectors
#'
#' These functions access, subset, replace and evaluate `tf` objects.
#' For more information on creating `tf` objects and converting them to/from
#' `list`, `data.frame` or `matrix`, see [tfd()] and [tfb()]. See details.\cr
#'
#' Note that these break certain (terrible) R conventions for vector-like objects:\cr
#'
#' - no argument recycling,
#' - no indexing with `NA`,
#' - no indexing with names not present in `x`,
#' - no indexing with integers `> length(x)`
#'
#' All of the above will trigger errors.
#'
#' @param x an `tf`.
#' @param i index of the observations (`integer`ish, `character` or `logical`,
#'   usual R rules apply). Can also be a two-column `matrix` for extracting
#'   specific (function, arg-value) pairs: the first column gives the function
#'   indices, the second column gives the `arg` values at which to evaluate each
#'   function. Returns a numeric vector in that case. `j` must not be provided
#'   when `i` is a matrix.
#' @param j The `arg` used to evaluate the functions. A (list of) `numeric`
#'   vectors. *NOT* interpreted as a column number but as the argument value of
#'   the respective functional datum. If `j` is missing but `matrix` is
#'   explicitly given, `j` defaults to [tf_arg(x)][tf_arg].
#' @param interpolate should functions be evaluated (i.e., inter-/extrapolated)
#'   for values in `arg` for which no original data is available? Only relevant for
#'   the raw data class `tfd`, for which it defaults to `TRUE`. Basis-represented
#'   `tfb` are always "interpolated".
#' @param matrix should the result be returned as a `matrix` or as a list of
#'   `data.frame`s? If `TRUE`, `j` has to be a (list of a) single vector of
#'   `arg`. See return value.
#' @returns If `i` is a two-column matrix, a numeric vector of pointwise
#'   evaluations (one per row of `i`).\cr
#'   If `j` is missing (and `i` is not a matrix), a subset of the functions in
#'   `x` as given by `i`.\cr If `j` is given and `matrix == TRUE`, a numeric
#'   matrix of function evaluations in which each row represents one function
#'   and each column represents one `argval` as given in argument `j`, with an
#'   attribute `arg`=`j` and row- and column-names derived from `x[i]` and
#'   `j`.\cr If `j` is given and `matrix == FALSE`, a list of `tbl_df`s with
#'   columns `arg` = `j` and `value` = evaluations at `j` for each observation
#'   in `i`.
#'
#' @rdname tfbrackets
#' @name tfbrackets
#' @export
#' @aliases tfbrackets
#' @family tidyfun bracket-operator
#' @examples
#' x <- 1:3 * tfd(data = 0:10, arg = 0:10)
#' plot(x)
#' # this operator's 2nd argument is quite overloaded -- you can:
#' # 1. simply extract elements from the vector if no second arg is given:
#' x[1]
#' x[c(TRUE, FALSE, FALSE)]
#' x[-(2:3)]
#' # 2. use the second argument and optional additional arguments to
#' #    extract specific function evaluations in a number of formats:
#' x[1:2, c(4.5, 9)] # returns a matrix of function evaluations
#' x[1:2, c(4.5, 9), interpolate = FALSE] # NA for arg-values not in the original data
#' x[-3, seq(1, 9, by = 2), matrix = FALSE] # list of data.frames for each function
#' # 3. use a 2-column matrix to extract specific (function, arg) pairs:
#' x[cbind(1:3, c(0, 5, 10))] # one value per function
#' # 4. use matrix= with a missing j to evaluate on the default arg grid:
#' x[1:2, , matrix = FALSE] # same as x[1:2, tf_arg(x), matrix = FALSE]
#' # in order to evaluate a set of observed functions on a new grid and
#' # save them as a functional data vector again, use `tfd` or `tfb` instead:
#' tfd(x, arg = seq(0, 10, by = 0.01))
`[.tf` <- function(x, i, j, interpolate = TRUE, matrix = TRUE) {
  if (!interpolate && is_tfb(x)) {
    interpolate <- TRUE
    cli::cli_inform(
      "{.arg interpolate} ignored for data in basis representation."
    )
  }
  # decompose matrix i into separate i (row indices) and j (arg values)
  matrix_i <- FALSE
  if (!missing(i) && is.matrix(i)) {
    if (ncol(i) != 2) {
      cli::cli_abort("Matrix {.arg i} must have exactly 2 columns.")
    }
    if (!missing(j)) {
      cli::cli_abort(
        "{.arg j} cannot be provided when {.arg i} is a matrix index."
      )
    }
    j <- as.list(as.numeric(i[, 2]))
    i <- i[, 1]
    matrix_i <- TRUE
    matrix <- FALSE
  }
  # handle i
  i <- tf_bracket_i(x, i, matrix_i)
  x <- vec_slice(x, i)
  if (missing(j)) {
    if (missing(matrix)) {
      return(x)
    }
    j <- tf_bracket_j(tf_arg(x), matrix)
  }

  # handle j
  if (matrix && is.list(j)) {
    cli::cli_abort(
      "Need a single vector-valued {.arg j} if {.code matrix = TRUE}."
    )
  }
  j <- ensure_list(j)
  if (!(length(j) %in% c(1, length(i)))) {
    cli::cli_abort(
      "Unsuitable {.arg j} -- must be a single vector or a list of length {length(i)}."
    )
  }
  evals <- tf_evaluate(x, arg = j)
  if (!interpolate && vec_size(x) > 0) {
    new_j <- map2(j, ensure_list(tf_arg(x)), \(x, y) !(x %in% y))
    if (any(unlist(new_j, use.names = FALSE))) {
      cli::cli_warn(c(
        i = "{.code interpolate = FALSE} and no values present for some {.arg j}",
        x = "{.code NA}s created."
      ))
    }
    evals <- map2(evals, new_j, \(x, y) ifelse(y, NA, x))
  }

  if (matrix_i) {
    return(as.numeric(unlist(evals)))
  }

  if (matrix) {
    j <- unlist(j, use.names = FALSE)
    ret <- do.call(rbind, unname(evals)) %||%
      matrix(numeric(0), nrow = 0, ncol = length(j))
    colnames(ret) <- j
    rownames(ret) <- names(x)
    return(structure(ret, arg = j))
  }

  map2(
    j,
    evals,
    \(x, y) data_frame0(arg = x, value = y)
  ) |>
    setNames(names(x))
}

#' @param value `tf` object for subassignment. This is typed more strictly
#'   than concatenation:  subassignment only happens if the common type of
#'   `value` and `x` is the same as the type of `x`,
#'   so subassignment never changes the type of `x` but may do a
#'   potentially lossy cast of `value` to the type of `x` (with a warning).
#' @rdname tfbrackets
#' @family tidyfun bracket-operator
#' @export
`[<-.tf` <- function(x, i, value) {
  if (missing(i)) {
    i <- seq_along(x)
  }
  cast_to <- vec_ptype2(value, x) |> suppressWarnings()
  # never change type of x in subassignment
  if (!identical(vec_ptype(x), cast_to)) {
    stop_incompatible_type(x = x, y = value, x_arg = "", y_arg = "")
  }
  needs_cast <- !identical(
    vec_ptype(value),
    cast_to,
    ignore.environment = FALSE
  )
  if (needs_cast) {
    value <- vec_cast(value, vec_ptype2(value, x)) |> allow_lossy_cast()
  }
  vec_slice(x, i) <- value
  x
}
