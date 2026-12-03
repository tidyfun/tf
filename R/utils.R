#-------------------------------------------------------------------------------
# arg-related

find_arg <- function(data, arg) {
  if (is.null(arg)) {
    names <- dimnames(data)[[2]]
    arg <- suppressWarnings(as.numeric(names))
    if (is.null(arg) || anyNA(arg)) {
      # extract number-strings
      # will interpret separating-dashes as minus-signs, so functions may run
      # backwards.
      # regex adt'd from https://www.regular-expressions.info/floatingpoint.html
      arg_matches <- regexpr(
        pattern = "[-+]?(0|(0\\.[0-9]+)|([1-9][0-9]*\\.?[0-9]*))([eE][-+]?[0-9]+)?$", # nolint
        names
      )
      arg <- regmatches(names, arg_matches)
      arg <- suppressWarnings(as.numeric(arg))
      if (vec_unique_count(arg) != ncol(data)) arg <- NULL
    }
    if (is.null(arg) || anyNA(arg)) {
      cli::cli_inform(
        "Column names not suitable as {.arg arg} values. Using {.code 1:{ncol(data)}} instead."
      )
      arg <- numeric(0)
    }
  }
  if (length(arg) == 0) {
    arg <- seq_len(ncol(data))
  }
  assert_numeric(arg, any.missing = FALSE)
  if (length(arg) != ncol(data)) {
    cli::cli_abort("{.arg arg} must have same length as {.arg data}.")
  }
  list(arg)
}

# A length-1 NA-valued tf with the same attributes / domain / arg as `x[i]`.
# Uses the `1 * NA * <tf>` arithmetic dispatch so attributes propagate correctly
# for both tfd and tfb.
tf_na_like <- function(x, i = 1L) {
  1 * NA * x[i]
}

domains_overlap <- function(x, y) {
  dom_x <- tf_domain(x)
  dom_y <- tf_domain(y)
  (dom_x[1] %inr% dom_y || dom_x[2] %inr% dom_y) ||
    (dom_y[1] %inr% dom_x || dom_y[2] %inr% dom_x)
}

# default resolution is ~ smallest observed interval/10
# rounded down to the nearest decimal
# Tolerance for treating two arg values as the same point: tiny relative to
# the *spread* of the values (e.g. the grid or the domain), not to their
# magnitude, so that float noise (0.3 vs 0.1 + 0.2) is absorbed, but distinct
# values far from 0 (1e15 vs 1e15 + 1) are not. 0 (exact matching) if the
# values have no spread.
arg_tolerance <- function(...) {
  vals <- c(...)
  vals <- vals[is.finite(vals)]
  if (length(vals) < 2) {
    return(0)
  }
  sqrt(.Machine$double.eps) * diff(range(vals))
}

# match() for arg values up to `tol`: index of the (nearest) value in the
# sorted vector `table` within `tol` of each `x`, NA if there is none
match_arg <- function(x, table, tol = arg_tolerance(x, table)) {
  exact <- match(x, table)
  if (tol == 0 || !anyNA(exact) || !length(table)) {
    return(exact)
  }
  todo <- which(is.na(exact) & is.finite(x))
  j <- findInterval(x[todo], table)
  lower <- pmax(j, 1L)
  upper <- pmin(j + 1L, length(table))
  d_lower <- abs(x[todo] - table[lower])
  d_upper <- abs(x[todo] - table[upper])
  nearest <- ifelse(d_lower <= d_upper, lower, upper)
  close <- pmin(d_lower, d_upper) <= tol
  exact[todo[close]] <- nearest[close]
  exact
}

get_resolution <- function(arg) {
  .min_diff <- function(x) {
    suppressWarnings(ifelse(length(x) - 1, min(abs(diff(x))), NA))
  }
  min_diff <- map_dbl(
    ensure_list(arg),
    possibly(.f = .min_diff, otherwise = NA)
  ) |>
    min(na.rm = TRUE) |>
    suppressWarnings()
  if (min_diff < .Machine$double.eps * 10) {
    cli::cli_abort("(Almost) non-unique {.arg arg} values detected.")
  }
  10^(floor(log10(min_diff)) - 1)
}

# "quantize" the values in arg to the given resolution
# always rounding up/down for positive/negative `updown`
round_resolution <- function(arg, resolution, updown = 0) {
  if (updown == 0) {
    round(arg / resolution) * resolution
  } else if (updown < 0) {
    floor(arg / resolution) * resolution
  } else {
    ceiling(arg / resolution) * resolution
  }
}

# grids are "equidistant" if their distances deviate less
# than tol * resolution (by default: by less than 10%)
is_equidist <- function(f, tol = 1) {
  if (is_irreg(f)) {
    return(FALSE)
  }
  arg <- tf_arg(f)
  f_resolution <- get_resolution(arg) * tol
  equidist <- map_lgl(
    ensure_list(arg),
    function(x) {
      deviate <- diff(x) |> diff() |> abs() |> max()
      deviate < f_resolution
    }
  )
  all(equidist)
}

# get intersection of arg vectors
common_args <- function(e1, e2) {
  arg1 <- tf_arg(e1) |> ensure_list()
  arg2 <- tf_arg(e2) |> ensure_list()
  map2(arg1, arg2, \(x, y) intersect(x, y) |> sort())
}

# Pair per-curve arg vectors with per-curve value vectors as the
# `list(arg, value)` entries of a tfd_irreg; NULL (NA-function) entries are
# kept as NULL.
irreg_pairs <- function(args, values) {
  map2(args, values, \(arg, value) {
    if (is.null(value)) NULL else list(arg = arg, value = value)
  })
}

# Apply `op` to the (evaluation / coefficient) vectors in `...`, propagating
# NULL (NA-function) operands and turning all-NA results into NULL.
op_or_null <- function(op, ...) {
  args <- list(...)
  if (any(map_lgl(args, is.null))) {
    return(NULL)
  }
  result <- do.call(op, args)
  if (allMissing(result)) NULL else result
}


#-------------------------------------------------------------------------------
#  compatibility

compare_tf_attribs <- function(
  e1,
  e2,
  ignore = c("names", "id"),
  check_attrib = TRUE
) {
  # TODO: better way to check evaluator/basis functions?
  a1 <- attributes(e1)
  a2 <- attributes(e2)
  attribs <- union(names(a1), names(a2))
  if (length(ignore)) {
    attribs <- attribs[!(attribs %in% ignore)]
  }
  .compare <- function(a, b) {
    if (is.null(a) != is.null(b)) {
      return(FALSE)
    }
    suppressWarnings(
      if (is.function(a)) {
        # FIXME: this is not reliable/useful but prob. impossible to solve
        # generally: would need to know which (functional) objects in the
        # enclosure of these functions are relevant for comparison -- comparing
        # all is too strict but comparing none is rather dangerous. Right now
        # the function bodies all look the same since they share a common
        # wrapper.... Fingers crossed relevant differences get picked up by
        # differences in the label or basis attributes...
        identical(a, b, ignore.environment = TRUE)
      } else if (is.list(a)) {
        all(map2_lgl(a, ensure_list(b), .compare))
      } else {
        isTRUE(all.equal(a, b, check.attributes = check_attrib))
      }
    )
  }
  ret <- map_lgl(attribs, \(x) .compare(a1[[x]], a2[[x]])) |> setNames(attribs)
  ret
}

same_basis <- function(x, y) {
  if (!(is_tfb(x) && is_tfb(y))) {
    return(FALSE)
  }
  all.equal(
    attr(x, "basis_matrix"),
    attr(y, "basis_matrix"),
    check.attributes = FALSE
  ) |>
    isTRUE()
}

#-------------------------------------------------------------------------------
# misc

#' Find out if values are inside given bounds
#'
#' `in_range` and its infix-equivalent `%inr%` return `TRUE` for all values in
#'  the numeric vector `f` that are within the range of values in `r`.
#'
#' @param f a numeric vector.
#' @param r numeric vector used to specify a range, only the minimum and maximum
#'   of `r` are used.
#' @returns a `logical` vector of the same length as `f`.
#' @examples
#' in_range(1:10, c(3, 7))
#' 1:10 %inr% c(3, 7)
#' @family tidyfun utility functions
#' @export
in_range <- function(f, r) {
  assert_numeric(f)
  assert_numeric(r)
  r <- range(r, na.rm = TRUE)
  f >= r[1] & f <= r[2]
}

#' @rdname in_range
#' @export
`%inr%` <- function(f, r) in_range(f, r)

get_args <- function(args, f) {
  args[names(args) %in% formalArgs(f)]
}

#' Wrap a non-list object in a list
#'
#' Returns `x` unchanged if it is already a list, otherwise wraps it in
#' a one-element list. Used internally to normalize `arg` inputs that may
#' be either a single numeric vector or a list of per-curve vectors.
#'
#' @param x any input.
#' @returns `x` if it is a list, otherwise `list(x)`.
#' @examples
#' ensure_list(1:3)
#' ensure_list(list(1:3, 4:6))
#' @family tidyfun utility functions
#' @export
ensure_list <- function(x) {
  if (is.list(x)) x else list(x)
}

#' Make syntactically valid unique names
#'
#' Coerces `x` to character and returns syntactically valid, unique
#' identifiers. Empty strings are replaced with `"NA"` before
#' deduplication. If `x` already has no duplicates it is returned
#' unchanged.
#'
#' @param x any input that can be coerced to character.
#' @returns A character vector of unique, syntactically valid names of
#'   the same length as `x`.
#' @examples
#' unique_id(c("a", "a", "b"))
#' unique_id(c(1, 1, 2))
#' @family tidyfun utility functions
#' @export
unique_id <- function(x) {
  if (anyDuplicated(x) == 0) {
    return(x)
  }
  x <- sub("^$", "NA", as.character(x))
  x <- make.names(x, unique = TRUE)
  x
}

na_to_0 <- function(x) replace(x, is.na(x), 0)

# do.call(rbind/cbind, x) for a list of plain vectors/matrices whose names may
# be user-controlled (curve, component or argument names): do.call() would
# match an element named "deparse.level" to that formal of rbind()/cbind()
# (#322). Such names are swapped for a placeholder that occurs neither among
# the list names nor in any of the elements' own dimnames, and
# restored in the result's dimnames, so the result is that of
# do.call(bind, x) in all other cases (dimnames incl.).
# Only for plain vectors and matrices: not for data frames or other classes
# with their own rbind()/cbind() methods (and other formals).
bind_list <- function(x, bind = c("rbind", "cbind")) {
  bind <- match.arg(bind)
  nms <- names(x)
  clash <- nms %in% "deparse.level"
  if (!any(clash)) {
    return(do.call(bind, x))
  }
  margin <- if (bind == "rbind") 1L else 2L
  # all dimnames of all elements (also of 1-d arrays, which have no `margin`)
  taken <- c(nms, unlist(map(x, dimnames), use.names = FALSE))
  placeholder <- "deparse.level_"
  while (placeholder %in% taken) {
    placeholder <- paste0(placeholder, "_")
  }
  names(x)[clash] <- placeholder
  ret <- do.call(bind, x)
  dn <- dimnames(ret)[[margin]]
  if (!is.null(dn)) {
    dimnames(ret)[[margin]][dn %in% placeholder] <- "deparse.level"
  }
  ret
}

sort_unique <- function(x, simplify = FALSE) {
  if (simplify) {
    x <- unlist(x, use.names = FALSE)
  }
  sort(unique(x))
}

# are all elements of a list (numerically) equal to the first one?
all_equal_to_first <- function(lst) {
  length(lst) <= 1L ||
    all(map_lgl(lst[-1], \(el) isTRUE(all.equal(el, lst[[1]]))))
}

data_frame0 <- function(...) data_frame(..., .name_repair = "minimal")

is_monotonic <- function(x) {
  d <- diff(x)
  all(d >= 0) || all(d <= 0)
}

# Source: <https://github.com/mlr-org/mlr3misc/blob/main/R/format_bib.R>
# by Michel Lang (copied here Feb 2024)
format_bib <- function(..., bibentries = NULL, envir = parent.frame()) {
  if (is.null(bibentries)) {
    bibentries <- get("bibentries", envir = envir)
  }
  assert_list(bibentries, "bibentry", names = "unique")
  str <- map_chr(list(...), \(entry) tools::toRd(bibentries[[entry]]))
  paste0(str, collapse = "\n\n")
}
