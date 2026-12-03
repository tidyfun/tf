warn_na_entries_created <- function(na_indices) {
  n_entries <- length(na_indices)
  entry_label <- if (n_entries == 1) "entry" else "entries"
  function_label <- if (n_entries == 1) "function" else "functions"
  index_label <- if (n_entries == 1) "index" else "indices"
  shown_indices <- head(na_indices, 10)
  shown_string <- paste(shown_indices, collapse = ", ")
  if (n_entries > 10) {
    shown_string <- paste0(shown_string, ", ...")
  }
  cli::cli_warn(
    c(
      "{n_entries} {.code NA} {entry_label} (empty {function_label}) created.",
      i = "Affected {index_label}: {shown_string}"
    ),
    class = "tf_na_entries_created"
  )
}

assert_domain <- function(domain, .var.name = "domain") {
  assert_numeric(
    domain,
    finite = TRUE,
    any.missing = FALSE,
    sorted = TRUE,
    len = 2,
    unique = TRUE,
    .var.name = .var.name
  )
}

new_tfd <- function(
  arg = NULL,
  datalist = NULL,
  regular = TRUE,
  domain = NULL,
  evaluator
) {
  # evaluator argument parsing needs to deal with indirection/lazy evals:
  # 1) evaluator given as bare/quoted function name:
  evaluator_f <- try(
    get(evaluator, mode = "function", envir = parent.frame()),
    silent = TRUE
  )
  if (!inherits(evaluator_f, "try-error")) {
    # turn bare into quoted name if necessary
    if (!is.character(evaluator)) evaluator <- deparse(evaluator)
  } else {
    # 2) given as string (x <- "tf_approx_bla") that's name of a function
    evaluator <- get(evaluator, parent.frame())
    evaluator_f <- get(evaluator, mode = "function", envir = parent.frame())
  }

  # arg values may be NA/infinite (they are dropped below), but must be numeric
  if (!is.null(arg) && !all(map_lgl(ensure_list(arg), is.numeric))) {
    cli::cli_abort("{.arg arg} must be numeric.")
  }
  # the sentinel domain `c(NA_real_, NA_real_)` of prototypes and vectors of
  # NA functions means "unknown": allowed only for input without observed
  # values (checked below)
  unknown_domain <- (is.numeric(domain) || is.logical(domain)) &&
    length(domain) == 2 &&
    all(is.na(domain))
  if (unknown_domain) {
    domain <- NULL
  }
  if (!is.null(domain)) {
    assert_domain(domain)
  }
  # range of the supplied finite args, if they define a domain:
  arg_domain <- function(arg) {
    arg <- unlist(arg, use.names = FALSE)
    arg <- arg[is.finite(arg)]
    if (length(unique(arg)) > 1) range(arg) else c(NA_real_, NA_real_)
  }

  # Truly empty input -> length-0 prototype. The sentinel domain
  # `c(NA_real_, NA_real_)` matches the S4 prototype in R/tf-s4.R and avoids
  # the `unique = TRUE` violation that `numeric(2)` (= c(0, 0)) would cause
  # if a downstream caller ran `assert_arg` against it. "Truly empty" means
  # either size 0 or every entry is a length-0 *numeric* vector (no NULLs --
  # NULL is the in-vector representation of an NA function and must survive).
  truly_empty <- vec_size(datalist) == 0 ||
    (!any(map_lgl(datalist, is.null)) && all(lengths(datalist) == 0L))
  if (truly_empty) {
    # the supplied grid, normalized as for non-empty input: sorted, unique,
    # finite and inside the domain (also for empty (arg, value)-pairs, which
    # supply one grid each)
    grid <- unlist(arg, use.names = FALSE) %||% numeric()
    grid <- sort(unique(grid[is.finite(grid)]))
    domain <- domain %||% arg_domain(grid)
    if (!anyNA(domain)) {
      grid <- grid[grid >= domain[1] & grid <= domain[2]]
    }
    subclass <- if (regular) "tfd_reg" else "tfd_irreg"
    datalist <- list()
    ret <- new_vctr(
      datalist,
      arg = if (regular) list(grid) else numeric(0),
      domain = domain,
      evaluator = evaluator_f,
      evaluator_name = evaluator,
      class = c(subclass, "tfd", "tf")
    )
    return(ret)
  }

  # How missing values are handled -- the same for all constructors:
  # * NA evaluations are not stored: they are dropped together with their
  #   `arg`. Entries without any observed value become NA functions (`NULL`).
  # * The result is regular if the caller allows it (`regular = TRUE`) and all
  #   non-NA functions are observed on the same (sorted) grid.
  # * The default domain is the range of all supplied (finite) `arg` values,
  #   including those of missing evaluations and of NA functions. Only the
  #   `arg`s of observed values must lie inside the domain.
  assert_string(evaluator)
  assert_function(evaluator_f, args = c("x", "arg", "evaluations"), nargs = 3)
  if (!is.null(names(datalist))) {
    # ensure "unique" names
    names(datalist) <- vec_as_names(names(datalist), repair = "unique")
  }
  n <- vec_size(datalist)
  if (is.null(arg)) {
    arg <- list(seq_len(max(lengths(datalist), 1L)))
  }
  arg_list <- ensure_list(arg)
  shared <- length(arg_list) == 1
  if (!shared && length(arg_list) != n) {
    cli::cli_abort(
      "Length of {.arg arg} list ({length(arg_list)}) must be 1 or match length of {.arg data} ({n})."
    )
  }
  # every entry with observed values must have one value per `arg`:
  all_missing <- map_lgl(datalist, \(x) is.null(x) || allMissing(x))
  arg_lens <- if (shared) rep(length(arg_list[[1]]), n) else lengths(arg_list)
  bad <- !all_missing & lengths(datalist) != arg_lens
  if (any(bad)) {
    cli::cli_abort(c(
      "Lengths of {.arg arg} do not match lengths of {.arg data} entries.",
      i = "Mismatched entries at indices: {.val {which(bad)}}.",
      i = "Data lengths there: {.val {lengths(datalist)[bad]}}."
    ))
  }

  supplied_args <- if (shared) {
    arg_list[[1]]
  } else {
    unlist(arg_list, use.names = FALSE)
  }
  supplied_args <- supplied_args[is.finite(supplied_args)]

  if (all(all_missing)) {
    # All-NA input with size > 0: a length-n vector of NA functions rather
    # than silently collapsing to length 0, on the supplied grid.
    domain <- domain %||% arg_domain(supplied_args)
    grid <- sort(unique(supplied_args))
    if (!anyNA(domain)) {
      grid <- grid[grid >= domain[1] & grid <= domain[2]]
    }
    null_data <- vector("list", n)
    names(null_data) <- names(datalist)
    warn_na_entries_created(seq_len(n))
    return(new_vctr(
      null_data,
      arg = if (regular) list(grid) else numeric(0),
      domain = domain,
      evaluator = evaluator_f,
      evaluator_name = evaluator,
      class = c(if (regular) "tfd_reg" else "tfd_irreg", "tfd", "tf")
    ))
  }

  # sort by arg and drop missing evaluations; for a shared arg, sort only once
  if (shared) {
    arg_o <- order(arg_list[[1]])
    arg_sorted <- unname(arg_list[[1]][arg_o])
  }
  entries <- map2(datalist, seq_len(n), \(x, i) {
    if (all_missing[i]) {
      return(NULL)
    }
    if (shared) {
      a <- arg_sorted
      x <- x[arg_o]
    } else {
      o <- order(arg_list[[i]])
      a <- unname(arg_list[[i]][o])
      x <- x[o]
    }
    x <- unname(x)
    if (anyNA(x)) {
      observed <- !is.na(x)
      a <- a[observed]
      x <- x[observed]
    }
    list(arg = a, value = x)
  })

  observed_args <- map(entries[!all_missing], "arg")
  # observed args are sorted: their range comes from the first & last ones
  arg_range <- c(
    min(map_dbl(observed_args, \(a) a[1])),
    max(map_dbl(observed_args, \(a) a[length(a)]))
  )
  if (anyNA(arg_range) || any(!is.finite(arg_range))) {
    cli::cli_abort(
      "{.arg arg} values of observed evaluations must be finite and not missing."
    )
  }
  if (unknown_domain) {
    cli::cli_abort(c(
      "{.arg domain} can't be unknown ({.code NA}) for observed data.",
      i = "Supply a finite {.arg domain} or leave it {.code NULL}."
    ))
  }
  if (is.null(domain)) {
    if (length(unique(supplied_args)) < 2) {
      cli::cli_abort(c(
        "Can't infer the {.arg domain} from a single {.arg arg} value.",
        i = "Supply {.arg domain}."
      ))
    }
    domain <- range(supplied_args)
  }
  if (domain[1] > arg_range[1] || arg_range[2] > domain[2]) {
    cli::cli_abort("Evaluations must be inside the domain.")
  }

  if (any(all_missing)) {
    warn_na_entries_created(which(all_missing))
  }
  first_arg <- observed_args[[1]]
  # compare grids by value, not storage mode (integer vs double):
  regular <- regular &&
    all(map_lgl(observed_args, \(a) {
      length(a) == length(first_arg) && all(a == first_arg)
    }))
  if (regular) {
    datalist <- map(entries, "value")
    arg <- list(first_arg)
    class <- "tfd_reg"
  } else {
    datalist <- entries
    arg <- numeric(0)
    class <- "tfd_irreg"
  }

  ret <- new_vctr(
    datalist,
    arg = arg,
    domain = domain,
    evaluator = evaluator_f,
    evaluator_name = evaluator,
    class = c(class, "tfd", "tf")
  )
  assert_arg(tf_arg(ret), ret)
  ret
}

#------------------------------------------------------------------------------

#' Constructors for vectors of "raw" functional data
#'
#' Various constructor methods for `tfd`-objects.\cr
#' `tfd` objects contain vectors of function evaluations at observed `arg`-values,
#' either all at the same `arg`-values (`tfd_reg`) or at different `arg`-values (`tfd_irreg`).
#' `NA`-functions are represented by `NULL`-entries in that list.
#'
#' @details
#' `tfd`-objects are list-`vctrs` of numeric vectors containing function
#' evaluations.
#'
#' **Missing values**: `NA` evaluations are not stored, they are dropped
#' together with their `arg` values. Functions without any observed value
#' become `NA` functions. For data frames, matrices, vectors and lists, the
#' result is regular (`tfd_reg`) if all non-`NA` functions are observed on the
#' same grid (`tfd.tf` with a list of `arg` vectors gives irregular data). So an `arg`
#' where *all* functions are `NA` drops out of the grid and evaluating the
#' functions there interpolates, as everywhere between grid points. The
#' default `domain` is the range of all supplied `arg` values, including those
#' of missing evaluations.
#'
#' **`evaluator`**: must be the (quoted or bare) name of a
#' function with signature `function(x, arg, evaluations)` that returns
#' the functions' (approximated/interpolated) values at locations `x` based on
#' the function `evaluations` available at locations `arg`.\cr
#' Available `evaluator`-functions:
#' - `tf_approx_linear` for linear interpolation without extrapolation (i.e.,
#' [zoo::na.approx()] with `na.rm = FALSE`)  -- this is the default,
#' - `tf_approx_spline` for cubic spline interpolation, (i.e., [zoo::na.spline()]
#' with `na.rm = FALSE`),
#' - `tf_approx_fill_extend` for linear interpolation and constant extrapolation
#' (i.e., [zoo::na.fill()] with `fill = "extend"`)
#' - `tf_approx_locf` for "last observation carried forward" (i.e.,
#' [zoo::na.locf()] with `na.rm = FALSE`)
#' - `tf_approx_nocb` for "next observation carried backward" (i.e.,
#' [zoo::na.locf()] with `na.rm = FALSE, fromLast = TRUE`).
#' See `tf:::zoo_wrapper` and `tf:::tf_approx_linear`, which is simply
#' `zoo_wrapper(zoo::na.approx, na.rm = FALSE)`, for examples of
#' implementations of this.
#'
#'
#' @param data a `matrix`, `data.frame` or `list` of suitable shape, or another
#'   `tf`-object. when this argument is `NULL` (i.e. when calling `tfd()`) this
#'   returns a prototype of class `tfd`.
#' @param ... not used in `tfd`, except for `tfd.tf` -- specify `arg` and
#'   `interpolate = TRUE` to turn an irregular `tfd` into a regular one, see
#'   examples.
#' @returns a `tfd`-object (or a `data.frame`/`matrix` for the conversion
#'   functions, obviously).
#' @family tfd-class
#' @export
tfd <- function(data, ...) UseMethod("tfd")

#' @export
#' @rdname tfd
#' @description `tfd.matrix` accepts a numeric matrix with one function per
#'   *row* (!). If `arg` is not provided, it tries to guess `arg` from the
#'   column names and falls back on `1:ncol(data)` if that fails.
#' @param arg For the `list`- and `matrix`-methods:
#'   `numeric`, or list of `numeric`s. The evaluation grid.
#'   For the `data.frame`-method: the
#'   name/number of the column defining the evaluation grid.
#'   The `matrix` method
#'   will try to guess suitable `arg`-values from the column names of `data` if
#'   `arg` is not supplied. Other methods fall back on integer sequences
#'   (`1:<length of data>`) as the default if not provided.
#' @param domain range of the `arg`.
#' @param evaluator a function accepting arguments `x, arg, evaluations`. See
#'   details for [tfd()].
tfd.matrix <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  assert_numeric(data)
  evaluator <- as_name(enexpr(evaluator))
  arg <- find_arg(data, arg) # either arg or numeric colnames or 1:ncol
  id <- unique_id(rownames(data) %||% seq_len(nrow(data)))
  # make factor conversion explicit to avoid reordering
  datalist <- split(data, factor(id, unique(as.character(id))))
  names(datalist) <- rownames(data)
  # regular iff all non-NA rows are observed on the same grid (see new_tfd())
  new_tfd(arg, datalist, regular = TRUE, domain, evaluator)
}

#' @rdname tfd
#' @export
tfd.numeric <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- as_name(enexpr(evaluator))
  data <- t(as.matrix(data))
  # dispatch to matrix method
  args <- list(data, arg = arg, domain = domain, evaluator = evaluator)
  do.call(tfd, args)
}

# Abort informatively if long data (columns id, arg, value -- in that order)
# has more than one row for the same (id, arg) pair (#311).
check_duplicated_id_arg <- function(
  data,
  max_ids = 5,
  max_args = 5,
  call = caller_env()
) {
  key <- new_data_frame(list(id = data[[1]], arg = data[[2]]))
  if (!vec_duplicate_any(key)) {
    return(invisible(NULL))
  }
  data <- new_data_frame(list(
    id = data[[1]],
    arg = data[[2]],
    value = data[[3]]
  ))
  dups <- data[vec_duplicate_detect(key), , drop = FALSE]
  # (id, arg) pairs with more than one distinct value are conflicting,
  # the rest are exact duplicate rows:
  distinct_rows <- vec_unique(dups)
  conflicting_keys <- vec_unique(
    distinct_rows[
      vec_duplicate_detect(distinct_rows[c("id", "arg")]),
      c("id", "arg")
    ]
  )
  dup_keys <- vec_unique(dups[c("id", "arg")])
  key_conflicts <- vec_in(dup_keys, conflicting_keys)
  bad_ids <- vec_unique(dup_keys$id)
  n_bad <- length(bad_ids)
  shown <- bad_ids[seq_len(min(n_bad, max_ids))]
  shown_ids <- if (is.factor(shown)) as.character(shown) else shown
  # classify each duplicated (id, arg) pair separately, so mixed ids show
  # which args need aggregation and which only need deduplication:
  args_of <- function(i, conflict) {
    this <- vec_in(dup_keys$id, shown[i]) & key_conflicts == conflict
    cli::cli_vec(sort(dup_keys$arg[this]), list("vec-trunc" = max_args))
  }
  diff_args <- map(seq_along(shown), args_of, conflict = TRUE)
  same_args <- map(seq_along(shown), args_of, conflict = FALSE)
  id_bullets <- map_chr(seq_along(shown), \(i) {
    diff_txt <- sprintf("{.arg arg} {.val {diff_args[[%d]]}}", i)
    same_txt <- sprintf("{.arg arg} {.val {same_args[[%d]]}}", i)
    n_diff <- length(diff_args[[i]])
    n_same <- length(same_args[[i]])
    what <- if (n_diff > 0 && n_same > 0) {
      paste(
        diff_txt,
        "more than once with different values, and",
        same_txt,
        "in identical rows."
      )
    } else if (n_diff > 0) {
      paste(diff_txt, "more than once (with different values).")
    } else {
      paste(same_txt, "more than once (in identical rows).")
    }
    sprintf("id {.val {shown_ids[%d]}} has %s", i, what)
  })
  names(id_bullets) <- rep("x", length(id_bullets))
  n_other <- n_bad - length(shown)
  any_exact <- vec_size(dup_keys) > vec_size(conflicting_keys)
  any_conflict <- vec_size(conflicting_keys) > 0
  cli::cli_abort(
    c(
      "Can't create a {.cls tfd} from {.arg data}: duplicated (id, arg) pairs.",
      id_bullets,
      x = if (n_other > 0) "... and {n_other} other id{?s}.",
      i = if (any_exact) {
        paste(
          "Common cause: long data with repeated (\"padded\") rows, e.g. a",
          "variable observed on a coarser grid than the others."
        )
      },
      i = if (any_exact) {
        paste(
          "Keep only distinct (id, arg, value) rows, e.g. with {.fn unique} or",
          "{.fn dplyr::distinct} on these three columns."
        )
      },
      i = if (any_conflict) {
        paste(
          "Rows with different values at the same (id, arg) must be",
          "aggregated first (e.g. averaged), or indicate an error in the data."
        )
      }
    ),
    call = call
  )
}

#' @description `tfd.data.frame` uses the first 3 columns of `data` for
#'   `id` (function ID), `arg` (argument value) and `value` (function value)
#'   by default.
#' @export
#' @rdname tfd
#' @param id The name or number of the column defining which data belong to
#'   which function.
#' @param value The name or number of the column containing the function
#'   evaluations.
tfd.data.frame <- function(
  data,
  id = 1,
  arg = 2,
  value = 3,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  assert_numeric(data[[arg]])
  assert_numeric(data[[value]])

  evaluator <- as_name(enexpr(evaluator))
  # rows without id can't be assigned to a function. Keep all other rows, also
  # those with NA values or NA args, so that ids without any observed value
  # become NA functions instead of being dropped (e.g. the placeholder rows
  # from `as.data.frame(<tfd_irreg>, unnest = TRUE)` for NA functions):
  data <- data[!is.na(data[[id]]), c(id, arg, value), drop = FALSE]
  # values at NA args can't be placed, treat them as missing:
  data[[3]][is.na(data[[2]])] <- NA
  # all-NA columns may be logical:
  if (is.logical(data[[2]])) {
    data[[2]] <- as.numeric(data[[2]])
  }
  # ids become factor levels below, so they must be distinct as labels (#322)
  assert_unambiguous_ids(data[[1]])
  # (id, arg) pairs of observed values must be unique (#311); rows with NA
  # values are dropped in new_tfd(), so they may duplicate an (id, arg)
  check_duplicated_id_arg(data[!is.na(data[[3]]), , drop = FALSE])

  # make factor conversion explicit to avoid reordering
  id <- factor(data[[1]], levels = as.factor(unique(data[[1]])))
  datalist <- split(data[[3]], id)
  arg <- split(data[[2]], id)

  new_tfd(arg, datalist, regular = TRUE, domain, evaluator)
}

# TODO this will break for multivariate data!
#' @description `tfd.list` accepts a list of vectors of identical lengths
#' containing evaluations or a list of 2-column matrices/data.frames with
#' `arg` in the first and evaluations in the second column
#' @export
#' @rdname tfd
tfd.list <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- as_name(enexpr(evaluator))
  # an empty list carries no data: route to the length-0 prototype via the
  # matrix path (on the supplied grid, if any) so that `tfd(list())` and
  # `tfd(numeric(0))` agree (#296)
  if (!length(data)) {
    if (is.list(arg)) {
      arg <- if (length(arg)) arg[[1]] else NULL
    }
    empty <- matrix(numeric(0), nrow = 0, ncol = length(arg))
    args <- list(empty, arg = arg, domain = domain, evaluator = evaluator)
    return(do.call(tfd, args))
  }
  # NA functions: NULL or all-NA (possibly logical, e.g. c(NA, NA)) vectors
  na_entries <- map_lgl(
    data,
    \(x) {
      is.null(x) ||
        ((is.numeric(x) || is.logical(x)) && !is.array(x) && allMissing(x))
    }
  )
  vectors <- na_entries | map_lgl(data, \(x) is.numeric(x) && !is.array(x))
  if (all(vectors)) {
    if (is.null(arg)) {
      lens <- unique(lengths(data[!na_entries]))
      if (!length(lens)) {
        lens <- max(lengths(data))
      }
      if (length(lens) > 1) {
        cli::cli_abort(c(
          "{.arg arg} cannot be NULL for vectors of different lengths.",
          i = "Supply {.arg arg} as a list of grids."
        ))
      }
      arg <- list(seq_len(lens))
      if (lens > 0) {
        cli::cli_warn("No {.arg arg} values supplied, using index positions.")
      }
    }
  } else {
    two_col <- map_lgl(data[!na_entries], \(x) {
      d <- dim(x)
      length(d) == 2 && d[2] == 2
    })
    if (!all(two_col)) {
      cli::cli_abort("{.arg data} cannot be formatted into dimension 2.")
    }
    pairs <- !na_entries
    arg <- map(data, \(x) numeric(0))
    arg[pairs] <- map(data[pairs], \(x) unlist(x[, 1], use.names = FALSE))
    values <- vector("list", length(data))
    values[pairs] <- map(data[pairs], \(x) unlist(x[, 2], use.names = FALSE))
    # (arg, value)-pairs without any observed value (e.g. a logical NA value
    # column) are NA functions:
    na_values <- map_lgl(
      values,
      \(x) {
        is.null(x) ||
          ((is.numeric(x) || is.logical(x)) && length(x) && allMissing(x))
      }
    )
    if (
      !all(map_lgl(arg, is.numeric)) ||
        !all(map_lgl(values[!na_values], is.numeric))
    ) {
      cli::cli_abort("{.arg data} must be numeric.")
    }
    values[na_values] <- list(NULL)
    names(values) <- names(data)
    data <- values
  }
  # regular iff all non-NA entries are observed on the same grid (new_tfd())
  new_tfd(arg, data, regular = TRUE, domain = domain, evaluator = evaluator)
}

#' @export
#' @examples
#' # turn irregular to regular tfd by evaluating on a common grid:
#'
#' f <- c(
#'   tf_rgp(1, arg = seq(0, 1, length.out = 11)),
#'   tf_rgp(1, arg = seq(0, 1, length.out = 21))
#' )
#' tfd(f, arg = seq(0, 1, length.out = 21))
#'
#' set.seed(1213)
#' f <- tf_rgp(3, arg = seq(0, 1, length.out = 51)) |> tf_sparsify(0.9)
#' # does not yield regular data because linear extrapolation yields NAs
#' #   outside observed range:
#' tfd(f, arg = seq(0, 1, length.out = 101))
#' # this "works" (but may not yield sensible values..!!) for
#' #   e.g. constant extrapolation:
#' tfd(f, evaluator = tf_approx_fill_extend, arg = seq(0, 1, length.out = 101))
#' plot(f, col = 2)
#' tfd(f,
#'   arg = seq(0, 1, length.out = 151), evaluator = tf_approx_fill_extend
#' ) |> lines()
#' @rdname tfd
tfd.tf <- function(data, arg = NULL, domain = NULL, evaluator = NULL, ...) {
  evaluator_name <- enexpr(evaluator)
  evaluator <- if (is_tfd(data) && is.null(evaluator)) {
    attr(data, "evaluator_name")
  } else if (is.null(evaluator)) {
    "tf_approx_linear"
  } else {
    as_name(evaluator_name)
  }
  re_eval <- !is.null(arg)
  sentinel <- (is.numeric(domain) || is.logical(domain)) &&
    length(domain) == 2 &&
    all(is.na(domain))
  if (!is.null(domain) && !sentinel) {
    # (the unknown-domain sentinel is checked in new_tfd(): only valid for
    # input without observed values, where it means "infer from the grid")
    assert_domain(domain)
  } else if (is.null(domain) && !re_eval && !anyNA(tf_domain(data))) {
    # keep the domain of the input; with new `arg`, new_tfd() infers it from
    # them; an unknown domain (vectors of NA functions) is inferred, too
    domain <- tf_domain(data)
  }
  if (re_eval && is_tfd(data) && any(map_lgl(tf_evaluations(data), anyNA))) {
    # objects from older versions may store NA evaluations: drop them first,
    # so they are neither interpolated nor mistaken for NA functions
    data <- do.call(tfd, list(data, evaluator = evaluator))
  }
  na_mask <- is.na(data)
  arg <- ensure_list(arg %||% tf_arg(data))

  if (any(na_mask) && re_eval) {
    # process only non-NA entries, keep NULLs for NA entries
    evaluator_f <- get(evaluator, mode = "function", envir = parent.frame())
    if (all(na_mask)) {
      evaluations <- vector("list", length(data))
      evaluations[] <- list(NULL)
    } else {
      # subset arg for per-function arg lists (length > 1) to match non-NA data
      arg_for_eval <- if (length(arg) > 1) arg[!na_mask] else arg
      non_na_evals <- tf_evaluate(
        data[!na_mask],
        arg = arg_for_eval,
        evaluator = evaluator_f
      )
      evaluations <- vector("list", length(data))
      evaluations[!na_mask] <- non_na_evals
      evaluations[na_mask] <- list(NULL)
    }
  } else if (re_eval) {
    evaluator_f <- get(evaluator, mode = "function", envir = parent.frame())
    evaluations <- tf_evaluate(data, arg = arg, evaluator = evaluator_f)
  } else {
    evaluations <- tf_evaluations(data)
  }
  # handle NAs within non-NULL evaluations (e.g. from interpolation outside domain)
  non_null <- !map_lgl(evaluations, is.null)
  nas <- map(evaluations[non_null], \(x) which(is.na(x)))
  if (re_eval && any(lengths(nas))) {
    n <- length(evaluations)
    was_shared <- length(arg) == 1

    # normalize arg to per-function (length n) for uniform processing
    if (was_shared) {
      full_arg <- vector("list", n)
      full_arg[non_null] <- list(arg[[1]])
      full_arg[!non_null] <- list(numeric(0))
    } else {
      full_arg <- arg
    }

    # NA args of the functions that keep observed values (all-NA ones become
    # NA functions, with their own warning from new_tfd())
    na_arg_vals <- map2(full_arg[non_null], nas, \(x, y) x[y])
    partial <- lengths(nas) < lengths(evaluations[non_null])
    same_nas <- all(duplicated(na_arg_vals[partial])[-1])
    n_na <- length(unlist(nas[partial], use.names = FALSE))

    if (n_na == 0) {
      # only all-NA functions
    } else if (!same_nas || !was_shared) {
      # (per-function `arg`s give irregular data, see `regular` below)
      cli::cli_warn(c(
        i = "{n_na} evaluations were {.code NA}",
        x = "Returning irregular {.cls tfd}."
      ))
    } else {
      na_arg_string <- prettyNum(na_arg_vals[partial][[1]]) |>
        paste(collapse = ", ")
      if (nchar(na_arg_string) > options()$width) {
        na_arg_string <- substr(na_arg_string, 1, options()$width - 15) |>
          paste0("[... truncated]")
      }
      cli::cli_warn(c(
        i = "All {n_na} evaluations on {.code arg = ({na_arg_string})} were {.code NA}",
        x = "Returning regular data {.cls tfd_reg} on the reduced grid."
      ))
    }

    # new_tfd() drops the missing evaluations: functions with the same
    # missing args stay on a (reduced) common grid, all-NA ones become NA
  }
  names(evaluations) <- names(data)
  new_tfd(
    arg,
    evaluations,
    regular = (length(arg) == 1),
    domain = domain,
    evaluator = evaluator
  )
}

#' @rdname tfd
#' @description `tfd.default` returns class prototype when argument to tfd() is
#'   `NULL` or not a recognised class.
#' @export
tfd.default <- function(
  data,
  arg = NULL,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
) {
  evaluator <- as_name(enexpr(evaluator))
  if (!missing(data) && is.logical(data) && length(data) && allMissing(data)) {
    # logical NA (e.g. `tfd(NA)`): an NA function, like `tfd(NA_real_)`
    data <- if (is.matrix(data)) {
      matrix(as.numeric(data), nrow(data), dimnames = dimnames(data))
    } else {
      as.numeric(data)
    }
    args <- list(data, arg = arg, domain = domain, evaluator = evaluator)
    return(do.call(tfd, args))
  }
  if (!missing(data)) {
    cli::cli_warn(
      "Input {.arg data} not a recognized class; returning prototype of length 0."
    )
  }
  datalist <- list()
  new_tfd(
    arg = arg,
    datalist = datalist,
    domain = domain,
    regular = TRUE,
    evaluator = evaluator
  )
}

#-------------------------------------------------------------------------------

#' @rdname tfd
#' @export
as.tfd <- function(data, ...) UseMethod("as.tfd")

#' @export
as.tfd.default <- function(data, ...) {
  tfd(data, ...)
}

#' @rdname tfd
#' @description `as.tfd_irreg` converts regular `tfd` or `tfb` objects into
#' irregular ones. Mainly used internally for `tf_rebase` operations etc.
#' @export
as.tfd_irreg <- function(data, ...) UseMethod("as.tfd_irreg")

#' @export
as.tfd_irreg.tfd_reg <- function(data, ...) {
  ret <- irreg_pairs(ensure_list(tf_arg(data)), tf_evaluations(data))
  attributes(ret) <- attributes(data)
  attr(ret, "arg") <- numeric(0)
  class(ret)[1] <- "tfd_irreg"
  ret
}

#' @export
as.tfd_irreg.tfd_irreg <- function(data, ...) {
  data
}

#' @export
as.tfd_irreg.tfb <- function(data, ...) {
  tfd(data) |> as.tfd_irreg()
}
