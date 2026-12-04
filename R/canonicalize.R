# Shared input canonicalization for the tfd / tfb_spline / tfb_fpc
# constructors (#319).
#
# 1. A shape adapter (`canon_split_*()`) turns one input shape into the common
#    "split" layout `list(arg, data)`: `data` is a (named) list of numeric value
#    vectors, one per function (`NULL` or all-`NA` for NA functions), `arg` is
#    either `list(<shared grid>)` or a list of grids, one per function. The
#    adapters only reshape and check what they can see only there (column
#    selectors, column types, list shapes).
# 2. `tf_canonicalize()` validates the split layout and returns the canonical
#    object (a plain list):
#    - `entries`: one per function, `NULL` for NA functions, else
#      `list(arg, value)` with the observed (non-NA) values sorted by `arg`.
#      The NA mask is derived from it, see `canon_is_na()`.
#    - `names`: repaired names (input order) or `NULL` for unnamed input.
#    - `regular`: all non-NA functions observed on the same grid (and the
#      caller allowed a regular result).
#    - `grid`: sorted, unique, finite supplied args (incl. those of missing
#      values), restricted to a supplied domain.
#    - `domain`: the supplied, validated domain, or `NULL` if none was
#      supplied; `supplied_range` / `observed_range`: range of all supplied
#      args / of the observed ones, used by the families to infer a default
#      domain (tfd: supplied, tfb: observed).
# 3. Each family builds its object from the canonical object: `new_tfd()`,
#    `tfb_spline_from_canon()`, `tfb_fpc_from_canon()`; the tfb families fit
#    on `canon_long()`.

# Shape adapters ---------------------------------------------------------------

# `na_arg_padding`: columns without values may have missing `arg`s (they are
# dropped; tfb_spline() only, as on main)
canon_split_matrix <- function(
  data,
  arg = NULL,
  na_arg_padding = FALSE,
  call = caller_env()
) {
  # numeric values, or logical NA (all-NA input)
  if (!is.numeric(data) && !(is.logical(data) && allMissing(data))) {
    cli::cli_abort(
      "{.arg data} must be a numeric matrix.",
      call = call
    )
  }
  if (!nrow(data) && !is.null(arg)) {
    # no functions: `arg` only defines the grid of the result (normalized
    # like for the other empty inputs, whatever the number of columns)
    return(list(arg = arg, data = list()))
  }
  if (na_arg_padding && is.numeric(arg) && length(arg) == ncol(data)) {
    drop <- is.na(arg) & colSums(!is.na(data)) == 0
    data <- data[, !drop, drop = FALSE]
    arg <- arg[!drop]
  }
  arg <- find_arg(data, arg) # list(grid): numeric, no NA, one per column
  # split() recycles the row index over the columns: one vector per row
  datalist <- split(data, factor(seq_len(nrow(data))))
  names(datalist) <- rownames(data)
  list(arg = arg, data = datalist)
}

# long data: one function per distinct id, in order of first appearance;
# unused factor levels are ignored. Each column selector (name or number) is
# resolved on its own.
canon_split_df <- function(
  data,
  id = 1,
  arg = 2,
  value = 3,
  call = caller_env()
) {
  check_df_column(data, id, "id", call)
  check_df_column(data, arg, "arg", call)
  check_df_column(data, value, "value", call)
  ids <- data[[id]]
  args <- data[[arg]]
  values <- data[[value]]
  assert_numeric(args, .var.name = "data[[arg]]")
  assert_numeric(values, .var.name = "data[[value]]")
  # rows without id can't be assigned to a function. Keep all other rows, also
  # those with NA values or NA args, so that ids without any observed value
  # become NA functions instead of being dropped (e.g. the placeholder rows
  # from `as.data.frame(<tfd_irreg>, unnest = TRUE)` for NA functions):
  keep <- !is.na(ids)
  if (!all(keep)) {
    ids <- ids[keep]
    args <- args[keep]
    values <- values[keep]
  }
  # values at NA args can't be placed, treat them as missing:
  values[is.na(args)] <- NA
  # all-NA columns may be logical:
  if (is.logical(args)) args <- as.numeric(args)
  if (is.logical(values)) values <- as.numeric(values)
  # raw ids are seen here first (before conversion to labels): they become
  # names, so they must be distinct as labels (#322)
  assert_unambiguous_ids(ids, call = rlang::caller_env())
  unique_ids <- unique(ids)
  key <- factor(match(ids, unique_ids), levels = seq_along(unique_ids))
  datalist <- split(values, key)
  names(datalist) <- as.character(unique_ids)
  list(
    arg = unname(split(args, key)),
    data = datalist,
    shared = FALSE,
    ids = unique_ids
  )
}

# a column selector (one name or number) must select an existing column
check_df_column <- function(data, sel, what, call) {
  ok <- length(sel) == 1 &&
    !is.na(sel) &&
    ((is.character(sel) && sel %in% names(data)) ||
      (is.numeric(sel) && sel >= 1 && sel <= ncol(data) && sel == round(sel)))
  if (!ok) {
    cli::cli_abort(
      c(
        "{.arg {what}} must select one column of {.arg data}.",
        x = "Can't find column {.val {sel}} among {.val {names(data)}}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

# Lists. One rule for all families (`matrix_rules`: the tfb constructors):
# 1. (arg, value) pairs: 2-column matrices / data frames, one per function.
# 2. Vectors of evaluations: the grid is `arg` if given; else (tfb only) the
#    vectors' names if all observed vectors have the same names (numeric or
#    with numeric suffixes, as for the column names of a matrix, see
#    find_arg()); else index positions (with a warning for tfd(), as on
#    main). Without `arg`, observed vectors of different lengths (or, for
#    tfb, with different names) abort.
# 3. Equally sized matrices of functions in rows (not 2 columns) with the
#    same column names are stacked like rbind() (names from their row names);
#    the grid is `arg` (a vector or a list of one vector) or the column names.
# NA placeholders (NULL, scalar NA, all-NA vectors of any length) are NA
# functions and never change the grid of the observed entries.
# `na_arg_padding`: as for canon_split_matrix(), for stacked matrices.
canon_split_list <- function(
  data,
  arg = NULL,
  matrix_rules = FALSE,
  na_arg_padding = FALSE
) {
  if (!length(data)) {
    # no functions: the grid(s) in `arg` only define the grid of the result
    return(list(arg = arg, data = list()))
  }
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
      arg <- list_vectors_grid(
        data[!na_entries],
        max(lengths(data)),
        matrix_rules
      )
    }
    data[] <- map(data, \(x) if (is.null(x)) x else unname(x))
    arg <- ensure_list(arg)
    if (length(arg) == 1 && !anyDuplicated(arg[[1]])) {
      # one shared grid
      return(list(arg = arg, data = data))
    }
    # one grid per function: duplicated `arg` values only matter where they
    # are observed, as for long data
    if (length(arg) == 1) {
      arg <- rep(arg, length(data))
    }
    return(list(arg = arg, data = data, shared = FALSE))
  }
  matrices <- map_lgl(data[!na_entries], \(x) is.matrix(x) && is.numeric(x))
  ncols <- map_int(data[!na_entries], \(x) NCOL(x))
  if (all(matrices) && all(ncols != 2)) {
    return(stack_list_matrices(data, na_entries, arg, na_arg_padding))
  }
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
  list(arg = arg, data = values, shared = FALSE)
}

# grid of a list of observed vectors without `arg` (see canon_split_list())
list_vectors_grid <- function(
  observed,
  len,
  matrix_rules,
  call = caller_env()
) {
  lens <- unique(lengths(observed))
  if (length(lens) > 1) {
    cli::cli_abort(
      c(
        "{.arg arg} cannot be NULL for vectors of different lengths.",
        i = "Supply {.arg arg} as a list of grids."
      ),
      call = call
    )
  }
  len <- if (length(lens)) lens else len
  nms <- if (matrix_rules) unique(map(observed, names)) else list(NULL)
  if (length(nms) > 1) {
    cli::cli_abort(
      c(
        "Can't infer the grid from vectors with different names.",
        i = "Supply {.arg arg}, or name all vectors by the same grid values."
      ),
      call = call
    )
  }
  if (length(nms) && !is.null(nms[[1]])) {
    # the names as column names of a matrix (as on main)
    return(find_arg(matrix(0, 1, len, dimnames = list(NULL, nms[[1]])), NULL))
  }
  if (len > 0 && !matrix_rules) {
    cli::cli_warn("No {.arg arg} values supplied, using index positions.")
  }
  list(seq_len(len))
}

# stack equally sized matrices with the same column names (functions in rows,
# see canon_split_list())
stack_list_matrices <- function(
  data,
  na_entries,
  arg,
  na_arg_padding = FALSE,
  call = caller_env()
) {
  if (any(na_entries)) {
    cli::cli_abort(
      c(
        "Can't stack matrices with {.code NULL} or {.code NA} entries in {.arg data}.",
        i = "Use rows of {.code NA} in the matrices for missing functions."
      ),
      call = call
    )
  }
  if (length(unique(map(data, dim))) > 1) {
    cli::cli_abort(
      "Can't stack matrices of different sizes in {.arg data}.",
      call = call
    )
  }
  if (length(unique(map(data, colnames))) > 1) {
    cli::cli_abort(
      c(
        "Can't stack matrices with different column names in {.arg data}.",
        i = "Their column names must define the same grid."
      ),
      call = call
    )
  }
  if (is.list(arg) && length(arg) == 1) {
    arg <- arg[[1]]
  }
  canon_split_matrix(
    bind_list(unname(data)),
    arg,
    na_arg_padding = na_arg_padding,
    call = call
  )
}

# evaluations of a tf on `arg` (default: its own grid(s)), for the tfb
# constructors' `tf` methods
canon_split_tf <- function(data, arg = NULL) {
  if (!vec_size(data)) {
    return(list(arg = arg %||% tf_arg(data), data = list()))
  }
  arg <- ensure_list(arg %||% tf_arg(data))
  assert_arg(arg, data)
  evals <- data[, arg, matrix = FALSE, interpolate = TRUE]
  values <- map(evals, "value")
  args <- map(evals, "arg")
  # functions without values on the new grid are NA functions (D10)
  na_entries <- is.na(data) | lengths(values) == 0
  values[na_entries] <- list(NULL)
  # NA functions keep the requested grid (it defines the grid of all-NA
  # input, see tfb_spline_all_na()), or their own grid if none is requested
  requested <- rep_len(arg, vec_size(data))
  own <- rep_len(ensure_list(tf_arg(data)), vec_size(data))
  args[na_entries] <- map2(
    requested[na_entries],
    own[na_entries],
    \(r, o) if (length(r)) r else o
  )
  names(values) <- names(data)
  list(arg = unname(args), data = values)
}

# Canonical object -------------------------------------------------------------

is_unknown_domain <- function(domain) {
  (is.numeric(domain) || is.logical(domain)) &&
    length(domain) == 2 &&
    all(is.na(domain))
}

# sorted, unique, finite grid values, inside `domain` (if known)
normalize_grid <- function(arg, domain = NULL) {
  grid <- unlist(arg, use.names = FALSE) %||% numeric()
  grid <- sort(unique(grid[is.finite(grid)]))
  if (!is.null(domain) && !anyNA(domain)) {
    grid <- grid[grid >= domain[1] & grid <= domain[2]]
  }
  grid
}

# range of `arg`, if it has at least 2 distinct finite values
arg_range <- function(arg) {
  arg <- unlist(arg, use.names = FALSE)
  arg <- arg[is.finite(arg)]
  if (!length(arg)) {
    return(c(NA_real_, NA_real_))
  }
  r <- range(arg)
  if (r[1] < r[2]) r else c(NA_real_, NA_real_)
}

#' @param arg,datalist the split layout from a `canon_split_*()` adapter.
#' @param domain supplied domain or `NULL` (the sentinel `c(NA, NA)` means
#'   "unknown" and is only valid for input without observed values).
#' @param regular may the result be regular?
#' @param duplicates what to do with duplicated args of observed values within
#'   a function: `"abort"` (tfd, tfb_fpc) or `"allow"` (replicates for
#'   tfb_spline). Duplicated values of a shared grid always abort.
#' @param shared is `arg` a shared grid? Default: if it has length 1.
#' @param ids raw ids of the functions, for error messages (long data).
#' @param cls class named in error messages.
#' @noRd
tf_canonicalize <- function(
  arg,
  datalist,
  domain = NULL,
  regular = TRUE,
  duplicates = c("abort", "allow"),
  shared = NULL,
  ids = NULL,
  cls = "tfd",
  call = caller_env()
) {
  duplicates <- match.arg(duplicates)
  # arg values may be NA/infinite (they are dropped below), but must be numeric
  if (!is.null(arg) && !all(map_lgl(ensure_list(arg), is.numeric))) {
    cli::cli_abort("{.arg arg} must be numeric.", call = call)
  }
  unknown_domain <- is_unknown_domain(domain)
  if (unknown_domain) {
    domain <- NULL
  }
  if (!is.null(domain)) {
    assert_domain(domain)
  }
  canon <- list(
    entries = list(),
    names = NULL,
    regular = regular,
    grid = numeric(),
    domain = domain,
    supplied_range = c(NA_real_, NA_real_),
    observed_range = c(NA_real_, NA_real_)
  )

  # Truly empty input: size 0 or every entry is a length-0 *numeric* vector
  # (no NULLs -- NULL is the in-vector representation of an NA function). The
  # supplied grid(s) only define the grid of the (empty) result.
  truly_empty <- vec_size(datalist) == 0 ||
    (!any(map_lgl(datalist, is.null)) && all(lengths(datalist) == 0L))
  if (truly_empty) {
    canon$grid <- normalize_grid(arg, domain)
    canon$supplied_range <- arg_range(canon$grid)
    return(canon)
  }

  if (!is.null(names(datalist))) {
    # ensure "unique" names
    canon$names <- vec_as_names(names(datalist), repair = "unique")
  }
  n <- vec_size(datalist)
  if (is.null(arg)) {
    arg <- list(seq_len(max(lengths(datalist), 1L)))
  }
  arg_list <- ensure_list(arg)
  shared <- shared %||% (length(arg_list) == 1)
  if (shared && length(arg_list) != 1) {
    arg_list <- arg_list[1]
  }
  if (!shared && length(arg_list) != n) {
    cli::cli_abort(
      "Length of {.arg arg} list ({length(arg_list)}) must be 1 or match length of {.arg data} ({n}).",
      call = call
    )
  }
  # every entry with observed values must have one value per `arg`:
  all_missing <- map_lgl(datalist, \(x) is.null(x) || allMissing(x))
  arg_lens <- if (shared) rep(length(arg_list[[1]]), n) else lengths(arg_list)
  bad <- !all_missing & lengths(datalist) != arg_lens
  if (any(bad)) {
    cli::cli_abort(
      c(
        "Lengths of {.arg arg} do not match lengths of {.arg data} entries.",
        i = "Mismatched entries at indices: {.val {which(bad)}}.",
        i = "Data lengths there: {.val {lengths(datalist)[bad]}}."
      ),
      call = call
    )
  }
  supplied_args <- if (shared) {
    arg_list[[1]]
  } else {
    unlist(arg_list, use.names = FALSE)
  }
  supplied_args <- supplied_args[is.finite(supplied_args)]
  # a shared grid (matrix input) must not have duplicates, observed or not
  # (D1); for per-function grids only observed (id, arg) pairs count, see
  # check_canon_duplicates()
  if (shared && anyDuplicated(supplied_args)) {
    dups <- unique(supplied_args[duplicated(supplied_args)])
    cli::cli_abort(
      c(
        "Can't create a {.cls {cls}} from {.arg data}: {.arg arg} contains duplicated values.",
        x = "Duplicated: {.val {dups}}."
      ),
      class = "tf_error_duplicated_arg",
      call = call
    )
  }
  canon$supplied_range <- arg_range(supplied_args)

  if (all(all_missing)) {
    # (the grid is only needed for vectors of NA functions)
    canon$grid <- normalize_grid(supplied_args, domain)
    canon$entries <- vector("list", n)
    return(check_canon_domain(canon, unknown_domain, call))
  }

  # sort by arg and drop missing evaluations; for a shared arg, sort only once
  if (shared) {
    arg_sorted <- unname(arg_list[[1]])
    arg_o <- if (!isFALSE(is.unsorted(arg_sorted))) order(arg_sorted)
    if (!is.null(arg_o)) arg_sorted <- arg_sorted[arg_o]
  }
  entries <- map2(datalist, seq_len(n), \(x, i) {
    if (all_missing[i]) {
      return(NULL)
    }
    if (shared) {
      a <- arg_sorted
      if (!is.null(arg_o)) x <- x[arg_o]
    } else {
      a <- unname(arg_list[[i]])
      if (!isFALSE(is.unsorted(a))) {
        o <- order(a)
        a <- a[o]
        x <- x[o]
      }
    }
    x <- unname(x)
    if (anyNA(x)) {
      observed <- !is.na(x)
      a <- a[observed]
      x <- x[observed]
    }
    # (keep integer storage; logical only for all-NA input)
    list(arg = a, value = if (is.logical(x)) as.numeric(x) else x)
  })
  names(entries) <- NULL
  canon$entries <- entries

  observed <- entries[!all_missing]
  # observed args are sorted: their range comes from the first & last ones
  canon$observed_range <- c(
    min(map_dbl(observed, \(e) e$arg[1])),
    max(map_dbl(observed, \(e) e$arg[length(e$arg)]))
  )
  if (anyNA(canon$observed_range) || any(!is.finite(canon$observed_range))) {
    cli::cli_abort(
      "{.arg arg} values of observed evaluations must be finite and not missing.",
      call = call
    )
  }
  if (!shared) {
    check_canon_duplicates(canon, duplicates, ids, cls, call)
  }
  first_arg <- observed[[1]]$arg
  # compare grids by value, not storage mode (integer vs double):
  canon$regular <- regular &&
    all(map_lgl(observed, \(e) {
      length(e$arg) == length(first_arg) && all(e$arg == first_arg)
    }))
  check_canon_domain(canon, unknown_domain, call)
}

check_canon_domain <- function(canon, unknown_domain, call) {
  if (!any(!canon_is_na(canon))) {
    return(canon)
  }
  if (unknown_domain) {
    cli::cli_abort(
      c(
        "{.arg domain} can't be unknown ({.code NA}) for observed data.",
        i = "Supply a finite {.arg domain} or leave it {.code NULL}."
      ),
      call = call
    )
  }
  domain <- canon$domain
  observed <- canon$observed_range
  if (
    !is.null(domain) && (domain[1] > observed[1] || observed[2] > domain[2])
  ) {
    cli::cli_abort("Evaluations must be inside the domain.", call = call)
  }
  canon
}

# duplicated args of observed values within a function
check_canon_duplicates <- function(canon, duplicates, ids, cls, call) {
  if (duplicates == "allow") {
    return(invisible(NULL))
  }
  has_dup <- map_lgl(
    canon$entries,
    \(e) !is.null(e) && anyDuplicated(e$arg) > 0
  )
  if (!any(has_dup)) {
    return(invisible(NULL))
  }
  ids <- ids %||% canon$names %||% seq_along(canon$entries)
  dup_entries <- canon$entries[has_dup]
  long <- data_frame0(
    id = rep(ids[has_dup], times = map_int(dup_entries, \(e) length(e$arg))),
    arg = unlist(map(dup_entries, "arg")),
    value = unlist(map(dup_entries, "value"))
  )
  check_duplicated_id_arg(long, cls = cls, call = call)
}

# Basis representations can't be fit to infinite values: the tfb families
# abort up front, for every method (tfd stores them). `entries`: canonical
# entries (or anything with a `value` per function, NULL for NA functions).
# NaN is a missing value, as in tfd, and has been dropped before.
abort_nonfinite_values <- function(entries, names, cls, call = caller_env()) {
  bad <- which(map_lgl(entries, \(e) any(is.infinite(e$value))))
  if (!length(bad)) {
    return(invisible(NULL))
  }
  labels <- if (is.null(names)) bad else names[bad]
  cli::cli_abort(
    c(
      "Can't create a {.cls {cls}} from infinite values.",
      x = "Infinite values in {cli::qty(length(labels))}function{?s} {.val {labels}}.",
      i = "Replace them by {.code NA} or drop these functions."
    ),
    class = "tf_error_nonfinite_values",
    call = call
  )
}

abort_nonfinite_tf <- function(x, cls, call = caller_env()) {
  entries <- map(tf_evaluations(x), \(v) list(value = v))
  abort_nonfinite_values(entries, names(x), cls, call = call)
}

canon_is_na <- function(canon) {
  map_lgl(canon$entries, is.null)
}

# default domain: the supplied one, else the range of the supplied args (tfd)
# or of the observed args (tfb). Aborts if it can't be inferred.
canon_domain <- function(
  canon,
  default = c("supplied", "observed"),
  call = caller_env()
) {
  if (!is.null(canon$domain)) {
    return(canon$domain)
  }
  default <- match.arg(default)
  domain <- if (default == "supplied") {
    canon$supplied_range
  } else {
    canon$observed_range
  }
  if (anyNA(domain) || domain[1] == domain[2]) {
    cli::cli_abort(
      c(
        "Can't infer the {.arg domain} from a single {.arg arg} value.",
        i = "Supply {.arg domain}."
      ),
      call = call
    )
  }
  domain
}

# Long (id, arg, value) data of the observed functions, the input of the tfb
# fitters and of custom `tfb_fpc()` methods: `id` is a factor whose levels are
# the (repaired) names of the functions -- or their positions for unnamed
# input -- in input order; rows are grouped by function, sorted by `arg`.
canon_long <- function(canon) {
  keep <- which(!canon_is_na(canon))
  entries <- canon$entries[keep]
  labels <- if (is.null(canon$names)) {
    as.character(keep)
  } else {
    canon$names[keep]
  }
  n_obs <- map_int(entries, \(e) length(e$arg))
  data_frame0(
    id = factor(rep(labels, times = n_obs), levels = labels),
    arg = unlist(map(entries, "arg"), use.names = FALSE),
    value = unlist(map(entries, "value"), use.names = FALSE)
  )
}

abort_no_observed <- function(cls, call = caller_env()) {
  cli::cli_abort(
    c(
      "Can't compute a {.cls {cls}} representation: {.arg data} contains no observed values.",
      i = "All functions in {.arg data} are {.code NA}."
    ),
    class = "tf_error_no_observed_values",
    call = call
  )
}
