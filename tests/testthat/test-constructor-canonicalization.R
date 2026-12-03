# Characterization ("pinning") tests for input canonicalization in the
# constructor families tfd(), tfb_spline() and tfb_fpc() (and the tf_mv
# constructors built on them), written before the shared canonicalization
# refactor (#319). They pin the behaviour of main @ 414175e on edge-case
# input, so that the refactor changes behaviour only deliberately.
#
# Marks:
# - `# PIN-CHANGE(#nnn)`: current behaviour is a bug / inconsistency that the
#   maintainer's decisions for issue #nnn will change. The refactor flips
#   exactly these expectations.
# - `# PIN-OPEN(#319)`: the families disagree and the maintainer still has to
#   decide which behaviour is the unified one (see the design proposal).
# Unmarked expectations are behaviour that should survive the refactor.

# Helpers ----------------------------------------------------------------------

canon_arg <- seq(0, 1, length.out = 21)

# smooth, distinct curves (no randomness), one per row
canon_mat <- function(n = 4, arg = canon_arg) {
  t(vapply(
    seq_len(n),
    \(i) sin(2 * pi * arg + i) + i * arg,
    numeric(length(arg))
  ))
}

na_rows <- function(m, rows) {
  m[rows, ] <- NA
  m
}

mat_to_long <- function(m, arg = canon_arg, ids = seq_len(nrow(m))) {
  data.frame(
    id = rep(ids, each = ncol(m)),
    arg = rep(arg, nrow(m)),
    value = as.vector(t(m))
  )
}

canon_input_types <- c("matrix", "data.frame", "list", "tfd_reg", "tfd_irreg")

# the same data `m` (rows = functions on `canon_arg`) as input of `type`
canon_input <- function(type, m) {
  switch(
    type,
    matrix = m,
    data.frame = mat_to_long(m),
    list = lapply(seq_len(nrow(m)), \(i) m[i, ]),
    tfd_reg = suppressWarnings(tfd(m, arg = canon_arg)),
    tfd_irreg = as.tfd_irreg(suppressWarnings(tfd(m, arg = canon_arg)))
  )
}

canon_families <- c("tfd", "tfb_spline", "tfb_fpc")

# construct with family defaults that avoid fit warnings on the smooth data;
# `arg` only for the input types that need it
canon_construct <- function(family, data, type = "", ...) {
  dots <- list(...)
  if (type %in% c("matrix", "list") && is.null(dots$arg)) {
    dots$arg <- canon_arg
  }
  switch(
    family,
    tfd = do.call(tfd, c(list(data), dots)),
    tfb_spline = do.call(
      tfb_spline,
      c(list(data), dots, list(k = 8, verbose = FALSE))
    ),
    tfb_fpc = do.call(tfb_fpc, c(list(data), dots))
  )
}

# evaluate `expr`, collecting its warnings and messages instead of letting
# them escape, and its error instead of failing
run_cell <- function(expr) {
  warnings <- list()
  messages <- character()
  value <- withCallingHandlers(
    tryCatch(expr, error = identity),
    warning = function(w) {
      warnings[[length(warnings) + 1]] <<- w
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  error <- if (inherits(value, "error")) value
  list(value = value, error = error, warnings = warnings, messages = messages)
}

cell_warning_classes <- function(cell) {
  unique(unlist(lapply(cell$warnings, class)))
}

expect_cell_error <- function(cell, pattern, info = NULL) {
  expect_false(is.null(cell$error), info = info)
  if (!is.null(cell$error)) {
    expect_match(conditionMessage(cell$error), pattern, info = info)
  }
}

expect_cell_tf <- function(
  cell,
  class,
  length,
  na = integer(),
  names = NULL,
  info = NULL
) {
  if (!is.null(cell$error)) {
    fail(paste0(
      info,
      ": unexpected error: ",
      conditionMessage(cell$error)
    ))
    return(invisible())
  }
  x <- cell$value
  expect_s3_class(x, class)
  expect_identical(class(x)[1], class)
  expect_length(x, length)
  expect_identical(which(unname(is.na(x))), as.integer(na), info = info)
  expect_identical(names(x), names, info = info)
}

# evaluations of `x` at `canon_arg`, as a matrix with one row per function
canon_evals <- function(x) {
  do.call(rbind, tf_evaluate(x, arg = canon_arg))
}

# NA functions at first / middle / last position ---------------------------

# current outcome per family and input type for a single NA function:
# keep: NA entry at the same position; drop: the NA function disappears;
# impute: an entry without NA at its position; prototype: input not supported,
# length-0 prototype; error: aborts.
na_fn_outcome <- list(
  tfd = c(
    matrix = "keep",
    data.frame = "keep",
    list = "keep",
    tfd_reg = "keep",
    tfd_irreg = "keep"
  ),
  tfb_spline = c(
    matrix = "drop", # PIN-CHANGE(#321)
    data.frame = "drop", # PIN-CHANGE(#321)
    list = "drop", # PIN-CHANGE(#321)
    tfd_reg = "drop", # PIN-CHANGE(#321)
    tfd_irreg = "drop" # PIN-CHANGE(#321)
  ),
  tfb_fpc = c(
    matrix = "impute", # PIN-CHANGE(#321)
    data.frame = "drop", # PIN-CHANGE(#321)
    list = "prototype", # PIN-CHANGE(#319): no tfb_fpc.list method
    tfd_reg = "error", # PIN-CHANGE(#321)
    tfd_irreg = "error" # PIN-CHANGE(#321)
  )
)

# names of the result when the NA function is dropped
na_fn_drop_names <- function(family, type, kept) {
  if (type == "data.frame" || family == "tfb_spline") {
    # PIN-CHANGE(#319): tfb_spline invents index names for unnamed input
    as.character(kept)
  }
}

test_that("single NA function at first/middle/last position (pinned grid)", {
  m <- canon_mat()
  for (family in canon_families) {
    for (type in canon_input_types) {
      for (pos in c(1L, 2L, 4L)) {
        info <- paste(family, type, "NA at", pos)
        cell <- run_cell(canon_construct(
          family,
          canon_input(type, na_rows(m, pos)),
          type
        ))
        outcome <- na_fn_outcome[[family]][[type]]
        cls <- if (family == "tfd") {
          if (type == "tfd_irreg") "tfd_irreg" else "tfd_reg"
        } else {
          family
        }
        if (outcome == "keep") {
          nms <- if (type == "data.frame") as.character(1:4)
          expect_cell_tf(cell, cls, 4, na = pos, names = nms, info = info)
          expect_true(
            "tf_na_entries_created" %in% cell_warning_classes(cell),
            info = info
          )
          expect_equal(
            unname(canon_evals(cell$value)[-pos, ]),
            m[-pos, ],
            info = info
          )
          # the NA entry evaluates to NA everywhere
          expect_true(all(is.na(canon_evals(cell$value)[pos, ])), info = info)
        }
        kept <- setdiff(1:4, pos)
        if (outcome == "drop") {
          expect_cell_tf(
            cell,
            cls,
            3,
            names = na_fn_drop_names(family, type, kept),
            info = info
          )
          # identical to a fit on the observed functions only
          ref <- canon_construct(family, canon_input(type, m[kept, ]), type)
          expect_equal(
            unname(canon_evals(cell$value)),
            unname(canon_evals(ref)),
            tolerance = 1e-6,
            info = info
          )
        }
        if (outcome == "impute") {
          expect_cell_tf(cell, cls, 4, info = info)
          # the NA function gets a full coefficient vector (soft-impute) and
          # the other functions are still approximated
          expect_false(anyNA(unclass(cell$value)[[pos]]), info = info)
          expect_equal(
            unname(canon_evals(cell$value)[kept, ]),
            m[kept, ],
            tolerance = 0.1,
            info = info
          )
        }
        if (outcome == "prototype") {
          expect_cell_tf(cell, cls, 0, info = info)
          expect_match(
            cell$messages,
            "not a recognized class",
            all = FALSE,
            info = info
          )
        }
        if (outcome == "error") {
          expect_cell_error(cell, "completely missing curve", info = info)
        }
      }
    }
  }
})

test_that("tfb_spline.matrix with rownames and an NA row aborts", {
  m <- na_rows(canon_mat(), 2)
  rownames(m) <- c("d", "b", "c", "a")
  cell <- run_cell(canon_construct("tfb_spline", m, "matrix"))
  # PIN-CHANGE(#321): names of all rows are set on the 3 fitted functions
  expect_cell_error(cell, "must be the same length")
  cell <- run_cell(canon_construct("tfb_fpc", m, "matrix"))
  expect_cell_tf(cell, "tfb_fpc", 4, names = c("d", "b", "c", "a"))
  # PIN-CHANGE(#321): imputed instead of NA
  expect_false(is.na(cell$value)[2])
  cell <- run_cell(canon_construct("tfd", m, "matrix"))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2, names = c("d", "b", "c", "a"))
})

test_that("NULL and logical-NA entries in lists", {
  m <- canon_mat()
  l <- lapply(1:4, \(i) m[i, ])
  for (na_entry in list(NULL, NA)) {
    li <- l
    li[2] <- list(na_entry)
    info <- paste("entry", deparse(na_entry))
    cell <- run_cell(canon_construct("tfd", li, "list"))
    expect_cell_tf(cell, "tfd_reg", 4, na = 2, info = info)
    cell <- run_cell(canon_construct("tfb_spline", li, "list"))
    # PIN-CHANGE(#321): NA entries of a list are not recognized
    expect_cell_error(cell, "must have the same type", info = info)
  }
  # list of (arg, value) data frames with a NULL entry
  ldf <- lapply(1:4, \(i) data.frame(arg = canon_arg, value = m[i, ]))
  ldf[2] <- list(NULL)
  cell <- run_cell(tfd(ldf))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)
  cell <- run_cell(tfb_spline(ldf, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_error(cell, "cannot be formatted into dimension 2")
})

test_that("NA placeholder rows (arg = NA) from as.data.frame(unnest = TRUE)", {
  set.seed(321)
  x <- suppressWarnings(tfd(na_rows(canon_mat(), 3), arg = canon_arg))
  x <- suppressWarnings(tf_sparsify(x, dropout = 0.2))
  names(x) <- letters[1:4]
  long <- as.data.frame(x, unnest = TRUE)
  # the NA function of irregular data has exactly one placeholder row
  expect_identical(nrow(long[long$id == "c", ]), 1L)
  expect_true(is.na(long$arg[long$id == "c"]))

  cell <- run_cell(tfd(long))
  expect_cell_tf(cell, "tfd_irreg", 4, na = 3, names = letters[1:4])
  cell <- run_cell(tfb_spline(long, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_tf(cell, "tfb_spline", 3, names = c("a", "b", "d"))
  cell <- run_cell(tfb(long, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321): same through the tfb() wrapper
  expect_cell_tf(cell, "tfb_spline", 3, names = c("a", "b", "d"))
  # PIN-CHANGE(#321): with a *factor* id (as here), tfb_fpc keeps the level of
  # the NA function and imputes it (with a numeric id it drops it, see the
  # grid above)
  cell <- run_cell(tfb_fpc(long))
  expect_s3_class(long$id, "factor")
  expect_cell_tf(cell, "tfb_fpc", 4, names = letters[1:4])
  long$id <- as.character(long$id)
  cell <- run_cell(tfb_fpc(long))
  expect_cell_tf(cell, "tfb_fpc", 3, names = c("a", "b", "d"))
})

test_that("tfb() wrapper drops / aborts on NA functions like its backends", {
  x <- suppressWarnings(tfd(na_rows(canon_mat(), 2), arg = canon_arg))
  cell <- run_cell(tfb(x, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_tf(cell, "tfb_spline", 3, names = c("1", "3", "4"))
  cell <- run_cell(tfb(x, basis = "fpc"))
  # PIN-CHANGE(#321)
  expect_cell_error(cell, "completely missing curve")
})

# All-NA input -----------------------------------------------------------------

test_that("input consisting only of NA functions", {
  m <- na_rows(canon_mat(2), 1:2)
  for (type in canon_input_types) {
    info <- paste("tfd", type)
    cell <- run_cell(canon_construct("tfd", canon_input(type, m), type))
    cls <- if (type == "tfd_irreg") "tfd_irreg" else "tfd_reg"
    nms <- if (type == "data.frame") c("1", "2")
    expect_cell_tf(cell, cls, 2, na = 1:2, names = nms, info = info)
    expect_true(
      "tf_na_entries_created" %in% cell_warning_classes(cell),
      info = info
    )
  }
  expect_identical(
    tf_arg(suppressWarnings(tfd(m, arg = canon_arg))),
    canon_arg
  )

  for (type in canon_input_types) {
    info <- paste("tfb_spline", type)
    cell <- run_cell(canon_construct("tfb_spline", canon_input(type, m), type))
    # PIN-CHANGE(#321): should be a vector of 2 NA functions
    expect_cell_error(cell, "Must have at least 1 rows", info = info)
  }

  fpc_pattern <- c(
    matrix = "Must have at least 1 rows", # PIN-CHANGE(#321)
    data.frame = "Must have at least 1 rows", # PIN-CHANGE(#321)
    tfd_reg = "completely missing curve", # PIN-CHANGE(#321)
    tfd_irreg = "completely missing curve" # PIN-CHANGE(#321)
  )
  for (type in names(fpc_pattern)) {
    cell <- run_cell(canon_construct("tfb_fpc", canon_input(type, m), type))
    expect_cell_error(cell, fpc_pattern[[type]], info = paste("tfb_fpc", type))
  }

  # numeric vector
  cell <- run_cell(tfd(rep(NA_real_, 5)))
  expect_cell_tf(cell, "tfd_reg", 1, na = 1)
  cell <- run_cell(tfb_spline(rep(NA_real_, 5), verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_error(cell, "Must have at least 1 rows")
})

# Empty input ------------------------------------------------------------------

test_that("empty input: tfd", {
  cell <- run_cell(tfd())
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_identical(tf_domain(cell$value), c(NA_real_, NA_real_))
  expect_length(cell$warnings, 0)

  cell <- run_cell(tfd(NULL))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_match(conditionMessage(cell$warnings[[1]]), "not a recognized class")

  cell <- run_cell(tfd(NULL, arg = 2:4))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), 2:4)
  expect_equal(tf_domain(cell$value), c(2, 4))

  cell <- run_cell(tfd(matrix(numeric(), 0, 3), arg = 2:4))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), 2:4)

  cell <- run_cell(tfd(matrix(numeric(), 0, 0)))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_identical(tf_domain(cell$value), c(NA_real_, NA_real_))

  cell <- run_cell(tfd(numeric(0)))
  expect_cell_tf(cell, "tfd_reg", 0)

  cell <- run_cell(tfd(list()))
  expect_cell_tf(cell, "tfd_reg", 0)

  cell <- run_cell(tfd(list(), arg = 1:3))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), 1:3)

  cell <- run_cell(tfd(mat_to_long(canon_mat())[0, ]))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_identical(tf_domain(cell$value), c(NA_real_, NA_real_))

  cell <- run_cell(tfd(tfd()))
  expect_cell_tf(cell, "tfd_reg", 0)
})

test_that("empty input: tfb_spline and tfb_fpc", {
  empty_inputs <- list(
    matrix_with_arg = list(matrix(numeric(), 0, 3), arg = 1:3),
    matrix = list(matrix(numeric(), 0, 0)),
    numeric = list(numeric(0)),
    data.frame = list(mat_to_long(canon_mat())[0, ]),
    tfd = list(tfd())
  )
  for (nm in names(empty_inputs)) {
    for (family in c("tfb_spline", "tfb_fpc")) {
      info <- paste(family, nm)
      f <- if (family == "tfb_spline") {
        \(...) tfb_spline(..., verbose = FALSE)
      } else {
        tfb_fpc
      }
      cell <- run_cell(do.call(f, empty_inputs[[nm]]))
      # PIN-CHANGE(#319): tfd() returns a length-0 prototype for all of these
      expect_cell_error(cell, "Must have at least 1 rows", info = info)
    }
  }

  # unsupported / NULL input: prototypes, with a warning (spline) or a
  # message (fpc)
  for (input in list(NULL, list(), "a")) {
    info <- paste("input", deparse(input))
    cell <- run_cell(tfb_spline(input))
    expect_cell_tf(cell, "tfb_spline", 0, info = info)
    expect_identical(tf_domain(cell$value), c(NA_real_, NA_real_))
    expect_match(
      conditionMessage(cell$warnings[[1]]),
      "not from a recognized class",
      info = info
    )
    cell <- run_cell(tfb_fpc(input))
    expect_cell_tf(cell, "tfb_fpc", 0, info = info)
    expect_match(cell$messages, "not a recognized class", info = info)
    expect_length(cell$warnings, 0)
  }
  # PIN-CHANGE(#319): empty list with a grid ignores the grid
  cell <- run_cell(tfb_spline(list(), arg = 1:3))
  expect_cell_tf(cell, "tfb_spline", 0)
  expect_identical(tf_arg(cell$value), numeric())

  cell <- run_cell(tfb_spline())
  expect_cell_tf(cell, "tfb_spline", 0)
  cell <- run_cell(tfb_fpc())
  expect_cell_tf(cell, "tfb_fpc", 0)
  expect_length(cell$messages, 0)

  # the tfb() wrapper short-cuts all empty input to a prototype
  for (input in list(NULL, numeric(0), data.frame(), tfd())) {
    cell <- run_cell(tfb(input))
    expect_cell_tf(cell, "tfb_spline", 0, info = class(input)[1])
    expect_length(cell$warnings, 0)
  }
  cell <- run_cell(tfb(tfd(), basis = "fpc"))
  expect_cell_tf(cell, "tfb_fpc", 0)

  # PIN-CHANGE(#319): re-fitting an empty tfb_spline errors
  cell <- run_cell(tfb_spline(tfb()))
  expect_cell_error(cell, "is.list")
})

test_that("empty input of length 0 with `arg` (#323)", {
  # PIN-CHANGE(#323): tfd(matrix(numeric(), 0, 3), arg = 1:3) works
  cell <- run_cell(tfd(numeric(0), arg = 1:3))
  expect_cell_error(cell, "must have same length")
  cell <- run_cell(tfb_fpc(numeric(0), arg = 1:3))
  expect_cell_error(cell, "must have same length")
  cell <- run_cell(tfb_spline(numeric(0), arg = 1:3, verbose = FALSE))
  expect_cell_error(cell, "length\\(arg\\) == ncol\\(x\\)")
})

test_that("grid normalization of empty input depends on the entry point (#323)", {
  # sorted & unique:
  cell <- run_cell(tfd(matrix(numeric(), 0, 3), arg = c(2, 1, 1)))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), c(1, 2))
  # PIN-CHANGE(#323): the tf method re-evaluates and asserts sorted arg
  cell <- run_cell(tfd(tfd(), arg = c(2, 1, 1)))
  expect_cell_error(cell, "Must be sorted")
  # non-finite values dropped:
  cell <- run_cell(tfd(NULL, arg = c(0, NA, 1)))
  expect_equal(tf_arg(cell$value), c(0, 1))
  # PIN-CHANGE(#323): empty list uses only arg[[1]] ...
  cell <- run_cell(tfd(list(), arg = list(c(2, 1), c(3, 4))))
  expect_equal(tf_arg(cell$value), c(1, 2))
  expect_identical(tf_domain(cell$value), c(1, 2))
  # ... but a list of empty vectors uses the union of all grids
  cell <- run_cell(tfd(list(numeric(0), numeric(0)), arg = list(c(2, 1), 3:4)))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), 1:4)
  # non-empty input: the same grids abort
  cell <- run_cell(tfd(matrix(1:6 + 0, 2, 3), arg = c(2, 1, 1)))
  expect_cell_error(cell, "duplicated values")
  cell <- run_cell(tfd(matrix(1:6 + 0, 2, 3), arg = c(0, NA, 1)))
  expect_cell_error(cell, "missing values")
})

# Custom evaluators --------------------------------------------------------------

test_that("evaluators defined in a local scope are not found (#323)", {
  local_ev_numeric <- function() {
    my_ev <- function(x, arg, evaluations) {
      tf_approx_linear(x, arg, evaluations)
    }
    tfd(c(1, NA, 3), evaluator = my_ev)
  }
  local_ev_df <- function() {
    my_ev <- function(x, arg, evaluations) {
      tf_approx_linear(x, arg, evaluations)
    }
    tfd(data.frame(id = 1, arg = 1:3, value = c(1, 2, 3)), evaluator = my_ev)
  }
  local_ev_tf <- function() {
    my_ev <- function(x, arg, evaluations) {
      tf_approx_linear(x, arg, evaluations)
    }
    tfd(tfd(1:3), evaluator = my_ev)
  }
  # PIN-CHANGE(#323): resolve in the caller's environment at construction
  for (f in list(local_ev_numeric, local_ev_df, local_ev_tf)) {
    expect_cell_error(run_cell(f()), "object 'my_ev' not found")
  }
  # names of package functions work, bare or quoted:
  x <- tfd(c(1, 2, 3), evaluator = "tf_approx_spline")
  expect_identical(attr(x, "evaluator_name"), "tf_approx_spline")
  x <- tfd(c(1, 2, 3), evaluator = tf_approx_spline)
  expect_identical(attr(x, "evaluator_name"), "tf_approx_spline")
})

# ids, order and names ---------------------------------------------------------

test_that("data frame ids: order of appearance vs. sorted levels", {
  m <- canon_mat()
  id_cases <- list(
    character = c("d", "b", "c", "a"),
    numeric = c(10, 2, 33, 4),
    factor = factor(c("d", "b", "c", "a"), levels = c("z", "a", "b", "c", "d"))
  )
  for (nm in names(id_cases)) {
    ids <- id_cases[[nm]]
    d <- mat_to_long(m, ids = ids)
    appearance <- as.character(ids)
    for (family in c("tfd", "tfb_spline")) {
      cell <- run_cell(canon_construct(family, d))
      info <- paste(family, nm)
      cls <- if (family == "tfd") "tfd_reg" else family
      expect_cell_tf(cell, cls, 4, names = appearance, info = info)
      expect_equal(
        unname(canon_evals(cell$value)),
        m,
        tolerance = 0.05,
        info = info
      )
    }
    cell <- run_cell(canon_construct("tfb_fpc", d))
    info <- paste("tfb_fpc", nm)
    if (nm == "factor") {
      # PIN-CHANGE(#319): unused factor level "z" becomes an (imputed)
      # function, all others are sorted by level
      expect_cell_tf(
        cell,
        "tfb_fpc",
        5,
        names = c("z", "a", "b", "c", "d"),
        info = info
      )
    } else {
      # PIN-CHANGE(#319): ids are sorted instead of kept in order of appearance
      sorted <- as.character(sort(ids))
      expect_cell_tf(cell, "tfb_fpc", 4, names = sorted, info = info)
      # values still belong to the right ids (same fit as for ids 1:4 in
      # this order):
      ref <- canon_evals(tfb_fpc(mat_to_long(m)))
      expect_equal(
        unname(canon_evals(cell$value)[appearance, ]),
        unname(ref),
        tolerance = 1e-6,
        info = info
      )
    }
  }
})

test_that("data frame rows in arbitrary order", {
  m <- canon_mat()
  d <- mat_to_long(m)
  set.seed(319)
  d_shuffled <- d[c(43:84, 1:42)[sample(84)], ]
  first_seen <- as.character(unique(d_shuffled$id))
  for (family in c("tfd", "tfb_spline")) {
    cell <- run_cell(canon_construct(family, d_shuffled))
    cls <- if (family == "tfd") "tfd_reg" else family
    expect_cell_tf(cell, cls, 4, names = first_seen, info = family)
    expect_equal(
      unname(canon_evals(cell$value)),
      m[as.integer(first_seen), ],
      tolerance = 0.05,
      info = family
    )
  }
  cell <- run_cell(canon_construct("tfb_fpc", d_shuffled))
  # PIN-CHANGE(#319): sorted ids
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  expect_equal(
    canon_evals(cell$value),
    canon_evals(tfb_fpc(d)),
    tolerance = 1e-6
  )
})

test_that("rows with NA ids are ignored by all families", {
  d <- rbind(
    mat_to_long(canon_mat()),
    data.frame(id = NA, arg = 0.5, value = 1)
  )
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, d))
    cls <- if (family == "tfd") "tfd_reg" else family
    expect_cell_tf(cell, cls, 4, names = as.character(1:4), info = family)
  }
})

test_that("data frame columns selected by name", {
  d <- mat_to_long(canon_mat())
  d <- data.frame(t = d$arg, y = d$value, subject = d$id)
  cell <- run_cell(tfd(d, id = "subject", arg = "t", value = "y"))
  expect_cell_tf(cell, "tfd_reg", 4, names = as.character(1:4))
  cell <- run_cell(tfb_fpc(d, id = "subject", arg = "t", value = "y"))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  cell <- run_cell(tfb_spline(
    d,
    id = "subject",
    arg = "t",
    value = "y",
    k = 8,
    verbose = FALSE
  ))
  # PIN-CHANGE(#319): names are looked up in the renamed long data
  expect_cell_error(cell, "undefined columns selected")
})

test_that("names from matrices, lists and tf objects", {
  m <- canon_mat()
  l <- lapply(1:4, \(i) m[i, ])
  x <- tfd(m, arg = canon_arg)
  # unnamed input:
  # PIN-OPEN(#319): tfd and tfb_fpc stay unnamed, tfb_spline names by index
  for (input in list(matrix = m, list = l, tfd = x)) {
    cell <- run_cell(canon_construct("tfd", input, class(input)[1]))
    expect_null(names(cell$value))
    cell <- run_cell(canon_construct("tfb_spline", input, class(input)[1]))
    expect_identical(names(cell$value), as.character(1:4))
  }
  for (input in list(matrix = m, tfd = x)) {
    cell <- run_cell(canon_construct("tfb_fpc", input, class(input)[1]))
    expect_null(names(cell$value))
  }
  # named input keeps its names in all families
  nms <- c("d", "b", "c", "a")
  rownames(m) <- nms
  names(l) <- nms
  names(x) <- nms
  for (family in canon_families) {
    for (input in list(matrix = m, list = l, tfd = x)) {
      if (family == "tfb_fpc" && is.list(input) && !is_tf(input)) next
      info <- paste(family, class(input)[1])
      cell <- run_cell(canon_construct(family, input, class(input)[1]))
      expect_identical(names(cell$value), nms, info = info)
    }
  }
})

test_that("duplicated and missing rownames", {
  m <- canon_mat()
  rownames(m) <- c("a", "a", "b", "b")
  cell <- run_cell(canon_construct("tfd", m, "matrix"))
  # PIN-OPEN(#319): three different repairs of duplicated names
  expect_identical(names(cell$value), c("a...1", "a...2", "b...3", "b...4"))
  cell <- run_cell(canon_construct("tfb_spline", m, "matrix"))
  expect_identical(names(cell$value), c("a", "a.1", "b", "b.1"))
  cell <- run_cell(canon_construct("tfb_fpc", m, "matrix"))
  expect_identical(names(cell$value), c("a", "a", "b", "b"))

  rownames(m) <- c("a", NA, "b", "")
  # PIN-CHANGE(#319): all families abort with internal errors
  cell <- run_cell(canon_construct("tfd", m, "matrix"))
  expect_cell_error(cell, "'names' attribute \\[4\\] must be the same length")
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, m, "matrix"))
    expect_cell_error(cell, "must be the same length as x", info = family)
  }
})

# Duplicates and invalid args ---------------------------------------------------

test_that("duplicated (id, arg) pairs in long data", {
  d <- mat_to_long(canon_mat())
  conflicting <- rbind(d, data.frame(id = 1, arg = canon_arg[5], value = 99))
  identical_row <- rbind(d, d[5, ])
  cell <- run_cell(tfd(conflicting))
  expect_cell_error(cell, "duplicated \\(id, arg\\) pairs")
  expect_match(conditionMessage(cell$error), "with different values")
  cell <- run_cell(tfd(identical_row))
  expect_cell_error(cell, "duplicated \\(id, arg\\) pairs")
  expect_match(conditionMessage(cell$error), "in identical rows")
  for (input in list(conflicting, identical_row)) {
    # PIN-OPEN(#319): tfb_spline smooths over replicated (id, arg) rows, which
    # can be legitimate for a smoother
    cell <- run_cell(canon_construct("tfb_spline", input))
    expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))
    # PIN-CHANGE(#319): tfb_fpc silently keeps one of the values per grid cell
    cell <- run_cell(canon_construct("tfb_fpc", input))
    expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  }
  # duplicated rows with NA values are allowed by tfd (dropped first)
  with_na_dup <- rbind(d, data.frame(id = 1, arg = canon_arg[5], value = NA))
  expect_cell_tf(
    run_cell(tfd(with_na_dup)),
    "tfd_reg",
    4,
    names = as.character(1:4)
  )
})

test_that("duplicated, missing and non-finite args of matrices", {
  m <- canon_mat()
  dup_arg <- replace(canon_arg, 21, canon_arg[20])
  na_arg <- replace(canon_arg, 21, NA)
  inf_arg <- replace(canon_arg, 21, Inf)

  cell <- run_cell(canon_construct("tfd", m, "matrix", arg = dup_arg))
  expect_cell_error(cell, "Contains duplicated values")
  # PIN-CHANGE(#319): tfb families silently fit two values at one arg and
  # shrink the domain to the unique args
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, m, "matrix", arg = dup_arg))
    expect_cell_tf(
      cell,
      family,
      4,
      names = if (family == "tfb_spline") as.character(1:4),
      info = family
    )
    expect_equal(tf_arg(cell$value), canon_arg[1:20], info = family)
    expect_equal(tf_domain(cell$value), c(0, canon_arg[20]), info = family)
  }

  cell <- run_cell(canon_construct("tfd", m, "matrix", arg = na_arg))
  expect_cell_error(cell, "Contains missing values")
  cell <- run_cell(canon_construct("tfb_fpc", m, "matrix", arg = na_arg))
  expect_cell_error(cell, "Contains missing values")
  # PIN-CHANGE(#319): tfb_spline silently drops the column with arg = NA
  cell <- run_cell(canon_construct("tfb_spline", m, "matrix", arg = na_arg))
  expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))
  expect_equal(tf_arg(cell$value), canon_arg[1:20])

  # all abort, with three different messages
  cell <- run_cell(canon_construct("tfd", m, "matrix", arg = inf_arg))
  expect_cell_error(cell, "must be finite and not missing")
  cell <- run_cell(canon_construct("tfb_spline", m, "matrix", arg = inf_arg))
  expect_cell_error(cell, "Assertion on 'domain' failed: Must be finite")
  cell <- run_cell(canon_construct("tfb_fpc", m, "matrix", arg = inf_arg))
  expect_cell_error(cell, "infinite or missing values")
})

test_that("non-finite args and non-numeric values in long data", {
  d <- mat_to_long(canon_mat())
  d_inf <- rbind(d[-21, ], data.frame(id = 1, arg = Inf, value = 1))
  cell <- run_cell(tfd(d_inf))
  expect_cell_error(cell, "must be finite and not missing")
  cell <- run_cell(canon_construct("tfb_spline", d_inf))
  expect_cell_error(cell, "Must be finite")
  cell <- run_cell(canon_construct("tfb_fpc", d_inf))
  expect_cell_error(cell, "infinite or missing values")

  d_chr <- transform(d, value = as.character(value))
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, d_chr))
    expect_cell_error(cell, "Must be of type 'numeric'", info = family)
  }
})

test_that("unsorted args are sorted by all families", {
  m <- canon_mat()
  rev_m <- m[, 21:1]
  for (family in canon_families) {
    for (type in c("matrix", "list")) {
      info <- paste(family, type)
      input <- canon_input(type, rev_m)
      cell <- run_cell(canon_construct(
        family,
        input,
        type,
        arg = rev(canon_arg)
      ))
      if (family == "tfb_fpc" && type == "list") {
        # PIN-CHANGE(#319): no list method
        expect_cell_tf(cell, "tfb_fpc", 0, info = info)
        next
      }
      expect_equal(tf_arg(cell$value), canon_arg, info = info)
      expect_equal(
        unname(canon_evals(cell$value)),
        m,
        tolerance = 0.05,
        info = info
      )
    }
  }
  d <- mat_to_long(m)
  d <- d[nrow(d):1, ]
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, d))
    expect_equal(tf_arg(cell$value), canon_arg, info = family)
  }
})

# Partially missing values and regularity ---------------------------------------

test_that("partially missing values: shared vs. non-shared args", {
  m <- canon_mat()
  shared <- m
  shared[, 3] <- NA
  non_shared <- m
  non_shared[1, 3] <- NA
  non_shared[2, 5] <- NA
  for (type in c("matrix", "data.frame")) {
    cell <- run_cell(canon_construct("tfd", canon_input(type, shared), type))
    expect_identical(class(cell$value)[1], "tfd_reg")
    expect_equal(tf_arg(cell$value), canon_arg[-3])
    cell <- run_cell(canon_construct(
      "tfd",
      canon_input(type, non_shared),
      type
    ))
    expect_identical(class(cell$value)[1], "tfd_irreg")
    expect_equal(
      lengths(tf_arg(cell$value)),
      c(20, 20, 21, 21),
      ignore_attr = "names"
    )
    for (family in c("tfb_spline", "tfb_fpc")) {
      info <- paste(family, type)
      cell <- run_cell(canon_construct(family, canon_input(type, shared), type))
      expect_equal(tf_arg(cell$value), canon_arg[-3], info = info)
      cell <- run_cell(canon_construct(
        family,
        canon_input(type, non_shared),
        type
      ))
      # basis representations use the union of all observed args
      expect_equal(tf_arg(cell$value), canon_arg, info = info)
      expect_length(cell$value, 4)
    }
  }
})

test_that("irregular long data", {
  d <- mat_to_long(canon_mat())[-c(3, 26, 50), ]
  cell <- run_cell(tfd(d))
  expect_cell_tf(cell, "tfd_irreg", 4, names = as.character(1:4))
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, d))
    expect_cell_tf(cell, family, 4, names = as.character(1:4), info = family)
    expect_equal(tf_arg(cell$value), canon_arg, info = family)
  }
})

# Domains ----------------------------------------------------------------------

test_that("explicit domain wider / narrower than the data", {
  m <- canon_mat()
  for (type in c("matrix", "data.frame")) {
    input <- canon_input(type, m)
    for (family in c("tfd", "tfb_spline")) {
      info <- paste(family, type)
      cell <- run_cell(canon_construct(family, input, type, domain = c(-1, 2)))
      expect_identical(tf_domain(cell$value), c(-1, 2), info = info)
      cell <- run_cell(canon_construct(
        family,
        input,
        type,
        domain = c(0.2, 0.8)
      ))
      expect_cell_error(
        cell,
        "Evaluations must be inside the domain",
        info = info
      )
    }
    # PIN-OPEN(#319): tfb_fpc resets any domain to the range of the data with
    # a warning, also a narrower one (where the others abort)
    for (dom in list(c(-1, 2), c(0.2, 0.8))) {
      info <- paste("tfb_fpc", type, toString(dom))
      cell <- run_cell(canon_construct("tfb_fpc", input, type, domain = dom))
      expect_identical(tf_domain(cell$value), c(0, 1), info = info)
      expect_match(
        conditionMessage(cell$warnings[[1]]),
        "can't be larger than observed arg-range",
        info = info
      )
    }
  }
})

test_that("domain of tf input re-evaluated on a sub-grid", {
  x <- tfd(canon_mat(), arg = canon_arg)
  sub <- canon_arg[1:11]
  # PIN-OPEN(#319): domain shrinks to the new grid for tfd and tfb_fpc (with
  # a warning), tfb_spline keeps the input domain
  cell <- run_cell(tfd(x, arg = sub))
  expect_identical(tf_domain(cell$value), c(0, 0.5))
  cell <- run_cell(tfb_spline(x, arg = sub, k = 8, verbose = FALSE))
  expect_identical(tf_domain(cell$value), c(0, 1))
  expect_equal(tf_arg(cell$value), sub)
  cell <- run_cell(tfb_fpc(x, arg = sub))
  expect_identical(tf_domain(cell$value), c(0, 0.5))
  expect_length(cell$warnings, 1)
})

# Length-1 input and single-point functions ------------------------------------

test_that("a single function / a single evaluation", {
  m <- canon_mat()
  cell <- run_cell(canon_construct("tfd", m[1, , drop = FALSE], "matrix"))
  expect_cell_tf(cell, "tfd_reg", 1)
  cell <- run_cell(canon_construct(
    "tfb_spline",
    m[1, , drop = FALSE],
    "matrix"
  ))
  expect_cell_tf(cell, "tfb_spline", 1, names = "1")
  # PIN-CHANGE(#319): uninformative internal error for a single function
  cell <- run_cell(canon_construct("tfb_fpc", m[1, , drop = FALSE], "matrix"))
  expect_cell_error(cell, "result would be too long a vector")
  cell <- run_cell(tfb_fpc(m[1, ], arg = canon_arg))
  expect_cell_error(cell, "result would be too long a vector")

  # a single evaluation without domain: three different errors
  cell <- run_cell(tfd(1))
  expect_cell_error(cell, "Can't infer the `domain` from a single `arg` value")
  cell <- run_cell(tfb_spline(1, verbose = FALSE))
  expect_cell_error(cell, "Contains duplicated values")
  cell <- run_cell(tfb_fpc(1))
  expect_cell_error(cell, "Must have at least 2 cols")
  # ... and with a domain
  cell <- run_cell(tfd(1, arg = 0.5, domain = c(0, 1)))
  expect_cell_tf(cell, "tfd_reg", 1)
  expect_identical(tf_domain(cell$value), c(0, 1))
})

test_that("a function observed at a single point among regular ones", {
  m <- canon_mat()
  d <- mat_to_long(m)
  d <- d[d$id != 2 | d$arg == canon_arg[11], ]
  cell <- run_cell(tfd(d))
  expect_cell_tf(cell, "tfd_irreg", 4, names = as.character(1:4))
  expect_equal(tf_arg(cell$value)[[2]], canon_arg[11])
  # PIN-OPEN(#319): tfb_spline gives an NA entry (fit fails, printed as
  # message), tfb_fpc imputes the function from a single value
  cell <- run_cell(canon_construct("tfb_spline", d))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2, names = as.character(1:4))
  expect_match(cell$messages, "^Error", all = FALSE)
  cell <- run_cell(canon_construct("tfb_fpc", d))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
})

# tf input ------------------------------------------------------------------------

test_that("conversions between tf classes", {
  x <- tfd(canon_mat(), arg = canon_arg)
  xs <- tfb_spline(x, k = 8, verbose = FALSE)
  xf <- tfb_fpc(x)
  # PIN-OPEN(#319): tfd of an unnamed tfb_spline gets the index names that
  # tfb_spline added
  cell <- run_cell(tfd(xs))
  expect_cell_tf(cell, "tfd_reg", 4, names = as.character(1:4))
  cell <- run_cell(tfd(xf))
  expect_cell_tf(cell, "tfd_reg", 4)
  cell <- run_cell(tfb_fpc(xs))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  # PIN-CHANGE(#319): tfb_spline() can't convert a tfb_fpc
  cell <- run_cell(tfb_spline(xf, verbose = FALSE))
  expect_cell_error(cell, "is.list\\(x\\) is not TRUE")

  xs_na <- xs
  xs_na[2] <- NA
  expect_null(unclass(xs_na)[[2]])
  cell <- run_cell(tfd(xs_na))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2, names = as.character(1:4))
  cell <- run_cell(tfb_spline(xs_na, verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_tf(cell, "tfb_spline", 3, names = c("1", "3", "4"))
  xf_na <- xf
  xf_na[2] <- NA
  cell <- run_cell(tfb_fpc(xf_na))
  # PIN-CHANGE(#321)
  expect_cell_error(cell, "completely missing curve")
})

# tf_rebase --------------------------------------------------------------------

test_that("tf_rebase with NA functions", {
  m <- canon_mat(6)
  x <- tfd(m[1:4, ], arg = canon_arg)
  x_na <- x
  x_na[2] <- NA
  x_irr_na <- as.tfd_irreg(x_na)
  fp <- tfb_fpc(tfd(m, arg = canon_arg))
  sp <- tfb_spline(x, k = 8, verbose = FALSE)

  cell <- run_cell(tf_rebase(x_na, fp))
  # PIN-CHANGE(#321): NA function becomes the mean (scores 0), not NA
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  expect_identical(
    unname(unclass(cell$value)[[2]]),
    c(1, rep(0, length(unclass(cell$value)[[2]]) - 1))
  )

  cell <- run_cell(tf_rebase(x_na, sp))
  # PIN-CHANGE(#321): NA only by accident (failing fit, printed as message)
  expect_cell_tf(cell, "tfb_spline", 4, na = 2, names = as.character(1:4))
  expect_match(cell$messages, "NA/NaN/Inf", all = FALSE)

  cell <- run_cell(tf_rebase(x_irr_na, sp))
  # PIN-CHANGE(#321): dropped
  expect_cell_tf(cell, "tfb_spline", 3, names = c("1", "3", "4"))

  cell <- run_cell(tf_rebase(x_na, x))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)

  sp_na <- sp
  sp_na[2] <- NA
  cell <- run_cell(tf_rebase(sp_na, x))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2, names = as.character(1:4))
  cell <- run_cell(tf_rebase(sp_na, fp))
  # PIN-CHANGE(#321)
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))

  # vec_cast(<tfd>, <tfb>) is always lossy (also without NA functions) ...
  for (target in list(sp, fp)) {
    expect_s3_class(
      run_cell(vctrs::vec_cast(x, target))$error,
      "vctrs_error_cast_lossy"
    )
    expect_s3_class(
      run_cell(vctrs::vec_cast(x_na, target))$error,
      "vctrs_error_cast_lossy"
    )
  }
  # ... and goes through tf_rebase() when the loss is allowed:
  cell <- run_cell(vctrs::allow_lossy_cast(vctrs::vec_cast(x_na, sp)))
  # PIN-CHANGE(#321): NA only by accident (failing fit)
  expect_cell_tf(cell, "tfb_spline", 4, na = 2, names = as.character(1:4))
  cell <- run_cell(vctrs::allow_lossy_cast(vctrs::vec_cast(x_na, fp)))
  # PIN-CHANGE(#321): the mean instead of NA
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
})

# Multivariate constructors ----------------------------------------------------

test_that("tf_mv constructors with NA functions", {
  m <- canon_mat()
  a <- array(
    c(m, 2 * m),
    c(4, 21, 2),
    dimnames = list(NULL, NULL, c("x", "y"))
  )
  a_na <- a
  a_na[2, , ] <- NA
  cell <- run_cell(tfd_mv(a_na, arg = canon_arg))
  expect_cell_tf(cell, "tfd_mv", 4, na = 2)
  mv <- cell$value
  expect_identical(
    lapply(tf_components(mv), \(comp) which(is.na(comp))),
    list(x = 2L, y = 2L)
  )

  cell <- run_cell(tfb_mv(mv, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321)
  expect_cell_tf(cell, "tfb_mv", 3, names = c("1", "3", "4"))
  cell <- run_cell(tfb_mv(mv, basis = "fpc"))
  # PIN-CHANGE(#321)
  expect_cell_error(cell, "completely missing curve")
  cell <- run_cell(tfb_mfpc(mv))
  # PIN-OPEN(#321): MFPCA aborts on NA functions like tfb_fpc does today
  expect_cell_error(cell, "Can't compute MFPCA")

  # NA function in only one component
  a_na1 <- a
  a_na1[2, , 1] <- NA
  cell <- run_cell(tfd_mv(a_na1, arg = canon_arg))
  expect_cell_tf(cell, "tfd_mv", 4, na = 2)
  expect_identical(
    lapply(tf_components(cell$value), \(comp) which(is.na(comp))),
    list(x = 2L, y = integer())
  )
  cell <- run_cell(tfb_mv(cell$value, k = 8, verbose = FALSE))
  # PIN-CHANGE(#321): components of different lengths
  expect_cell_error(cell, "All components must have the same length")

  # wide data frame
  d <- mat_to_long(m)
  d$y <- 2 * d$value
  d$value[d$id == 2] <- NA
  d$y[d$id == 2] <- NA
  cell <- run_cell(tfd_mv(d, value = 3:4))
  expect_cell_tf(cell, "tfd_mv", 4, na = 2, names = as.character(1:4))
})

test_that("tf_mv constructors on empty input", {
  expect_cell_tf(run_cell(tfd_mv(list())), "tfd_mv", 0)
  cell <- run_cell(tfd_mv(NULL))
  expect_cell_tf(cell, "tfd_mv", 0)
  expect_match(conditionMessage(cell$warnings[[1]]), "not a recognized class")
  expect_cell_tf(run_cell(tfb_mv(list())), "tfb_mv", 0)
  expect_cell_tf(run_cell(tfb_mv(numeric(0))), "tfb_mv", 0)
  expect_cell_error(
    run_cell(tfb_mfpc(numeric(0))),
    "Can't compute MFPCA on empty input"
  )
})

# Internal re-construction of tfb objects ---------------------------------------

test_that("summaries and arithmetic of tfb with NA functions", {
  x <- tfd(canon_mat(), arg = canon_arg)
  for (family in c("tfb_spline", "tfb_fpc")) {
    xb <- canon_construct(family, x)
    xb[2] <- NA
    # NA functions of tfb are stored as NULL, like for tfd
    expect_null(unclass(xb)[[2]], label = family)
    # arithmetic keeps them
    cell <- run_cell(xb * 2)
    expect_cell_tf(cell, family, 4, na = 2, names = names(xb), info = family)
    # summaries re-fit a tfb() on the summarized evaluations:
    # PIN-CHANGE(#321): the all-NA mean can't be represented and aborts
    cell <- run_cell(mean(xb))
    expect_cell_error(cell, "Must have at least 1 rows", info = family)
    cell <- run_cell(mean(xb, na.rm = TRUE))
    if (family == "tfb_spline") {
      expect_cell_tf(cell, "tfb_spline", 1, info = family)
    } else {
      # (unrelated to #319: the summary of a tfb_fpc is re-fit as an
      # unpenalized spline with k = number of grid points, which aborts)
      expect_cell_error(cell, "too sparse data", info = family)
    }
  }
})

test_that("tf_rebase onto an MFPCA basis keeps NA functions", {
  m <- canon_mat(6)
  a <- array(
    c(m, m^2),
    c(6, 21, 2),
    dimnames = list(NULL, NULL, c("x", "y"))
  )
  fit <- tfb_mfpc(tfd_mv(a, arg = canon_arg))
  a_new <- a[1:3, , , drop = FALSE]
  a_new[2, , ] <- NA
  new <- suppressWarnings(tfd_mv(a_new, arg = canon_arg))
  cell <- run_cell(tf_rebase(new, fit))
  expect_cell_tf(cell, "tfb_mv", 3, na = 2, names = as.character(1:3))
  expect_null(unclass(tf_components(cell$value)$x)[[2]])
})

# Domains inferred from missing values (C3) -------------------------------------

test_that("default domains with NA columns / NA values at the grid ends", {
  m <- canon_mat()
  last_na <- m
  last_na[, 21] <- NA
  first_na <- m
  first_na[, 1] <- NA
  ends_na <- mat_to_long(m)
  ends_na$value[ends_na$arg %in% c(0, 1)] <- NA
  cases <- list(
    last_col = list(last_na, "matrix", c(0, 0.95)),
    first_col = list(first_na, "matrix", c(0.05, 1)),
    both_ends = list(ends_na, "data.frame", c(0.05, 0.95))
  )
  for (nm in names(cases)) {
    input <- cases[[nm]][[1]]
    type <- cases[[nm]][[2]]
    observed <- cases[[nm]][[3]]
    # tfd: range of all supplied args
    cell <- run_cell(canon_construct("tfd", input, type))
    expect_identical(tf_domain(cell$value), c(0, 1), info = nm)
    # tfb: range of the observed args, no warning
    for (family in c("tfb_spline", "tfb_fpc")) {
      info <- paste(family, nm)
      cell <- run_cell(canon_construct(family, input, type))
      expect_equal(tf_domain(cell$value), observed, info = info)
      expect_length(cell$warnings, 0)
    }
  }
})

# Column selection (C4) ---------------------------------------------------------

test_that("tibbles and column selectors", {
  m <- canon_mat()
  d <- mat_to_long(m)
  tb <- tibble::as_tibble(d)
  cell <- run_cell(tfd(tb))
  expect_cell_tf(cell, "tfd_reg", 4, names = as.character(1:4))
  cell <- run_cell(canon_construct("tfb_fpc", tb))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  # PIN-CHANGE(#319): tfb_spline reads the id column with `[ , id]`
  cell <- run_cell(canon_construct("tfb_spline", tb))
  expect_cell_error(cell, "must be the same length as x")

  # PIN-CHANGE(#319): mixed numeric / character selectors fail everywhere
  for (family in canon_families) {
    cell <- run_cell(canon_construct(
      family,
      d,
      id = 1,
      arg = "arg",
      value = "value"
    ))
    expect_cell_error(cell, "undefined columns selected", info = family)
  }
  # reordered numeric selectors
  d2 <- d[, c("value", "id", "arg")]
  cell <- run_cell(tfd(d2, id = 2, arg = 3, value = 1))
  expect_cell_tf(cell, "tfd_reg", 4, names = as.character(1:4))
  expect_equal(unname(canon_evals(cell$value)), m)
  cell <- run_cell(canon_construct("tfb_fpc", d2, id = 2, arg = 3, value = 1))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  # PIN-CHANGE(#319)
  cell <- run_cell(canon_construct(
    "tfb_spline",
    d2,
    id = 2,
    arg = 3,
    value = 1
  ))
  expect_cell_error(cell, "must be the same length as x")
})

# Unsorted long data (C5) -------------------------------------------------------

test_that("fits don't depend on the row order of long data", {
  a6 <- seq(0, 1, by = 0.2)
  perm <- c(6, 1, 4, 2, 5, 3)
  # value = id * arg, rows within each id in permuted arg order
  d <- data.frame(
    id = rep(1:3, each = 6),
    arg = rep(a6[perm], 3),
    value = rep(a6[perm], 3) * rep(1:3, each = 6)
  )
  sorted <- d[order(d$id, d$arg), ]
  fit_at_0 <- function(x) unname(unlist(tf_evaluate(x, arg = 0)))
  for (penalized in c(TRUE, FALSE)) {
    for (global in c(FALSE, TRUE)) {
      if (!penalized && global) {
        next
      }
      info <- paste("penalized", penalized, "global", global)
      f <- function(data) {
        tfb_spline(
          data,
          k = 4,
          penalized = penalized,
          global = global,
          verbose = FALSE
        )
      }
      perm_fit <- run_cell(f(d))$value
      sorted_fit <- run_cell(f(sorted))$value
      expect_equal(
        fit_at_0(sorted_fit),
        c(0, 0, 0),
        tolerance = 1e-6,
        info = info
      )
      if (!penalized) {
        # PIN-CHANGE(#319): wrong values for unsorted input (basis rows
        # sorted, responses in input order)
        expect_equal(
          round(fit_at_0(perm_fit), 3),
          c(0.892, 1.783, 2.675),
          info = info
        )
      } else {
        expect_equal(
          fit_at_0(perm_fit),
          fit_at_0(sorted_fit),
          tolerance = 1e-6,
          info = info
        )
      }
    }
  }
  for (family in c("tfd", "tfb_fpc")) {
    expect_equal(
      canon_evals(canon_construct(family, d)),
      canon_evals(canon_construct(family, sorted)),
      info = family
    )
  }
})

# Custom FPC methods (C6) -------------------------------------------------------

# a method following the documented pattern (data -> tfd -> matrix) whose
# single "score" is the mean level of each curve
fpc_level_method <- function(data, arg, ...) {
  mat <- as.matrix(tfd(data))
  list(
    mu = rep(0, length(arg)),
    efunctions = matrix(1, length(arg), 1),
    scores = matrix(rowMeans(mat), ncol = 1),
    npc = 1,
    evalues = 1
  )
}

test_that("custom tfb_fpc methods: scores and ids", {
  levels_mat <- matrix(rep(1:4, each = 21), 4, 21)
  d <- mat_to_long(levels_mat, ids = c("d", "b", "c", "a"))
  cell <- run_cell(tfb_fpc(d, method = fpc_level_method))
  # PIN-CHANGE(#319): labels are sorted, score rows are in order of
  # appearance, so the scores are attached to the wrong curves: the true
  # levels are d < b < c < a
  expect_cell_tf(cell, "tfb_fpc", 4, names = c("a", "b", "c", "d"))
  expect_identical(names(sort(tf_fmean(cell$value))), c("a", "b", "c", "d"))
  # with a missing curve in the middle
  d$value[d$id == "b"] <- NA
  cell <- run_cell(tfb_fpc(d, method = fpc_level_method))
  expect_cell_tf(cell, "tfb_fpc", 3, names = c("a", "c", "d"))
  # PIN-CHANGE(#319): true order d < c < a
  expect_identical(names(sort(tf_fmean(cell$value))), c("a", "c", "d"))
})

# Signatures (C10) ----------------------------------------------------------------

test_that("tfb_fpc.tf with an explicit domain", {
  x <- tfd(canon_mat(), arg = canon_arg)
  # PIN-CHANGE(#319)
  cell <- run_cell(tfb_fpc(x, domain = c(0, 1)))
  expect_cell_error(cell, "matched by multiple actual arguments")
})

# Further input shapes (C11) ----------------------------------------------------

test_that("logical NA input and zero-column matrices", {
  cell <- run_cell(tfd(NA))
  expect_cell_tf(cell, "tfd_reg", 1, na = 1)
  cell <- run_cell(tfd(matrix(NA, 2, 5)))
  expect_cell_tf(cell, "tfd_reg", 2, na = 1:2)
  expect_equal(tf_arg(cell$value), 1:5)
  # PIN-CHANGE(#319): logical NA is "not a recognized class" for tfb
  cell <- run_cell(tfb_spline(NA))
  expect_cell_tf(cell, "tfb_spline", 0)
  cell <- run_cell(tfb_fpc(NA))
  expect_cell_tf(cell, "tfb_fpc", 0)
  for (family in c("tfb_spline", "tfb_fpc")) {
    # PIN-CHANGE(#321)
    cell <- run_cell(canon_construct(family, matrix(NA, 2, 5)))
    expect_cell_error(cell, "Must have at least 1 rows", info = family)
  }
  d <- mat_to_long(canon_mat(2))
  d$value <- NA
  cell <- run_cell(tfd(d))
  expect_cell_tf(cell, "tfd_reg", 2, na = 1:2, names = c("1", "2"))
  for (family in c("tfb_spline", "tfb_fpc")) {
    # PIN-CHANGE(#321)
    cell <- run_cell(canon_construct(family, d))
    expect_cell_error(cell, "Must have at least 1 rows", info = family)
  }
  # 2 x 0 matrix: tfd gives a length-0 prototype
  cell <- run_cell(tfd(matrix(numeric(), 2, 0)))
  expect_cell_tf(cell, "tfd_reg", 0)
  for (family in c("tfb_spline", "tfb_fpc")) {
    # PIN-CHANGE(#319)
    cell <- run_cell(canon_construct(family, matrix(numeric(), 2, 0)))
    expect_cell_error(cell, "Must have at least 1 rows", info = family)
  }
})

test_that("non-finite values", {
  m <- canon_mat()
  m_inf <- m
  m_inf[1, 3] <- Inf
  m_nan <- m
  m_nan[1, 3] <- NaN
  # Inf: stored by tfd, NA fit for tfb_spline, error for tfb_fpc
  cell <- run_cell(canon_construct("tfd", m_inf, "matrix"))
  expect_cell_tf(cell, "tfd_reg", 4)
  expect_identical(tf_evaluations(cell$value)[[1]][3], Inf)
  cell <- run_cell(canon_construct("tfb_spline", m_inf, "matrix"))
  # PIN-CHANGE(#321): failing fit gives an NA entry and a printed message
  expect_cell_tf(cell, "tfb_spline", 4, na = 1, names = as.character(1:4))
  expect_match(cell$messages, "NA/NaN/Inf", all = FALSE)
  cell <- run_cell(canon_construct("tfb_fpc", m_inf, "matrix"))
  expect_cell_error(cell, "infinite or missing values")
  # NaN counts as missing
  cell <- run_cell(canon_construct("tfd", m_nan, "matrix"))
  expect_cell_tf(cell, "tfd_irreg", 4)
  expect_length(tf_arg(cell$value)[[1]], 20)
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, m_nan, "matrix"))
    expect_length(cell$value, 4)
    expect_false(any(is.na(cell$value)), info = family)
  }
})

test_that("more list shapes", {
  m <- canon_mat()
  l <- lapply(1:4, \(i) m[i, ])
  cell <- run_cell(tfd(list(NULL)))
  expect_cell_tf(cell, "tfd_reg", 1, na = 1)
  # PIN-CHANGE(#319)
  cell <- run_cell(tfb_spline(list(NULL), verbose = FALSE))
  expect_cell_error(cell, "cannot be formatted into dimension 2")

  # equal-length entries with a list of (identical) grids
  cell <- run_cell(tfd(l, arg = rep(list(canon_arg), 4)))
  expect_cell_tf(cell, "tfd_reg", 4)
  # PIN-CHANGE(#319)
  cell <- run_cell(tfb_spline(l, arg = rep(list(canon_arg), 4), k = 8))
  expect_cell_error(cell, "Must be of type 'numeric', not 'list'")

  # lists of 2-column matrices
  lm <- lapply(1:4, \(i) cbind(canon_arg, m[i, ]))
  cell <- run_cell(tfd(lm))
  expect_cell_tf(cell, "tfd_reg", 4)
  expect_equal(unname(canon_evals(cell$value)), m)
  # PIN-CHANGE(#319): treated as a matrix of 2 columns
  cell <- run_cell(tfb_spline(lm, k = 8, verbose = FALSE))
  expect_cell_error(cell, "insufficient unique values")

  # names NA / ""
  ln <- setNames(l, c("a", NA, "b", ""))
  cell <- run_cell(tfd(ln, arg = canon_arg))
  expect_identical(names(cell$value), c("a", "...2", "b", "...4"))
  cell <- run_cell(canon_construct("tfb_spline", ln, "list"))
  # PIN-CHANGE(#319): NA becomes "NA" and "" survives
  expect_identical(names(cell$value), c("a", "NA", "b", ""))
})

test_that("tfb_spline fitting modes and families with an NA function", {
  m <- na_rows(canon_mat(), 2)
  modes <- list(
    unpenalized = list(penalized = FALSE),
    global = list(global = TRUE),
    poisson = list(family = poisson())
  )
  for (nm in names(modes)) {
    data <- if (nm == "poisson") abs(round(10 * m)) else m
    ref_data <- data[-2, ]
    args <- c(list(arg = canon_arg, k = 8, verbose = FALSE), modes[[nm]])
    cell <- run_cell(do.call(tfb_spline, c(list(data), args)))
    ref <- suppressWarnings(do.call(tfb_spline, c(list(ref_data), args)))
    # PIN-CHANGE(#321)
    expect_cell_tf(cell, "tfb_spline", 3, names = c("1", "3", "4"), info = nm)
    expect_equal(
      unname(unclass(cell$value)),
      unname(unclass(ref)),
      tolerance = 1e-6,
      info = nm
    )
  }
})

test_that("tfb_fpc with fewer than 2 usable curves", {
  m <- canon_mat()
  # PIN-CHANGE(#321): internal error
  cell <- run_cell(canon_construct("tfb_fpc", na_rows(m, 2:4), "matrix"))
  expect_cell_error(cell, "result would be too long a vector")
  # identical curves: no centered variation
  cell <- run_cell(canon_construct("tfb_fpc", m[c(1, 1, 1), ], "matrix"))
  # PIN-CHANGE(#319)
  expect_cell_error(cell, "result would be too long a vector")
})

# Unused factor levels (C13) ----------------------------------------------------

test_that("tfb_fpc with unused id factor levels: two data shapes", {
  m <- canon_mat()
  d1 <- mat_to_long(
    m[1:2, ],
    ids = factor(c("b", "a"), levels = c("a", "b", "c"))
  )
  d2 <- mat_to_long(
    m[1:3, ],
    ids = factor(c("x", "y", "x2"), levels = c("x", "x2", "y", "zz"))
  )
  # PIN-CHANGE(#319)
  expect_cell_error(run_cell(tfb_fpc(d1)), "dim\\(X\\) must have a positive")
  cell <- run_cell(tfb_fpc(d2))
  # PIN-CHANGE(#319): unused level gets an imputed function, sorted levels
  expect_cell_tf(cell, "tfb_fpc", 4, names = c("x", "x2", "y", "zz"))
  for (family in c("tfd", "tfb_spline")) {
    cell <- run_cell(canon_construct(family, d1))
    expect_identical(names(cell$value), c("b", "a"), info = family)
    cell <- run_cell(canon_construct(family, d2))
    expect_identical(names(cell$value), c("x", "y", "x2"), info = family)
  }
})

# Several NA functions and multivariate masks -----------------------------------

test_that("several non-adjacent NA functions", {
  m <- na_rows(canon_mat(6), c(1, 3, 6))
  kept <- c(2, 4, 5)
  for (type in c("matrix", "data.frame")) {
    cell <- run_cell(canon_construct("tfd", canon_input(type, m), type))
    expect_identical(which(unname(is.na(cell$value))), c(1L, 3L, 6L))
    for (family in c("tfb_spline", "tfb_fpc")) {
      info <- paste(family, type)
      cell <- run_cell(canon_construct(family, canon_input(type, m), type))
      ref <- canon_construct(family, canon_input(type, m[kept, ]), type)
      if (family == "tfb_fpc" && type == "matrix") {
        # PIN-CHANGE(#321): imputed
        expect_length(cell$value, 6)
        expect_false(any(is.na(cell$value)), info = info)
        next
      }
      # PIN-CHANGE(#321): dropped
      expect_length(cell$value, 3)
      expect_equal(
        unname(canon_evals(cell$value)),
        unname(canon_evals(ref)),
        tolerance = 1e-6,
        info = info
      )
    }
  }
})

test_that("tf_mv with staggered component masks", {
  m <- canon_mat(6)
  a <- array(
    c(m, m^2),
    c(6, 21, 2),
    dimnames = list(NULL, NULL, c("x", "y"))
  )
  a[2, , 1] <- NA
  a[4, , 2] <- NA
  mv <- suppressWarnings(tfd_mv(a, arg = canon_arg))
  expect_identical(which(is.na(mv)), c(2L, 4L))
  # PIN-CHANGE(#321): components of different lengths (and names)
  cell <- run_cell(tfb_mv(mv, k = 8, verbose = FALSE))
  expect_cell_error(cell, "identical curve names")
  # PIN-OPEN(#321)
  cell <- run_cell(tfb_mfpc(mv))
  expect_cell_error(cell, "completely missing curve")
})

test_that("tfb_mfpc objects with NA curves", {
  m <- canon_mat(6)
  a <- array(
    c(m, m^2),
    c(6, 21, 2),
    dimnames = list(NULL, NULL, c("x", "y"))
  )
  fit <- tfb_mfpc(tfd_mv(a, arg = canon_arg))
  # assigning NA demotes to a plain tfb_mv
  fit_na <- fit
  fit_na[2] <- NA
  expect_false(is_tfb_mfpc(fit_na))
  expect_identical(unname(which(is.na(fit_na))), 2L)
  # rescoring keeps the joint spec and the NA curve
  new <- a[1:3, , , drop = FALSE]
  new[2, , ] <- NA
  mf_na <- tf_rebase(suppressWarnings(tfd_mv(new, arg = canon_arg)), fit)
  expect_true(is_tfb_mfpc(mf_na))
  expect_identical(unname(which(is.na(mf_na))), 2L)
  # PIN-CHANGE(#321): demotion of a tfb_mfpc with NULL coefficients fails
  expect_cell_error(run_cell(mf_na * 2), "'names' attribute")
  # PIN-CHANGE(#321): an all-NA batch can't be rescored
  all_na <- suppressWarnings(tfd_mv(a[1:2, , ] * NA, arg = canon_arg))
  expect_cell_error(run_cell(tf_rebase(all_na, fit)), "missing value where")
})

test_that("tf_rebase of all-NA input", {
  m <- canon_mat(6)
  x <- tfd(m, arg = canon_arg)
  all_na <- x[1:2]
  all_na[1:2] <- NA
  sp <- tfb_spline(x, k = 8, verbose = FALSE)
  fp <- tfb_fpc(x)
  # PIN-CHANGE(#321): NA by accident (failing fits, printed messages)
  cell <- run_cell(tf_rebase(all_na, sp))
  expect_cell_tf(cell, "tfb_spline", 2, na = 1:2, names = c("1", "2"))
  expect_match(cell$messages, "NA/NaN/Inf", all = FALSE)
  # PIN-CHANGE(#321)
  cell <- run_cell(tf_rebase(all_na, fp))
  expect_cell_error(cell, "missing value where")
})

# C15: names of list input. Target (#319): names always from `data`, never
# from `arg`, repaired like tfd() (vctrs "unique"), unnamed stays unnamed, no
# function is dropped because of its name.
test_that("names of list input: from data or from arg (C15)", {
  m <- canon_mat(4)
  l <- lapply(1:4, \(i) m[i, ])
  nm_pats <- list(
    null = NULL,
    ordinary = c("a", "b", "c", "d"),
    blank = c("a", "", "c", "d"),
    na = c("a", NA, "c", "d"),
    dup = c("a", "a", "c", "d"),
    numeric = c("1", "10", "2.5", "3")
  )
  tfd_names <- list(
    null = NULL,
    ordinary = c("a", "b", "c", "d"),
    blank = c("a", "...2", "c", "d"),
    na = c("a", "...2", "c", "d"),
    dup = c("a...1", "a...2", "c", "d"),
    numeric = c("1", "10", "2.5", "3")
  )
  # PIN-CHANGE(#319): tfb_spline repairs names differently on the
  # equal-length and the irregular path
  spl_eq_names <- list(
    null = c("1", "2", "3", "4"),
    ordinary = c("a", "b", "c", "d"),
    blank = c("a", "", "c", "d"),
    na = c("a", "NA", "c", "d"),
    dup = c("a", "a.1", "c", "d"),
    numeric = c("1", "10", "2.5", "3")
  )
  for (p in names(nm_pats)) {
    info <- paste("names:", p)
    ld <- l
    names(ld) <- nm_pats[[p]]
    ai <- rep(list(canon_arg), 4)
    li <- ld
    li[[3]] <- li[[3]][1:15]
    ai[[3]] <- canon_arg[1:15]
    # names on data, shared grid
    x <- suppressMessages(tfd(ld, arg = canon_arg))
    expect_identical(names(x), tfd_names[[p]], info = info)
    x <- suppressMessages(tfb_spline(
      ld,
      arg = canon_arg,
      k = 8,
      verbose = FALSE
    ))
    expect_identical(names(x), spl_eq_names[[p]], info = info)
    # names on data, irregular
    x <- suppressMessages(tfd(li, arg = ai))
    expect_identical(names(x), tfd_names[[p]], info = info)
    x <- suppressMessages(tfb_spline(li, arg = ai, k = 8, verbose = FALSE))
    # PIN-CHANGE(#319): irregular path ignores the names of `data`
    expect_identical(names(x), c("1", "2", "3", "4"), info = info)
    # names on arg
    la <- rep(list(canon_arg), 4)
    names(la) <- nm_pats[[p]]
    x <- tfd(l, arg = la)
    expect_null(names(x), info = info)
    # PIN-CHANGE(#319): a list of equal-length grids errors for tfb_spline
    expect_cell_error(
      run_cell(tfb_spline(l, arg = la, k = 8, verbose = FALSE)),
      "Must be of type 'numeric', not 'list'",
      info = info
    )
    ai_named <- ai
    names(ai_named) <- nm_pats[[p]]
    li_unnamed <- unname(li)
    x <- suppressMessages(
      tfb_spline(li_unnamed, arg = ai_named, k = 8, verbose = FALSE)
    )
    # PIN-CHANGE(#319): irregular tfb_spline takes names from `arg` and drops
    # curves whose `arg` name is NA
    spl_arg_names <- spl_eq_names[[p]]
    spl_arg_names[spl_arg_names == ""] <- "...2"
    if (p == "na") spl_arg_names <- c("a", "c", "d")
    expect_identical(names(x), spl_arg_names, info = info)
    # with an empty curve
    le <- ld
    le[[2]] <- numeric(0)
    ae <- rep(list(canon_arg), 4)
    ae[[2]] <- numeric(0)
    x <- suppressMessages(suppressWarnings(tfd(le, arg = ae)))
    expect_identical(names(x), tfd_names[[p]], info = info)
    expect_identical(unname(which(is.na(x))), 2L, info = info)
    x <- suppressMessages(tfb_spline(le, arg = ae, k = 8, verbose = FALSE))
    # PIN-CHANGE(#319): names from positions, not from `data`
    # (PIN-CHANGE(#321): the empty curve is dropped)
    expect_identical(names(x), c("1", "3", "4"), info = info)
  }
})
