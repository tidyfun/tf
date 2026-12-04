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
  # NA functions keep their position (#321; was: "drop" for tfb_spline,
  # "impute" / "drop" / "prototype" / "error" for tfb_fpc from matrix /
  # data.frame / list / tfd input)
  tfb_spline = c(
    matrix = "keep_fit",
    data.frame = "keep_fit",
    list = "keep_fit",
    tfd_reg = "keep_fit",
    tfd_irreg = "keep_fit"
  ),
  tfb_fpc = c(
    matrix = "keep_fit",
    data.frame = "keep_fit",
    list = "keep_fit",
    tfd_reg = "keep_fit",
    tfd_irreg = "keep_fit"
  )
)

# names of the result when the NA function is dropped
na_fn_drop_names <- function(family, type, kept) {
  # unnamed input stays unnamed (was: tfb_spline invented index names, #319)
  if (type == "data.frame") {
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
          # raw input warns, tf input with NA functions doesn't (D2; was:
          # tfd(<tf>) warned, too)
          expect_identical(
            "tf_na_entries_created" %in% cell_warning_classes(cell),
            !type %in% c("tfd_reg", "tfd_irreg"),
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
        if (outcome == "keep_fit") {
          nms <- if (type == "data.frame") as.character(1:4)
          expect_cell_tf(cell, cls, 4, na = pos, names = nms, info = info)
          # warning about NA functions only for raw input (D2)
          expect_identical(
            "tf_na_entries_created" %in% cell_warning_classes(cell),
            !startsWith(type, "tfd"),
            info = info
          )
          # non-NA entries identical to a fit on the observed functions only
          ref <- canon_construct(family, canon_input(type, m[kept, ]), type)
          expect_equal(
            unname(canon_evals(cell$value)[kept, ]),
            unname(canon_evals(ref)),
            tolerance = 1e-6,
            info = info
          )
          expect_true(all(is.na(canon_evals(cell$value)[pos, ])), info = info)
        }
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
  # the NA row stays in place (was: error, names of all rows set on the 3
  # fitted functions, #319/#321)
  expect_cell_tf(cell, "tfb_spline", 4, na = 2, names = c("d", "b", "c", "a"))
  cell <- run_cell(canon_construct("tfb_fpc", m, "matrix"))
  # NA in place (was: imputed, #321)
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2, names = c("d", "b", "c", "a"))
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
    # NA in place (was: error "must have the same type", #319/#321)
    expect_cell_tf(cell, "tfb_spline", 4, na = 2, info = info)
  }
  # list of (arg, value) data frames with a NULL entry
  ldf <- lapply(1:4, \(i) data.frame(arg = canon_arg, value = m[i, ]))
  ldf[2] <- list(NULL)
  cell <- run_cell(tfd(ldf))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)
  cell <- run_cell(tfb_spline(ldf, k = 8, verbose = FALSE))
  # NA in place (was: error "cannot be formatted", #319/#321)
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)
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
  # NA functions in place in all families, also through tfb() and for
  # factor or character ids (was: dropped by tfb_spline; kept and imputed by
  # tfb_fpc for a factor id, dropped for a character id, #321)
  cell <- run_cell(tfb_spline(long, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 4, na = 3, names = letters[1:4])
  cell <- run_cell(tfb(long, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 4, na = 3, names = letters[1:4])
  cell <- run_cell(tfb_fpc(long))
  expect_s3_class(long$id, "factor")
  expect_cell_tf(cell, "tfb_fpc", 4, na = 3, names = letters[1:4])
  long$id <- as.character(long$id)
  cell <- run_cell(tfb_fpc(long))
  expect_cell_tf(cell, "tfb_fpc", 4, na = 3, names = letters[1:4])
})

test_that("tfb() wrapper keeps NA functions like its backends", {
  x <- suppressWarnings(tfd(na_rows(canon_mat(), 2), arg = canon_arg))
  # (was: dropped by tfb_spline, error for tfb_fpc, #321)
  cell <- run_cell(tfb(x, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)
  cell <- run_cell(tfb(x, basis = "fpc"))
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2)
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
    # (D2: not for tf input; was: also for tf input)
    expect_identical(
      "tf_na_entries_created" %in% cell_warning_classes(cell),
      !type %in% c("tfd_reg", "tfd_irreg"),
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
    # D4: a vector of 2 NA functions in a basis on the supplied grid
    # (was: internal error "Must have at least 1 rows", #321)
    if (type == "tfd_irreg") {
      # (an all-NA tfd_irreg has no grid left to set up a basis on)
      expect_cell_error(cell, "no spline basis can be set up", info = info)
      next
    }
    nms <- if (type == "data.frame") c("1", "2")
    expect_cell_tf(cell, "tfb_spline", 2, na = 1:2, names = nms, info = info)
    expect_equal(tf_arg(cell$value), canon_arg, info = info)
  }

  # D4: tfb_fpc can't estimate FPCs without data (was: internal errors or
  # "completely missing curve", #321)
  for (type in canon_input_types) {
    cell <- run_cell(canon_construct("tfb_fpc", canon_input(type, m), type))
    expect_cell_error(
      cell,
      "contains no observed values",
      info = paste("tfb_fpc", type)
    )
    expect_s3_class(cell$error, "tf_error_no_observed_values")
  }

  # numeric vector
  cell <- run_cell(tfd(rep(NA_real_, 5)))
  expect_cell_tf(cell, "tfd_reg", 1, na = 1)
  cell <- run_cell(tfb_spline(rep(NA_real_, 5), verbose = FALSE))
  # D4 (was: error, #321)
  expect_cell_tf(cell, "tfb_spline", 1, na = 1)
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
      # length-0 prototypes, like tfd()
      # (was: error "Must have at least 1 rows", #319)
      expect_cell_tf(cell, family, 0, info = info)
      expect_length(cell$warnings, 0)
    }
  }

  # unsupported / NULL input: prototypes, with a warning (spline) or a
  # message (fpc)
  for (input in list(NULL, "a")) {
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
  # an empty list is valid empty input: no warning
  cell <- run_cell(tfb_spline(list()))
  expect_cell_tf(cell, "tfb_spline", 0)
  expect_length(cell$warnings, 0)
  cell <- run_cell(tfb_fpc(list()))
  expect_cell_tf(cell, "tfb_fpc", 0)
  expect_length(cell$messages, 0)
  # empty tfb prototypes have no grid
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

  # re-fitting an empty tfb_spline (was: error "is.list", #319)
  cell <- run_cell(tfb_spline(tfb()))
  expect_cell_tf(cell, "tfb_spline", 0)
})

test_that("empty input of length 0 with `arg` (#323)", {
  # like tfd(matrix(numeric(), 0, 3), arg = 1:3)
  # (was: errors "must have same length" / "length(arg) == ncol(x)", #323)
  cell <- run_cell(tfd(numeric(0), arg = 1:3))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), 1:3)
  expect_equal(tf_domain(cell$value), c(1, 3))
  cell <- run_cell(tfb_fpc(numeric(0), arg = 1:3))
  expect_cell_tf(cell, "tfb_fpc", 0)
  cell <- run_cell(tfb_spline(numeric(0), arg = 1:3, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 0)
})

test_that("grid normalization of empty input depends on the entry point (#323)", {
  # sorted & unique:
  cell <- run_cell(tfd(matrix(numeric(), 0, 3), arg = c(2, 1, 1)))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), c(1, 2))
  # the same for the tf method (was: error "Must be sorted", #323)
  cell <- run_cell(tfd(tfd(), arg = c(2, 1, 1)))
  expect_cell_tf(cell, "tfd_reg", 0)
  expect_equal(tf_arg(cell$value), c(1, 2))
  # non-finite values dropped:
  cell <- run_cell(tfd(NULL, arg = c(0, NA, 1)))
  expect_equal(tf_arg(cell$value), c(0, 1))
  # an empty list uses the union of all grids (was: only arg[[1]], #323) ...
  cell <- run_cell(tfd(list(), arg = list(c(2, 1), c(3, 4))))
  expect_equal(tf_arg(cell$value), 1:4)
  expect_identical(tf_domain(cell$value), c(1, 4))
  # ... like a list of empty vectors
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
    # ids in order of appearance, unused factor levels ignored, like tfd()
    # (was: sorted ids, unused level "z" as an imputed function, #319)
    expect_cell_tf(cell, "tfb_fpc", 4, names = appearance, info = info)
    # values belong to the right ids (same fit as for ids 1:4 in this order):
    ref <- canon_evals(tfb_fpc(mat_to_long(m)))
    expect_equal(
      unname(canon_evals(cell$value)),
      unname(ref),
      tolerance = 1e-6,
      info = info
    )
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
  # order of first appearance (was: sorted ids, #319)
  expect_cell_tf(cell, "tfb_fpc", 4, names = first_seen)
  expect_equal(
    canon_evals(cell$value),
    canon_evals(tfb_fpc(d))[first_seen, ],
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
  # (was: error "undefined columns selected", #319)
  expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))
})

test_that("names from matrices, lists and tf objects", {
  m <- canon_mat()
  l <- lapply(1:4, \(i) m[i, ])
  x <- tfd(m, arg = canon_arg)
  # unnamed input:
  # stays unnamed in all families (D3; was: tfb_spline named by index, #319)
  for (input in list(matrix = m, list = l, tfd = x)) {
    cell <- run_cell(canon_construct("tfd", input, class(input)[1]))
    expect_null(names(cell$value))
    cell <- run_cell(canon_construct("tfb_spline", input, class(input)[1]))
    expect_null(names(cell$value))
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
      info <- paste(family, class(input)[1])
      cell <- run_cell(canon_construct(family, input, class(input)[1]))
      expect_identical(names(cell$value), nms, info = info)
    }
  }
})

test_that("duplicated and missing rownames", {
  m <- canon_mat()
  rownames(m) <- c("a", "a", "b", "b")
  # one repair rule in all families (was: three different repairs, #319:
  # tfb_spline "a", "a.1", ..., tfb_fpc kept the duplicates)
  for (family in canon_families) {
    cell <- run_cell(suppressMessages(canon_construct(family, m, "matrix")))
    expect_identical(
      names(cell$value),
      c("a...1", "a...2", "b...3", "b...4"),
      info = family
    )
  }

  rownames(m) <- c("a", NA, "b", "")
  # repaired (was: internal errors in all families, #319)
  for (family in canon_families) {
    cell <- run_cell(suppressMessages(canon_construct(family, m, "matrix")))
    expect_identical(
      names(cell$value),
      c("a", "...2", "b", "...4"),
      info = family
    )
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
    # D1: tfb_spline smooths over replicated (id, arg) rows, which can be
    # legitimate for a smoother
    cell <- run_cell(canon_construct("tfb_spline", input))
    expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))
    # aborts like tfd() (D1; was: silently kept one value per cell, #319)
    cell <- run_cell(canon_construct("tfb_fpc", input))
    expect_cell_error(cell, "<tfb_fpc> from `data`: duplicated \\(id, arg\\)")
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

  # all families abort (D1; was: tfd aborted, the tfb families silently fit
  # two values at one arg and shrank the domain, #319)
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, m, "matrix", arg = dup_arg))
    expect_cell_error(cell, "`arg` contains duplicated values", info = family)
    expect_s3_class(cell$error, "tf_error_duplicated_arg")
  }

  # all abort (was: tfb_spline silently dropped the column, #319)
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, m, "matrix", arg = na_arg))
    expect_cell_error(cell, "Contains missing values", info = family)
  }

  # all abort with the same message (was: three different messages, #319)
  for (family in canon_families) {
    cell <- run_cell(canon_construct(family, m, "matrix", arg = inf_arg))
    expect_cell_error(cell, "must be finite and not missing", info = family)
  }
})

test_that("non-finite args and non-numeric values in long data", {
  d <- mat_to_long(canon_mat())
  d_inf <- rbind(d[-21, ], data.frame(id = 1, arg = Inf, value = 1))
  cell <- run_cell(tfd(d_inf))
  expect_cell_error(cell, "must be finite and not missing")
  # same message for all families (was: three different ones, #319)
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, d_inf))
    expect_cell_error(cell, "must be finite and not missing", info = family)
  }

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
    # D5: tfb_fpc resets a wider domain to the range of the data with a
    # warning and aborts for a narrower one, like the others
    # (was: reset with a warning also for a narrower one, #319)
    info <- paste("tfb_fpc", type)
    cell <- run_cell(canon_construct("tfb_fpc", input, type, domain = c(-1, 2)))
    expect_identical(tf_domain(cell$value), c(0, 1), info = info)
    expect_match(
      conditionMessage(cell$warnings[[1]]),
      "can't be larger than observed arg-range",
      info = info
    )
    cell <- run_cell(canon_construct(
      "tfb_fpc",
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
})

test_that("domain of tf input re-evaluated on a sub-grid", {
  x <- tfd(canon_mat(), arg = canon_arg)
  sub <- canon_arg[1:11]
  # tfd shrinks the domain to the new grid (as on main), tfb_spline keeps
  # it; tfb_fpc can't extrapolate and uses the new grid's range, without a
  # warning (D5, was: with a warning)
  cell <- run_cell(tfd(x, arg = sub))
  expect_identical(tf_domain(cell$value), c(0, 0.5))
  cell <- run_cell(tfb_spline(x, arg = sub, k = 8, verbose = FALSE))
  expect_identical(tf_domain(cell$value), c(0, 1))
  expect_equal(tf_arg(cell$value), sub)
  cell <- run_cell(tfb_fpc(x, arg = sub))
  expect_identical(tf_domain(cell$value), c(0, 0.5))
  expect_length(cell$warnings, 0)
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
  expect_cell_tf(cell, "tfb_spline", 1)
  # informative error (was: internal error "result would be too long a
  # vector", #319)
  cell <- run_cell(canon_construct("tfb_fpc", m[1, , drop = FALSE], "matrix"))
  expect_cell_error(cell, "fewer than 2 functions")
  cell <- run_cell(tfb_fpc(m[1, ], arg = canon_arg))
  expect_cell_error(cell, "fewer than 2 functions")

  # a single evaluation without domain (was: three different errors, #319)
  cell <- run_cell(tfd(1))
  expect_cell_error(cell, "Can't infer the `domain` from a single `arg` value")
  cell <- run_cell(tfb_spline(1, verbose = FALSE))
  expect_cell_error(cell, "Can't infer the `domain` from a single `arg` value")
  cell <- run_cell(tfb_fpc(1))
  expect_cell_error(cell, "single `arg` value")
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
  # D7: tfb_spline gives an NA entry with a classed warning (was: printed
  # "Error" message, #319/#321); tfb_fpc imputes the function from a single
  # value
  cell <- run_cell(canon_construct("tfb_spline", d))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2, names = as.character(1:4))
  expect_true("tf_warning_fit_failed" %in% cell_warning_classes(cell))
  expect_length(cell$messages, 0)
  cell <- run_cell(canon_construct("tfb_fpc", d))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
})

# tf input ------------------------------------------------------------------------

test_that("conversions between tf classes", {
  x <- tfd(canon_mat(), arg = canon_arg)
  xs <- tfb_spline(x, k = 8, verbose = FALSE)
  xf <- tfb_fpc(x)
  # unnamed input stays unnamed (was: tfb_spline added index names, #319)
  cell <- run_cell(tfd(xs))
  expect_cell_tf(cell, "tfd_reg", 4)
  cell <- run_cell(tfd(xf))
  expect_cell_tf(cell, "tfd_reg", 4)
  cell <- run_cell(tfb_fpc(xs))
  expect_cell_tf(cell, "tfb_fpc", 4)
  # (was: error "is.list(x) is not TRUE", #319)
  cell <- run_cell(tfb_spline(xf, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 4)
  expect_equal(canon_evals(cell$value), canon_evals(xf), tolerance = 0.01)

  xs_na <- xs
  xs_na[2] <- NA
  expect_null(unclass(xs_na)[[2]])
  cell <- run_cell(tfd(xs_na))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)
  cell <- run_cell(tfb_spline(xs_na, verbose = FALSE))
  # NA in place, no warning for tf input (was: dropped, #321)
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)
  expect_length(cell$warnings, 0)
  xf_na <- xf
  xf_na[2] <- NA
  cell <- run_cell(tfb_fpc(xf_na))
  # NA in place (was: error "completely missing curve", #321)
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2)
  expect_length(cell$warnings, 0)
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

  # NA functions stay NA, in place, without messages or warnings
  # (was: the mean (scores 0) for tfb_fpc, NA by accident with a printed
  # message for tfb_spline, dropped for irregular input, #321)
  cell <- run_cell(tf_rebase(x_na, fp))
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2)
  cell <- run_cell(tf_rebase(x_na, sp))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)
  expect_length(cell$messages, 0)
  expect_length(cell$warnings, 0)
  cell <- run_cell(tf_rebase(x_irr_na, sp))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)

  cell <- run_cell(tf_rebase(x_na, x))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)

  sp_na <- sp
  sp_na[2] <- NA
  cell <- run_cell(tf_rebase(sp_na, x))
  expect_cell_tf(cell, "tfd_reg", 4, na = 2)
  cell <- run_cell(tf_rebase(sp_na, fp))
  # (was: the mean instead of NA, #321)
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2)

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
  # (was: NA only by accident for tfb_spline, the mean for tfb_fpc, #321)
  cell <- run_cell(vctrs::allow_lossy_cast(vctrs::vec_cast(x_na, sp)))
  expect_cell_tf(cell, "tfb_spline", 4, na = 2)
  cell <- run_cell(vctrs::allow_lossy_cast(vctrs::vec_cast(x_na, fp)))
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2)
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

  # NA functions in place (was: dropped by tfb_mv(), errors for
  # tfb_mv(basis = "fpc") and tfb_mfpc(), #321)
  cell <- run_cell(tfb_mv(mv, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_mv", 4, na = 2)
  cell <- run_cell(tfb_mv(mv, basis = "fpc"))
  expect_cell_tf(cell, "tfb_mv", 4, na = 2)
  # D8: fitted on the curves observed in all components
  cell <- run_cell(tfb_mfpc(mv))
  expect_cell_tf(cell, "tfb_mv", 4, na = 2)
  expect_true(is_tfb_mfpc(cell$value))

  # NA function in only one component
  a_na1 <- a
  a_na1[2, , 1] <- NA
  cell <- run_cell(tfd_mv(a_na1, arg = canon_arg))
  expect_cell_tf(cell, "tfd_mv", 4, na = 2)
  expect_identical(
    lapply(tf_components(cell$value), \(comp) which(is.na(comp))),
    list(x = 2L, y = integer())
  )
  mv1 <- cell$value
  # component-specific NA functions (was: error "All components must have
  # the same length", #321)
  cell <- run_cell(tfb_mv(mv1, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_mv", 4, na = 2)
  expect_identical(
    lapply(tf_components(cell$value), \(comp) which(is.na(comp))),
    list(x = 2L, y = integer())
  )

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
    cell <- run_cell(mean(xb))
    # D4: an NA function, also for tfb_fpc, whose summaries are re-fit as
    # unpenalized splines (was: errors, #321)
    expect_cell_tf(cell, "tfb_spline", 1, na = 1, info = family)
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
  expect_cell_tf(cell, "tfb_mv", 3, na = 2, names = NULL)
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
  # (was: error "must be the same length as x", #319)
  cell <- run_cell(canon_construct("tfb_spline", tb))
  expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))

  # mixed numeric / character selectors (was: errors everywhere, #319)
  for (family in canon_families) {
    cell <- run_cell(canon_construct(
      family,
      d,
      id = 1,
      arg = "arg",
      value = "value"
    ))
    cls <- if (family == "tfd") "tfd_reg" else family
    expect_cell_tf(cell, cls, 4, names = as.character(1:4), info = family)
  }
  # reordered numeric selectors
  d2 <- d[, c("value", "id", "arg")]
  cell <- run_cell(tfd(d2, id = 2, arg = 3, value = 1))
  expect_cell_tf(cell, "tfd_reg", 4, names = as.character(1:4))
  expect_equal(unname(canon_evals(cell$value)), m)
  cell <- run_cell(canon_construct("tfb_fpc", d2, id = 2, arg = 3, value = 1))
  expect_cell_tf(cell, "tfb_fpc", 4, names = as.character(1:4))
  # (was: error "must be the same length as x", #319)
  cell <- run_cell(canon_construct(
    "tfb_spline",
    d2,
    id = 2,
    arg = 3,
    value = 1
  ))
  expect_cell_tf(cell, "tfb_spline", 4, names = as.character(1:4))
  expect_equal(unname(canon_evals(cell$value)), m, tolerance = 0.05)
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
        # (was: wrong values for unsorted input, c(0.892, 1.783, 2.675),
        # basis rows sorted, responses in input order, #319)
        expect_equal(
          fit_at_0(perm_fit),
          fit_at_0(sorted_fit),
          tolerance = 1e-6,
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
  levels_mat <- matrix(rep(1:4, times = 21), 4, 21) # row i is constant i
  d <- mat_to_long(levels_mat, ids = c("d", "b", "c", "a"))
  cell <- run_cell(tfb_fpc(d, method = fpc_level_method))
  # ids in order of appearance and scores attached to the right curves: the
  # true levels are d < b < c < a (was: sorted labels, scores in order of
  # appearance, so attached to the wrong curves, #319)
  expect_cell_tf(cell, "tfb_fpc", 4, names = c("d", "b", "c", "a"))
  expect_equal(tf_fmean(cell$value), c(d = 1, b = 2, c = 3, a = 4))
  expect_equal(
    map_dbl(unclass(cell$value), \(cf) cf[2]),
    c(d = 1, b = 2, c = 3, a = 4)
  )
  # with a missing curve in the middle
  d$value[d$id == "b"] <- NA
  cell <- run_cell(tfb_fpc(d, method = fpc_level_method))
  expect_cell_tf(cell, "tfb_fpc", 4, na = 2, names = c("d", "b", "c", "a"))
  expect_equal(tf_fmean(cell$value[-2]), c(d = 1, c = 3, a = 4))
  expect_equal(
    map_dbl(unclass(cell$value[-2]), \(cf) cf[2]),
    c(d = 1, c = 3, a = 4)
  )
  # a method must return one row of scores per function
  bad_method <- function(data, arg) {
    ret <- fpc_level_method(data, arg)
    ret$scores <- ret$scores[-1, , drop = FALSE]
    ret
  }
  cell <- run_cell(tfb_fpc(d, method = bad_method))
  expect_cell_error(cell, "one row of scores per function")
  expect_s3_class(cell$error, "tf_error_fpc_scores")
  # ... and scores with one column per eigenfunction, all numeric (was:
  # internal errors or silently recycled scores, #319)
  bad_returns <- list(
    wrong_cols = \(ret) {
      ret$scores <- cbind(ret$scores, 0)
      ret
    },
    char_scores = \(ret) {
      ret$scores <- matrix(as.character(ret$scores), ncol = 1)
      ret
    },
    no_efunctions = \(ret) {
      ret$efunctions <- NULL
      ret
    },
    short_mu = \(ret) {
      ret$mu <- ret$mu[-1]
      ret
    },
    not_a_list = \(ret) "a"
  )
  for (nm in names(bad_returns)) {
    bad_method <- function(data, arg)
      bad_returns[[nm]](fpc_level_method(data, arg))
    cell <- run_cell(tfb_fpc(d, method = bad_method))
    expect_cell_error(cell, "must return numeric")
    expect_s3_class(cell$error, "tf_error_fpc_scores")
  }
})

# Signatures (C10) ----------------------------------------------------------------

test_that("tfb_fpc.tf with an explicit domain", {
  x <- tfd(canon_mat(), arg = canon_arg)
  # (was: error "matched by multiple actual arguments", #319)
  cell <- run_cell(tfb_fpc(x, domain = c(0, 1)))
  expect_cell_tf(cell, "tfb_fpc", 4)
  expect_identical(tf_domain(cell$value), c(0, 1))
  expect_length(cell$warnings, 0)
  cell <- run_cell(tfb_fpc(x, domain = c(0.2, 1)))
  expect_cell_error(cell, "Evaluations must be inside the domain")
})

# Further input shapes (C11) ----------------------------------------------------

test_that("logical NA input and zero-column matrices", {
  cell <- run_cell(tfd(NA))
  expect_cell_tf(cell, "tfd_reg", 1, na = 1)
  cell <- run_cell(tfd(matrix(NA, 2, 5)))
  expect_cell_tf(cell, "tfd_reg", 2, na = 1:2)
  expect_equal(tf_arg(cell$value), 1:5)
  # logical NA is NA functions like for tfd(), which tfb can't represent
  # yet (was: "not a recognized class", length-0 prototypes, #319)
  # D4 (was: errors, #321): NA functions for tfb_spline if a basis can be
  # set up (not from a single arg), errors for tfb_fpc
  cell <- run_cell(canon_construct("tfb_spline", NA))
  expect_cell_error(cell, "no spline basis can be set up")
  cell <- run_cell(tfb_spline(matrix(NA, 2, 5), verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 2, na = 1:2)
  # (not with more basis functions than grid points)
  cell <- run_cell(canon_construct("tfb_spline", matrix(NA, 2, 5)))
  expect_cell_error(cell, "no spline basis can be set up")
  for (input in list(NA, matrix(NA, 2, 5))) {
    cell <- run_cell(canon_construct("tfb_fpc", input))
    expect_cell_error(cell, "contains no observed values")
  }
  d <- mat_to_long(canon_mat(2))
  d$value <- NA
  cell <- run_cell(tfd(d))
  expect_cell_tf(cell, "tfd_reg", 2, na = 1:2, names = c("1", "2"))
  # D4 (was: errors, #321)
  cell <- run_cell(canon_construct("tfb_spline", d))
  expect_cell_tf(cell, "tfb_spline", 2, na = 1:2, names = c("1", "2"))
  cell <- run_cell(canon_construct("tfb_fpc", d))
  expect_cell_error(cell, "contains no observed values")
  # 2 x 0 matrix: length-0 prototypes in all families
  # (was: error "Must have at least 1 rows" for tfb, #319)
  cell <- run_cell(tfd(matrix(numeric(), 2, 0)))
  expect_cell_tf(cell, "tfd_reg", 0)
  for (family in c("tfb_spline", "tfb_fpc")) {
    cell <- run_cell(canon_construct(family, matrix(numeric(), 2, 0)))
    expect_cell_tf(cell, family, 0, info = family)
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
  # D7: failing fit gives an NA entry with a classed warning (was: a
  # printed message, #321)
  expect_cell_tf(cell, "tfb_spline", 4, na = 1)
  expect_true("tf_warning_fit_failed" %in% cell_warning_classes(cell))
  expect_length(cell$messages, 0)
  cell <- run_cell(canon_construct("tfb_fpc", m_inf, "matrix"))
  # (was: error "infinite or missing values in 'x'" from svd())
  expect_cell_error(cell, "Can't estimate FPCs from non-finite values")
  expect_s3_class(cell$error, "tf_error_fpc_nonfinite")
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
  # an NA function without a grid to set up a basis on (was: error "cannot be
  # formatted into dimension 2", #319)
  cell <- run_cell(tfb_spline(list(NULL), verbose = FALSE))
  expect_cell_error(cell, "no spline basis can be set up")

  # equal-length entries with a list of (identical) grids
  cell <- run_cell(tfd(l, arg = rep(list(canon_arg), 4)))
  expect_cell_tf(cell, "tfd_reg", 4)
  # (was: error "Must be of type 'numeric', not 'list'", #319)
  cell <- run_cell(tfb_spline(
    l,
    arg = rep(list(canon_arg), 4),
    k = 8,
    verbose = FALSE
  ))
  expect_cell_tf(cell, "tfb_spline", 4)

  # lists of 2-column matrices
  lm <- lapply(1:4, \(i) cbind(canon_arg, m[i, ]))
  cell <- run_cell(tfd(lm))
  expect_cell_tf(cell, "tfd_reg", 4)
  expect_equal(unname(canon_evals(cell$value)), m)
  # (was: treated as a matrix of 2 columns, error, #319)
  cell <- run_cell(tfb_spline(lm, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_spline", 4)
  expect_equal(unname(canon_evals(cell$value)), m, tolerance = 0.05)

  # names NA / ""
  ln <- setNames(l, c("a", NA, "b", ""))
  cell <- run_cell(tfd(ln, arg = canon_arg))
  expect_identical(names(cell$value), c("a", "...2", "b", "...4"))
  cell <- run_cell(canon_construct("tfb_spline", ln, "list"))
  # same repair (was: NA became "NA" and "" survived, #319)
  expect_identical(names(cell$value), c("a", "...2", "b", "...4"))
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
    # NA in place (was: dropped, #321)
    expect_cell_tf(cell, "tfb_spline", 4, na = 2, info = nm)
    expect_equal(
      unname(unclass(cell$value)[-2]),
      unname(unclass(ref)[seq_along(ref)]),
      tolerance = 1e-6,
      info = nm
    )
  }
})

test_that("tfb_fpc with fewer than 2 usable curves", {
  m <- canon_mat()
  # informative errors (was: internal error "result would be too long a
  # vector", #319/#321)
  cell <- run_cell(canon_construct("tfb_fpc", na_rows(m, 2:4), "matrix"))
  expect_cell_error(cell, "fewer than 2 functions")
  expect_s3_class(cell$error, "tf_error_fpc_too_few")
  # identical curves: no centered variation
  cell <- run_cell(canon_construct("tfb_fpc", m[c(1, 1, 1), ], "matrix"))
  expect_cell_error(cell, "don't vary around their mean")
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
  # unused levels are ignored, order of appearance, as for tfd()
  # (was: error "dim(X) must have a positive ..." for d1 and an imputed
  # function for the unused level with sorted levels for d2, #319)
  for (family in canon_families) {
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
      # NA in place (was: dropped, or imputed by tfb_fpc for matrices, #321)
      expect_length(cell$value, 6)
      expect_identical(which(unname(is.na(cell$value))), c(1L, 3L, 6L))
      expect_equal(
        unname(canon_evals(cell$value)[kept, ]),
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
  # component-specific masks for tfb_mv, the joint mask for tfb_mfpc (D8)
  # (was: errors "identical curve names" / "completely missing curve", #321)
  cell <- run_cell(tfb_mv(mv, k = 8, verbose = FALSE))
  expect_cell_tf(cell, "tfb_mv", 6, na = c(2, 4))
  expect_identical(
    lapply(tf_components(cell$value), \(comp) which(is.na(comp))),
    list(x = 2L, y = 4L)
  )
  cell <- run_cell(tfb_mfpc(mv))
  expect_cell_tf(cell, "tfb_mv", 6, na = c(2, 4))
  expect_identical(
    lapply(tf_components(cell$value), \(comp) unname(which(is.na(comp)))),
    list(x = c(2L, 4L), y = c(2L, 4L))
  )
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
  # demotion keeps the NA curve (was: error "'names' attribute", #321)
  cell <- run_cell(mf_na * 2)
  expect_cell_tf(cell, "tfb_mv", 3, na = 2)
  # an all-NA batch is rescored to NA curves (was: error, #321)
  all_na <- suppressWarnings(tfd_mv(a[1:2, , ] * NA, arg = canon_arg))
  cell <- run_cell(tf_rebase(all_na, fit))
  expect_cell_tf(cell, "tfb_mv", 2, na = 1:2)
  expect_true(is_tfb_mfpc(cell$value))
})

test_that("tf_rebase of all-NA input", {
  m <- canon_mat(6)
  x <- tfd(m, arg = canon_arg)
  all_na <- x[1:2]
  all_na[1:2] <- NA
  sp <- tfb_spline(x, k = 8, verbose = FALSE)
  fp <- tfb_fpc(x)
  # D4: NA functions with the target basis, without fitting (was: NA by
  # accident with printed messages for tfb_spline, an error for tfb_fpc, #321)
  cell <- run_cell(tf_rebase(all_na, sp))
  expect_cell_tf(cell, "tfb_spline", 2, na = 1:2)
  expect_length(cell$messages, 0)
  expect_length(cell$warnings, 0)
  cell <- run_cell(tf_rebase(all_na, fp))
  expect_cell_tf(cell, "tfb_fpc", 2, na = 1:2)
})

# C15: names of list input. One rule for all families (#319): names always
# from `data`, never from `arg`, repaired like tfd() (vctrs "unique"),
# unnamed stays unnamed, numeric-looking names are kept, no function is
# dropped because of its name.
# Before: tfb_spline took names from `arg` on the irregular path (dropping
# curves with an NA name there), invented index names for unnamed input,
# ignored the names of `data` on the irregular path, repaired NA to "NA" and
# kept "" on the equal-length path, gave "a.1" for duplicates, and aborted
# for a list of equal-length grids.
test_that("names of list input: from data, never from arg (C15)", {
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
  repaired <- list(
    null = NULL,
    ordinary = c("a", "b", "c", "d"),
    blank = c("a", "...2", "c", "d"),
    na = c("a", "...2", "c", "d"),
    dup = c("a...1", "a...2", "c", "d"),
    numeric = c("1", "10", "2.5", "3")
  )
  fit <- function(family, data, arg) {
    suppressMessages(suppressWarnings(switch(
      family,
      tfd = tfd(data, arg = arg),
      tfb_spline = tfb_spline(data, arg = arg, k = 8, verbose = FALSE),
      tfb_fpc = tfb_fpc(data, arg = arg)
    )))
  }
  for (p in names(nm_pats)) {
    ld <- l
    names(ld) <- nm_pats[[p]]
    ai <- rep(list(canon_arg), 4)
    li <- ld
    li[[3]] <- li[[3]][1:15]
    ai[[3]] <- canon_arg[1:15]
    la <- rep(list(canon_arg), 4)
    names(la) <- nm_pats[[p]]
    ai_named <- ai
    names(ai_named) <- nm_pats[[p]]
    le <- ld
    le[[2]] <- numeric(0)
    ae <- rep(list(canon_arg), 4)
    ae[[2]] <- numeric(0)
    for (family in canon_families) {
      info <- paste(family, "names:", p)
      # names on data: shared grid, irregular
      expect_identical(
        names(fit(family, ld, canon_arg)),
        repaired[[p]],
        info = info
      )
      expect_identical(names(fit(family, li, ai)), repaired[[p]], info = info)
      # names on arg are ignored
      x <- fit(family, l, la)
      expect_length(x, 4)
      expect_null(names(x), info = info)
      x <- fit(family, unname(li), ai_named)
      expect_length(x, 4)
      expect_null(names(x), info = info)
      # with an empty curve
      x <- fit(family, le, ae)
      if (family == "tfd") {
        expect_identical(names(x), repaired[[p]], info = info)
        expect_identical(unname(which(is.na(x))), 2L, info = info)
      } else {
        # the empty curve is an NA function in place (was: dropped, #321)
        expect_identical(names(x), repaired[[p]], info = info)
        expect_identical(unname(which(is.na(x))), 2L, info = info)
      }
    }
  }
})

test_that("integer args of long data stay integer", {
  d <- data.frame(id = rep(1:2, each = 4), arg = rep(0:3, 2), value = 1:8 + 0)
  expect_identical(tf_arg(tfd(d)), 0:3)
})

test_that("names matching formals of binding functions are plain names (#322)", {
  nms <- c(
    "deparse.level",
    "make.row.names",
    "recursive",
    ".size",
    "stringsAsFactors"
  )
  plain <- letters[1:5]
  arg <- seq(0, 1, length.out = 11)
  m <- t(vapply(1:5, \(i) sin(i * pi * arg) + i * arg, numeric(11)))
  lst <- map(1:5, \(i) m[i, i:11])
  lst_arg <- map(1:5, \(i) arg[i:11])
  inputs <- function(ids) {
    list(
      matrix = list(data = `rownames<-`(m, ids), arg = arg),
      list = list(data = setNames(map(1:5, \(i) m[i, ]), ids), arg = arg),
      list_irreg = list(data = setNames(lst, ids), arg = lst_arg),
      long_df = list(
        data = data.frame(
          id = rep(ids, each = 11),
          arg = rep(arg, 5),
          value = as.vector(t(m))
        )
      )
    )
  }
  fitters <- list(
    tfd = \(d, a) tfd(d, arg = a),
    tfb_spline = \(d, a) tfb_spline(d, arg = a, k = 6, verbose = FALSE),
    tfb_fpc = \(d, a) tfb_fpc(d, arg = a)
  )
  odd <- inputs(nms)
  ref <- inputs(plain)
  for (fam in names(fitters)) {
    for (type in names(odd)) {
      if (fam == "tfb_fpc" && type == "list_irreg") next
      info <- paste(fam, type)
      f <- fitters[[fam]]
      # (long data: `arg` is a column selector, use the default)
      a <- odd[[type]]$arg %||% 2
      x <- f(odd[[type]]$data, a)
      x_ref <- f(ref[[type]]$data, a)
      expect_named(x, nms, info = info)
      expect_equal(
        unname(tf_evaluations(x)),
        unname(tf_evaluations(x_ref)),
        info = info
      )
    }
  }
})
