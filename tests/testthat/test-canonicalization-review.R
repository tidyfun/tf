# Regressions found in the review of the #319 / #321 refactor: each test pins
# the behaviour of main (where main worked) or the decision that replaces it.

rv_arg <- seq(0, 1, length.out = 21)
rv_mat <- function(n = 20, seed = 2) {
  set.seed(seed)
  matrix(rnorm(n * 21), n, 21)
}

test_that("function-wise summaries of partially observed functions", {
  # as on main: each function is integrated over its own observed range
  x <- tfd(list(0:4, 1:3), arg = list(0:4, 1:3))
  expect_equal(unname(tf_fmean(x, arg = 0:4)), c(2, 1))
  expect_equal(unname(tf_fvar(x, arg = 0:4)), c(1.5, 0.25))
  expect_equal(unname(tf_crosscov(x, x, arg = 0:4)), c(1.5, 0.25))
  expect_equal(unname(tf_crosscor(x, x, arg = 0:4)), c(1, 1))
})

test_that("registration of data on a sub-grid gives main's warps", {
  a <- rv_arg
  m <- t(vapply(1:5, \(i) sin(2 * pi * a + i) + i * a, numeric(21)))
  xr <- tfd(m[, 4:17], arg = a[4:17])
  rg <- suppressWarnings(suppressMessages(
    tf_register(xr, method = "affine", max_iter = 3)
  ))
  w <- tf_evaluations(tf_inv_warps(rg))
  # (values of main, 3fa927b)
  expect_equal(w[[1]][1:2], c(0.175, 0.225), tolerance = 1e-6)
  expect_equal(w[[2]][1:2], c(0.179072, 0.229072), tolerance = 1e-5)
  expect_equal(w[[3]][1:2], c(0.151906, 0.201906), tolerance = 1e-5)
})

test_that("re-gridding: domains as on main", {
  x <- tfd(rv_mat(3), arg = rv_arg)
  sub <- rv_arg[3:15]
  sub_range <- range(sub)
  # tfd shrinks the domain to the new grid, for regular and irregular input
  xi <- suppressWarnings(tfd(
    map(1:3, \(i) rv_mat(3)[i, -(i + 1)]),
    arg = map(1:3, \(i) rv_arg[-(i + 1)])
  ))
  for (input in list(x, xi)) {
    expect_identical(tf_domain(tfd(input, arg = sub)), sub_range)
    expect_identical(tf_domain(tf_interpolate(input, arg = sub)), sub_range)
  }
  per_fun <- list(rv_arg[2:10], rv_arg[3:15], rv_arg[5:20])
  expect_identical(tf_domain(tfd(x, arg = per_fun)), range(per_fun))
  # ... so integrals with default limits integrate over the new grid
  expect_no_warning(res <- tf_integrate(tfd(x, arg = sub)))
  expect_false(anyNA(res))
  # tfb_spline keeps its domain, tfb_fpc uses the observed range (D5)
  xb <- tfb_spline(x, k = 8, verbose = FALSE)
  expect_identical(tf_domain(tf_interpolate(xb, arg = sub)), c(0, 1))
  expect_identical(
    tf_domain(tfb_spline(x, arg = sub, k = 8, verbose = FALSE)),
    c(0, 1)
  )
  expect_identical(tf_domain(tfd(xb, arg = sub)), sub_range)
  expect_identical(tf_domain(tfb_fpc(x, arg = sub)), sub_range)
})

test_that("lists of (arg, value) pairs are per-function grids (replicates)", {
  set.seed(1)
  pr <- cbind(arg = rep(seq(0, 1, length.out = 8), 2), value = rnorm(16))
  # n = 1 fits like n = 2 (was: error "duplicated values")
  one <- suppressMessages(tfb_spline(list(a = pr), k = 4, verbose = FALSE))
  two <- suppressMessages(
    tfb_spline(list(a = pr, b = pr), k = 4, verbose = FALSE)
  )
  expect_equal(unclass(one)[[1]], unclass(two)[[1]])
  # both responses at each `arg` enter the fit: unpenalized coefficients are
  # the least-squares fit to all 16 values
  ls <- tfb_spline(list(a = pr), k = 4, penalized = FALSE, verbose = FALSE)
  grid <- sort(unique(pr[, "arg"]))
  basis <- attr(ls, "basis")(grid)
  design <- basis[match(pr[, "arg"], grid), ]
  expect_equal(
    unname(unclass(ls)[[1]]),
    unname(qr.coef(qr(design), pr[, "value"]))
  )
  # duplicated pairs abort with the same message for all lengths
  expect_error(tfd(list(a = pr)), "duplicated")
  expect_error(tfd(list(a = pr, b = pr)), "duplicated")
})

test_that("fpc_wsvd() is scale-free", {
  a <- rv_arg
  m <- rbind(a, a^2, a^3)
  expect_s3_class(tfb_fpc(m, arg = 1e-18 * a), "tfb_fpc")
  expect_s3_class(tfb_fpc(m + 1e10, arg = a), "tfb_fpc")
  # exactly constant data (the mean is exact in double arithmetic)
  x <- (0:20) / 32
  expect_error(
    tfb_fpc(rbind(x, x), arg = a),
    class = "tf_error_fpc_too_few"
  )
})

test_that("tfb_fpc() keeps `method` as third positional argument for tf", {
  x <- tfd(rv_mat(), arg = rv_arg)
  ref <- tfb_fpc(x, method = fpc_wsvd)
  expect_equal(tfb_fpc(x, NULL, fpc_wsvd), ref)
  expect_equal(tfb(x, "fpc", NULL, fpc_wsvd), ref)
})

test_that("rebasing onto tfb_fpc: per-function grids and new NA functions", {
  m <- rv_mat()
  fp <- tfb_fpc(tfd(m[1:6, ], arg = rv_arg))
  set.seed(3)
  xir <- tf_sparsify(tfd(m[1:3, ], arg = rv_arg), 0.8)
  xir[2] <- NA
  # (was: error "Assertion on 'length(arg) %in% c(1, length(x))'")
  expect_no_warning(
    res <- vctrs::allow_lossy_cast(vctrs::vec_cast(xir, fp)),
    class = "tf_na_entries_created"
  )
  expect_identical(unname(which(is.na(res))), 2L)
  ref <- vctrs::allow_lossy_cast(vctrs::vec_cast(xir[c(1, 3)], fp))
  expect_equal(unclass(res)[c(1, 3)], unclass(ref)[seq_along(ref)])
  # a function without values on the new `arg` becomes NA (with a warning),
  # not the mean (was: the basis mean)
  x3 <- tfd(
    list(sin(rv_arg), cos(rv_arg[11:21]), rv_arg),
    arg = list(rv_arg, rv_arg[11:21], rv_arg)
  )
  expect_warning(
    res <- tf_rebase(x3, fp, arg = rv_arg[1:9]),
    class = "tf_na_entries_created"
  )
  expect_identical(unname(which(is.na(res))), 2L)
  ref <- tf_rebase(x3[c(1, 3)], fp, arg = rv_arg[1:9])
  expect_equal(unclass(res)[c(1, 3)], unclass(ref)[seq_along(ref)])
  # the all-NA path checks `arg`, too
  all_na <- x3[1:2]
  all_na[1:2] <- NA
  expect_error(
    tf_rebase(all_na, fp, arg = c(-1, 2)),
    "Assertion on 'arg' failed: Element 1 is not >= 0"
  )
})

test_that("non-numeric matrices are rejected by all families", {
  m <- rv_mat(5)
  cm <- matrix(as.character(round(m, 2)), 5)
  lm <- matrix(m > 0, 5)
  for (f in list(
    \(d) tfd(d, arg = rv_arg),
    \(d) tfb_spline(d, arg = rv_arg, k = 7, verbose = FALSE),
    \(d) tfb_fpc(d, arg = rv_arg)
  )) {
    expect_error(f(cm), "numeric")
    expect_error(f(lm), "numeric")
  }
  # all-NA logical matrices are NA functions
  expect_warning(
    x <- tfb_spline(matrix(NA, 2, 21), arg = rv_arg, verbose = FALSE),
    class = "tf_na_entries_created"
  )
  expect_true(all(is.na(x)))
})

test_that("duplicated `arg`: shared grids always abort, else observed pairs", {
  # matrices: abort, also if all values are NA (D1)
  expect_error(
    tfd(matrix(NA_real_, 2, 4), arg = c(0, 0.5, 0.5, 1)),
    class = "tf_error_duplicated_arg"
  )
  # lists: only observed (id, arg) pairs count, as on main
  x <- tfd(list(c(0, 0.5, NA, 1), c(0, NA, 1, 2)), arg = c(0, 0.5, 0.5, 1))
  expect_identical(tf_arg(x), c(0, 0.5, 1))
  expect_identical(tf_evaluations(x), list(c(0, 0.5, 1), c(0, 1, 2)))
})

test_that("integer evaluations keep their storage mode, as on main", {
  inputs <- list(
    vector = tfd(1:4, arg = 1:4),
    matrix = tfd(matrix(1:8, 2)),
    list = tfd(list(1:3, 2:4)),
    long = tfd(data.frame(id = 1, arg = 1:3, value = 4:6)),
    tf = tfd(tfd(matrix(1:8, 2)))
  )
  for (nm in names(inputs)) {
    expect_identical(
      typeof(tf_evaluations(inputs[[nm]])[[1]]),
      "integer",
      info = nm
    )
  }
})

test_that("all-NA input to unpenalized and non-Gaussian splines (D4)", {
  for (args in list(
    list(penalized = FALSE),
    list(family = poisson()),
    list(penalized = FALSE, family = poisson())
  )) {
    info <- deparse(names(args))
    expect_warning(
      x <-
        do.call(
          tfb_spline,
          c(list(matrix(NA_real_, 2, 21), arg = rv_arg, verbose = FALSE), args)
        ),
      class = "tf_na_entries_created"
    )
    expect_s3_class(x, "tfb_spline")
    expect_true(all(is.na(x)), info = info)
  }
  # summaries of all-missing tfb_fpc are NA functions
  fp <- tfb_fpc(tfd(rv_mat(6), arg = rv_arg))
  fp[1:6] <- NA
  # (NA functions from summaries of raw evaluations warn, as for tfd)
  mfp <- suppressWarnings(mean(fp), classes = "tf_na_entries_created")
  expect_true(is.na(mfp))
})

test_that("infinite values abort all tfb constructors up front (S1)", {
  m <- rv_mat()
  m[3, 5] <- Inf
  m[1, 2] <- -Inf
  # tfd stores them, as on main
  expect_identical(tf_evaluations(tfd(m, arg = rv_arg))[[3]][5], Inf)
  calls <- list(
    \() tfb_spline(m, arg = rv_arg, k = 7, verbose = FALSE),
    \() tfb_spline(m, arg = rv_arg, k = 7, penalized = FALSE, verbose = FALSE),
    \() tfb_spline(m, arg = rv_arg, k = 7, global = TRUE, verbose = FALSE),
    \()
      tfb_spline(
        abs(m),
        arg = rv_arg,
        k = 7,
        family = poisson(),
        verbose = FALSE
      ),
    \() tfb_spline(tfd(m, arg = rv_arg), k = 7, verbose = FALSE),
    \() tfb_fpc(m, arg = rv_arg),
    \() tfb_fpc(m, arg = rv_arg, method = \(data, arg, ...) stop("not called")),
    \() tfb_fpc(tfd(m, arg = rv_arg))
  )
  for (f in calls) {
    err <- expect_error(f(), class = "tf_error_nonfinite_values")
    expect_match(conditionMessage(err), "functions 1 and 3", fixed = TRUE)
  }
  # also when rebasing onto either basis
  x <- tfd(rv_mat(), arg = rv_arg)
  for (basis in list(
    tfb_spline(x, k = 7, verbose = FALSE),
    tfb_fpc(x)
  )) {
    expect_error(
      tf_rebase(tfd(m, arg = rv_arg), basis),
      class = "tf_error_nonfinite_values"
    )
  }
  # NaN is a missing value, as for tfd
  m_nan <- rv_mat()
  m_nan[3, 5] <- NaN
  fit <- tfb_spline(m_nan, arg = rv_arg, k = 7, verbose = FALSE)
  expect_false(any(is.na(fit)))
})

test_that("a global fit whose pilot fits all fail aborts (S1)", {
  local_mocked_bindings(
    magic_smooth_coef = function(...) stop("mocked failure")
  )
  expect_error(
    tfb_spline(rv_mat(), arg = rv_arg, k = 7, global = TRUE, verbose = FALSE),
    class = "tf_error_fit_failed"
  )
})

test_that("empty input gives basis-less tfb prototypes", {
  for (x in list(
    suppressWarnings(tfb_spline(numeric(0), arg = c(3, 1, 2))),
    suppressWarnings(tfb_fpc(numeric(0), arg = c(3, 1, 2)))
  )) {
    expect_length(x, 0)
    expect_identical(tf_arg(x), numeric(0))
    expect_identical(tf_domain(x), c(NA_real_, NA_real_))
  }
  x <- tfd(numeric(0), arg = c(3, 1, 2))
  expect_identical(tf_arg(x), c(1, 2, 3))
  expect_identical(tf_domain(x), c(1, 3))
})

test_that("converting or rebasing tf with NA functions is silent (D2)", {
  x <- tfd(rv_mat(6), arg = rv_arg)
  x[2] <- NA
  xs <- tfb_spline(x, k = 7, verbose = FALSE)
  xf <- tfb_fpc(x)
  expect_no_warning(tfd(x))
  expect_no_warning(tfd(x, arg = rv_arg[1:11]))
  expect_no_warning(tfd(xs), class = "tf_na_entries_created")
  expect_no_warning(
    tfb_spline(xf, k = 7, verbose = FALSE),
    class = "tf_na_entries_created"
  )
  expect_no_warning(tfb_fpc(xs), class = "tf_na_entries_created")
  for (from in list(x, xs, xf)) {
    for (to in list(x, xs, xf)) {
      expect_no_warning(
        suppressMessages(tf_rebase(from, to)),
        class = "tf_na_entries_created"
      )
    }
  }
  # new NA functions warn
  xi <- tfd(list(rv_arg, rv_arg[11:21]), arg = list(rv_arg, rv_arg[11:21]))
  expect_warning(tfd(xi, arg = rv_arg[1:5]), class = "tf_na_entries_created")
})

test_that("lists of matrices are stacked in all families", {
  m <- rv_mat(4)
  lst <- list(m[1:2, ], m[3:4, ])
  ref <- list(
    tfd = tfd(m, arg = rv_arg),
    tfb_spline = tfb_spline(m, arg = rv_arg, k = 7, verbose = FALSE),
    tfb_fpc = tfb_fpc(m, arg = rv_arg)
  )
  res <- list(
    tfd = tfd(lst, arg = rv_arg),
    tfb_spline = tfb_spline(lst, arg = rv_arg, k = 7, verbose = FALSE),
    tfb_fpc = tfb_fpc(lst, arg = rv_arg)
  )
  for (nm in names(ref)) {
    expect_equal(
      tf_evaluations(res[[nm]]),
      tf_evaluations(ref[[nm]]),
      info = nm
    )
  }
})

test_that("non-existent column selectors abort informatively in all families", {
  d <- data.frame(id = rep(1:3, each = 5), t = rep(1:5, 3), y = rnorm(15))
  bad <- list(
    list(id = "nope", arg = "t", value = "y"),
    list(id = 1, arg = 7, value = 3),
    list(id = 1, arg = 2, value = "z"),
    list(id = 0, arg = 2, value = 3)
  )
  for (sel in bad) {
    what <- names(sel)[!map_lgl(sel, \(s) s %in% c(names(d), 1:3))]
    for (cls in c("tfd", "tfb_spline", "tfb_fpc")) {
      ctor <- get(cls)
      err <- expect_error(
        do.call(ctor, c(list(d), sel)),
        "must select one column"
      )
      expect_match(conditionMessage(err), paste0("`", what, "`"), info = cls)
      expect_match(conditionMessage(err), "Can't find column", info = cls)
    }
  }
})

test_that("missing `arg`: index-position conditions as on main", {
  # messages / warnings about the grid (other conditions, e.g. about the fit,
  # don't matter here)
  grid_conds <- function(expr) {
    conds <- character()
    keep <- \(cnd) {
      msg <- conditionMessage(cnd)
      if (grepl("index positions|Column names", msg)) {
        conds <<- c(conds, paste(class(cnd)[2], msg))
      }
    }
    withCallingHandlers(
      value <- expr,
      warning = \(w) {
        keep(w)
        invokeRestart("muffleWarning")
      },
      message = \(m) {
        keep(m)
        invokeRestart("muffleMessage")
      }
    )
    list(value = value, conds = conds)
  }
  m <- rv_mat(4)
  mc <- m
  colnames(mc) <- letters[1:21]
  l <- list(m[1, ], m[2, ], m[3, ], m[4, ])
  lm <- list(m[1:2, ], m[3:4, ])
  for (cls in c("tfd", "tfb_spline", "tfb_fpc")) {
    ctor <- get(cls)
    # matrices: silent without column names, a message for unsuitable ones
    expect_length(grid_conds(ctor(m))$conds, 0)
    cnd <- grid_conds(ctor(mc))$conds
    expect_length(cnd, 1)
    expect_match(cnd, "^message Column names not suitable", info = cls)
    # lists of matrices are stacked like a matrix (main: error for tfd)
    res <- grid_conds(ctor(lm))
    expect_length(res$conds, 0)
    expect_equal(
      tf_evaluations(res$value),
      tf_evaluations(grid_conds(ctor(m))$value),
      info = cls
    )
  }
  # lists of vectors: a warning for tfd, nothing for tfb (was: a new warning
  # for tfb, #319)
  cnd <- grid_conds(tfd(l))$conds
  expect_length(cnd, 1)
  expect_match(cnd, "^warning No `arg` values supplied, using index positions")
  expect_length(grid_conds(tfb_spline(l))$conds, 0)
  expect_length(grid_conds(tfb_fpc(l))$conds, 0)
})

test_that("tfb_mfpc keeps unnamed input unnamed (D3)", {
  m <- rv_mat(8)
  mv <- tfd_mv(list(x = tfd(m, arg = rv_arg), y = tfd(m^2, arg = rv_arg)))
  fit <- tfb_mfpc(mv)
  expect_null(names(fit))
  expect_null(rownames(tf_mfpc_scores(fit)))
  expect_null(names(tf_components(fit)$x))
  # printing, formatting, subsetting and concatenating don't need names
  expect_output(print(fit))
  expect_length(format(fit), 8)
  expect_null(names(fit[2:3]))
  expect_length(c(fit[1:2], fit[3]), 3)
  expect_null(names(c(fit[1:2], fit[3])))
  # rescoring new data
  expect_null(names(tf_rebase(mv[1:3], fit)))
  # named input keeps its names
  names(mv) <- letters[1:8]
  expect_identical(names(tfb_mfpc(mv)), letters[1:8])
})

test_that("tfb_fpc aborts informatively for a grid with a single `arg`", {
  inputs <- list(
    list(matrix(c(1, 2, 4), ncol = 1), arg = 0.5),
    list(data.frame(id = 1:3, arg = 0.5, value = c(1, 2, 4)))
  )
  for (input in inputs) {
    expect_error(
      do.call(tfb_fpc, input),
      "single `arg` value",
      class = "tf_error_fpc_too_few"
    )
  }
  # single observations of *some* functions are imputed, as on main
  m <- rv_mat(6)
  m[2, -5] <- NA
  fit <- suppressMessages(suppressWarnings(tfb_fpc(m, arg = rv_arg)))
  expect_length(fit, 6)
  expect_false(anyNA(fit))
})

test_that("tfb lists of named vectors take the grid from the names, as on main", {
  a <- seq(0, 1, length.out = 41)
  l <- list(A = setNames(a^2, a), B = setNames(a^3, a), C = setNames(a, a))
  fit <- tfb_spline(l, k = 5, penalized = FALSE, verbose = FALSE)
  expect_identical(tf_domain(fit), c(0, 1))
  expect_equal(tf_arg(fit), a)
  expect_identical(names(fit), c("A", "B", "C"))
  expect_identical(tf_domain(tfb_fpc(l)), c(0, 1))
  # tfd uses index positions, with a warning, as on main
  expect_warning(x <- tfd(l), "index positions")
  expect_equal(tf_domain(x), c(1, 41))
})

test_that("fpc_wsvd() is translation invariant", {
  a <- seq(0, 1, length.out = 21)
  m <- rbind(a, -a, a^2, -a^2)
  ref <- tf_evaluations(tfb_fpc(m, arg = a))
  # translation, scale of values and of `arg`
  for (shift in c(1e6, 1e14)) {
    fit <- tfb_fpc(shift + m, arg = a)
    expect_s3_class(fit, "tfb_fpc")
    expect_equal(
      map2(tf_evaluations(fit), ref, \(f, r) f - shift - r),
      map(ref, \(r) 0 * r),
      tolerance = 1e-1,
      info = shift
    )
  }
  expect_s3_class(tfb_fpc(1e-12 * m, arg = a), "tfb_fpc")
  expect_s3_class(tfb_fpc(m, arg = a * 1e6), "tfb_fpc")
  # no positive singular value: abort (data whose mean is exact in double
  # arithmetic, so this does not depend on extended precision)
  x <- (0:20) / 32
  expect_error(
    tfb_fpc(rbind(x, x), arg = a),
    "don't vary around their mean",
    class = "tf_error_fpc_too_few"
  )
})

test_that("2-column matrices in lists are (arg, value) pairs, also with `arg`", {
  pairs <- list(cbind(0:1, 1:2), cbind(0:1, c(2, 4)))
  for (x in list(tfd(pairs), tfd(pairs, arg = 0:1))) {
    expect_length(x, 2)
    expect_equal(tf_evaluations(x), list(c(1, 2), c(2, 4)))
  }
  # only equally sized matrices are stacked (main: tfb_spline only)
  m <- matrix(1:15, 3)
  expect_error(
    tfd(list(m[1:2, ], m)),
    "Can't stack matrices of different sizes"
  )
  expect_error(
    tfb_spline(list(m[1:2, ], m), arg = 1:5, verbose = FALSE),
    "Can't stack matrices of different sizes"
  )
  expect_length(tfd(list(m, m)), 6)
})

test_that("rebasing onto tfb_mfpc: unobserved curves become NA (D10)", {
  set.seed(5)
  a <- seq(0, 1, length.out = 21)
  m <- matrix(rnorm(8 * 21), 8, 21)
  fit <- tfb_mfpc(tfd_mv(list(x = tfd(m, arg = a), y = tfd(m^2, arg = a))))
  ga <- list(a, c(0.0123, 0.0456))
  new <- tfd_mv(list(
    x = tfd(list(m[1, ], c(1, 2)), arg = ga),
    y = tfd(list(m[1, ]^2, c(1, 4)), arg = ga)
  ))
  # (was: scores 0, i.e. the mean function)
  expect_warning(
    re <- tf_rebase(new, fit),
    class = "tf_na_entries_created"
  )
  expect_identical(unname(is.na(re)), c(FALSE, TRUE))
  expect_true(all(is.na(tf_mfpc_scores(re)[2, ])))
  expect_equal(
    unname(tf_mfpc_scores(re)[1, ]),
    unname(tf_mfpc_scores(fit)[1, ]),
    tolerance = 1e-6
  )
  # unobserved in all curves: all NA
  expect_warning(
    re <- tf_rebase(new[2], fit),
    class = "tf_na_entries_created"
  )
  expect_true(is.na(re))
  # unobservable in exactly one component: NA, the other curves are scored
  # like a batch without it
  gy <- list(a, c(0.0123, 0.0456), a)
  one <- tfd_mv(list(
    x = tfd(m[1:3, ], arg = a),
    y = tfd(list(m[1, ]^2, c(1, 4), m[3, ]^2), arg = gy)
  ))
  expect_warning(
    re <- tf_rebase(one, fit),
    class = "tf_na_entries_created"
  )
  expect_identical(unname(is.na(re)), c(FALSE, TRUE, FALSE))
  kept <- tf_rebase(one[c(1, 3)], fit)
  expect_equal(
    unname(tf_mfpc_scores(re)[c(1, 3), ]),
    unname(tf_mfpc_scores(kept))
  )
})

test_that("unpenalized splines: sparse infinite functions abort (S1)", {
  g <- seq(0, 1, length.out = 21)
  # (main: error "too sparse data")
  expect_error(
    tfb_spline(
      list(g^2, c(Inf, Inf)),
      arg = list(g, g[1:2]),
      k = 4,
      penalized = FALSE,
      verbose = FALSE
    ),
    class = "tf_error_nonfinite_values"
  )
  # sparse finite functions still abort
  expect_error(
    tfb_spline(
      list(g^2, c(1, 2)),
      arg = list(g, g[1:2]),
      k = 4,
      penalized = FALSE,
      verbose = FALSE
    ),
    "too sparse"
  )
})

test_that("re-evaluating a tf on an empty `arg` keeps its length (D10)", {
  a <- seq(0, 1, length.out = 21)
  x <- tfd(rv_mat(3), arg = a)
  # (was: length 0)
  expect_warning(
    res <- tfd(x, arg = numeric()),
    class = "tf_na_entries_created"
  )
  expect_length(res, 3)
  expect_true(all(is.na(res)))
  expect_identical(tf_domain(res), c(0, 1))
  expect_warning(
    res <- tfb_spline(x, arg = numeric(), verbose = FALSE),
    class = "tf_na_entries_created"
  )
  expect_length(res, 3)
  expect_true(all(is.na(res)))
  expect_error(
    suppressWarnings(tfb_fpc(x, arg = numeric())),
    class = "tf_error_no_observed_values"
  )
})

test_that("empty matrices with a grid give prototypes on the normalized grid", {
  # (was: error for non-finite grid values or 0 columns)
  for (input in list(
    matrix(numeric(), 0, 3),
    matrix(numeric(), 0, 0)
  )) {
    x <- tfd(input, arg = c(2, NA, 1, Inf))
    expect_length(x, 0)
    expect_equal(tf_arg(x), c(1, 2))
    expect_length(tfb_spline(input, arg = c(2, NA, 1)), 0)
  }
})

# Council round 3 ---------------------------------------------------------------

test_that("fpc_wsvd(): no tolerances, scale-free PVE (S2)", {
  m <- matrix(rep(0:3, 4), 4)
  expect_s3_class(tfb_fpc(1e15 + m, arg = 1:4), "tfb_fpc")
  a <- seq(0, 1, length.out = 21)
  b <- rbind(a, -a, a^2, -a^2)
  expect_s3_class(tfb_fpc(1e14 + b, arg = a), "tfb_fpc")
  for (scale in c(1e-180, 1e180)) {
    fit <- tfb_fpc(scale * b, arg = a)
    expect_equal(
      tf_evaluations(fit)[[3]] / scale,
      a^2,
      tolerance = 1e-6,
      info = scale
    )
  }
  for (scale in c(1e-200, 1e200)) {
    expect_s3_class(tfb_fpc(b, arg = scale * a), "tfb_fpc")
  }
  # no variation at all (exactly constant data)
  x <- (0:20) / 32
  expect_error(
    tfb_fpc(rbind(x, x), arg = a),
    class = "tf_error_fpc_too_few"
  )
  # variation at the limit of the representable numbers is variation
  expect_s3_class(
    tfb_fpc(rbind(rep(0, 10), c(1e-300, rep(0, 9))), arg = 1:10),
    "tfb_fpc"
  )
})

test_that("lists: NA placeholders don't change the grid (S3)", {
  g <- seq(2, 16, by = 2)
  a <- setNames(g^2, g)
  b <- setNames(g^1.5, g)
  c3 <- setNames(sqrt(g), g)
  ref <- list(
    tfb_spline = tfb_spline(list(a = a, b = b, c = c3), k = 4, verbose = FALSE),
    tfb_fpc = tfb_fpc(list(a = a, b = b, c = c3))
  )
  for (na in list(NULL, NA, rep(NA_real_, 3), rep(NA_real_, 8))) {
    input <- list(a = a, n = na, b = b, c = c3)
    fits <- list()
    expect_warning(
      fits$tfb_spline <- tfb_spline(input, k = 4, verbose = FALSE),
      class = "tf_na_entries_created"
    )
    expect_warning(
      fits$tfb_fpc <- tfb_fpc(input),
      class = "tf_na_entries_created"
    )
    for (f in names(fits)) {
      expect_identical(tf_domain(fits[[f]]), c(2, 16), info = f)
      expect_identical(unname(is.na(fits[[f]])), c(FALSE, TRUE, FALSE, FALSE))
      expect_equal(
        tf_evaluations(fits[[f]][-2]),
        tf_evaluations(ref[[f]]),
        info = f
      )
    }
  }
})

test_that("lists of vectors without `arg`: no silent re-gridding (S3)", {
  g <- seq(2, 16, by = 2)
  a <- setNames(g^2, g)
  b <- setNames(g^1.5, g)
  for (input in list(
    list(a = a, b = setNames(g^1.5, g + 1)),
    list(a = a, b = unname(b))
  )) {
    expect_error(
      tfb_spline(input, k = 4, verbose = FALSE),
      "different names"
    )
    expect_error(tfb_fpc(input), "different names")
    # tfd: index positions, as on main
    expect_warning(x <- tfd(input), "index positions")
    expect_equal(tf_arg(x), 1:8)
  }
  expect_error(
    tfb_spline(list(a = a, b = b[1:7]), k = 4, verbose = FALSE),
    "different lengths"
  )
})

test_that("lists of matrices: stacked only with the same column names (S3)", {
  m1 <- matrix(1:16, 2, byrow = TRUE, dimnames = list(c("x", "y"), 1:8))
  m2 <- matrix(17:32, 2, byrow = TRUE, dimnames = list(c("z", "w"), 1:8))
  m3 <- m2[, 8:1]
  for (ctor in list(
    tfd,
    tfb_fpc,
    \(...) tfb_spline(..., k = 4, verbose = FALSE)
  )) {
    x <- ctor(list(m1, m2), arg = list(1:8))
    expect_identical(names(x), c("x", "y", "z", "w"))
    expect_equal(
      tf_evaluations(x[3])[[1]],
      as.numeric(17:24),
      tolerance = 1e-6
    )
    expect_error(ctor(list(m1, m3)), "different column names")
    expect_error(ctor(list(m1, NULL, m2)), "`NULL` or `NA` entries")
    expect_error(ctor(list(m1, m2[1, , drop = FALSE])), "different sizes")
  }
})

test_that("missing `arg` of empty columns: as on main per family (#4)", {
  m <- rv_mat(4)[, 1:8]
  m[, 8] <- NA
  arg <- c(1:7, NA)
  # tfb_spline drops the column, as on main, also for stacked matrices
  fit <- tfb_spline(m, arg = arg, k = 4, verbose = FALSE)
  expect_identical(tf_domain(fit), c(1, 7))
  ref <- tfb_spline(m[, 1:7], arg = 1:7, k = 4, verbose = FALSE)
  expect_equal(tf_evaluations(fit), tf_evaluations(ref))
  stacked <- tfb_spline(
    list(m[1:2, ], m[3:4, ]),
    arg = arg,
    k = 4,
    verbose = FALSE
  )
  expect_equal(tf_evaluations(stacked), tf_evaluations(ref))
  # tfd and tfb_fpc abort, as on main
  expect_error(tfd(m, arg = arg), "missing values")
  expect_error(tfb_fpc(m, arg = arg), "missing values")
  # observed values at a missing `arg` abort for tfb_spline, too
  m[1, 8] <- 1
  expect_error(
    tfb_spline(m, arg = arg, k = 4, verbose = FALSE),
    "missing values"
  )
})

test_that("empty prototypes: double grids, supplied domains (#5)", {
  expect_identical(typeof(tf_arg(tfd())), "double")
  expect_identical(tf_domain(tfb_fpc(list(), domain = c(1, 8))), c(1, 8))
})

test_that("rebasing onto tfb_mfpc validates the univariate scores (#6)", {
  set.seed(6)
  a <- seq(0, 1, length.out = 21)
  m <- matrix(rnorm(8 * 21), 8, 21)
  mv <- tfd_mv(list(x = tfd(m, arg = a), y = tfd(m^2, arg = a)))
  bad <- tfb_mfpc(mv)
  spec <- attr(bad, "mfpc")
  spec$uni <- lapply(spec$uni, \(u) {
    f <- u$scoring_function
    u$scoring_function <- function(...) f(...)[1, , drop = FALSE]
    u
  })
  attr(bad, "mfpc") <- spec
  expect_error(tf_rebase(mv[1:3], bad), class = "tf_error_fpc_scores")
})

test_that("all-NA rebase: NA functions on the requested `arg` (#7)", {
  a <- seq(0, 1, length.out = 21)
  x <- tfd(rv_mat(8), arg = a)
  all_na <- x[1:2]
  all_na[1:2] <- NA
  for (basis in list(tfb_spline(x, k = 8, verbose = FALSE), tfb_fpc(x))) {
    rb <- expect_silent(tf_rebase(all_na, basis, arg = a[3:19]))
    expect_true(all(is.na(rb)))
    expect_equal(tf_arg(rb), a[3:19])
    rb <- expect_silent(tf_rebase(all_na, basis, arg = numeric()))
    expect_true(all(is.na(rb)))
    expect_length(rb, 2)
  }
})

test_that("custom fpc methods: data frames and row-matrix mu work (#8)", {
  a <- seq(0, 1, length.out = 21)
  m <- rv_mat(8)
  meth <- function(type) {
    function(data, arg, ...) {
      mat <- as.matrix(tfd(data))
      ef <- cbind(rep(1, length(arg)), arg - mean(arg))
      ret <- list(
        mu = rep(0, length(arg)),
        efunctions = ef,
        scores = cbind(rowMeans(mat), 0),
        npc = 2,
        evalues = c(1, 1)
      )
      if (type == "df_ef") ret$efunctions <- as.data.frame(ef)
      if (type == "row_mu") ret$mu <- matrix(0, 1, length(arg))
      if (type == "df_scores") ret$scores <- as.data.frame(ret$scores)
      ret
    }
  }
  for (type in c("plain", "df_ef", "row_mu", "df_scores")) {
    fit <- tfb_fpc(m, arg = a, method = meth(type))
    expect_equal(
      unname(map_dbl(tf_evaluate(fit, arg = 0.5), 1)),
      rowMeans(m),
      info = type
    )
  }
  bad <- function(data, arg, ...) {
    ret <- meth("plain")(data, arg)
    ret$mu <- matrix(0, 2, length(arg))
    ret
  }
  expect_error(tfb_fpc(m, arg = a, method = bad), class = "tf_error_fpc_scores")
})

test_that("tf_rebase() warnings name positions in the input (#10)", {
  a <- seq(0, 1, length.out = 21)
  m <- rv_mat(8)
  x <- tfd(m, arg = a)
  xi <- tfd(
    map(1:8, \(i) if (i == 6) m[i, 1:2] else m[i, ]),
    arg = map(1:8, \(i) if (i == 6) a[1:2] else a)
  )
  xi[2] <- NA
  collect <- function(expr) {
    ws <- list()
    withCallingHandlers(
      expr,
      warning = \(w) {
        ws[[length(ws) + 1]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    ws
  }
  fp <- tfb_fpc(x)
  ws <- collect(re <- tf_rebase(xi, fp, arg = a[10:21]))
  w <- Filter(\(w) inherits(w, "tf_na_entries_created"), ws)
  expect_length(w, 1)
  expect_match(conditionMessage(w[[1]]), "Affected index: 6", fixed = TRUE)
  expect_identical(unname(which(is.na(re))), c(2L, 6L))
  sp <- tfb_spline(x, k = 8, verbose = FALSE)
  ws <- collect(tf_rebase(xi, sp))
  w <- Filter(\(w) grepl("Sparse data", conditionMessage(w)), ws)
  expect_length(w, 1)
  expect_match(conditionMessage(w[[1]]), "Affected entries: 6", fixed = TRUE)
})

# Council round 4 ---------------------------------------------------------------

test_that("rebasing onto tfb_mfpc: unscorable curves don't drop grid columns", {
  set.seed(4)
  g <- seq(0.25, 0.75, length.out = 11)
  mm <- matrix(rnorm(8 * 11), 8, 11)
  fit <- tfb_mfpc(tfd_mv(list(x = tfd(mm, arg = g), y = tfd(mm^2, arg = g))))
  dom <- c(0.25, 0.75)
  early <- g <= 0.6
  # curve 2: no value on the grid of x; curves 1 and 3 end early in y
  new <- tfd_mv(list(
    x = tfd(
      list(mm[1, ], c(1, 2), mm[3, ]),
      arg = list(g, c(0.26, 0.27), g),
      domain = dom
    ),
    y = tfd(
      list(mm[1, early]^2, mm[2, ]^2, mm[3, early]^2),
      arg = list(g[early], g, g[early]),
      domain = dom
    )
  ))
  expect_warning(
    re <- tf_rebase(new, fit),
    class = "tf_na_entries_created"
  )
  expect_identical(unname(is.na(re)), c(FALSE, TRUE, FALSE))
  kept <- tf_rebase(new[c(1, 3)], fit)
  expect_equal(
    unname(tf_mfpc_scores(re)[c(1, 3), ]),
    unname(tf_mfpc_scores(kept))
  )
})

test_that("custom FPC methods keep the names of their eigenfunctions", {
  m <- rv_mat(8)
  named_method <- function(data, arg, ...) {
    mat <- as.matrix(tfd(data))
    mu <- colMeans(mat)
    ef <- svd(sweep(mat, 2, mu))$v[, 1:2]
    colnames(ef) <- c("ef1", "ef2")
    list(
      mu = mu,
      efunctions = ef,
      scores = sweep(mat, 2, mu) %*% ef,
      npc = 2,
      evalues = c(1, 1),
      # selects the eigenfunctions by name
      scoring_function = function(data, efunctions, mean, weights) {
        sweep(data, 2, mean) %*% efunctions[, c("ef1", "ef2")]
      }
    )
  }
  fit <- tfb_fpc(m, arg = rv_arg, method = named_method)
  re <- tf_rebase(tfd(m, arg = rv_arg), fit)
  expect_equal(as.matrix(re), as.matrix(fit))
})

test_that("infinite values abort tfb_mfpc() fits and rebasing", {
  m <- rv_mat(8)
  m_inf <- m
  m_inf[2, 5] <- Inf
  mv <- tfd_mv(list(x = tfd(m, arg = rv_arg), y = tfd(m_inf, arg = rv_arg)))
  expect_error(tfb_mfpc(mv), class = "tf_error_nonfinite_values")
  fit <- tfb_mfpc(tfd_mv(list(
    x = tfd(m, arg = rv_arg),
    y = tfd(m^2, arg = rv_arg)
  )))
  expect_error(tf_rebase(mv, fit), class = "tf_error_nonfinite_values")
})

test_that("all-NA rebase: requested grids are used exactly", {
  set.seed(7)
  g <- 1e9 + seq(0, 100, by = 5)
  x <- tfd(matrix(rnorm(6 * 21), 6, 21), arg = g)
  all_na <- x[1:2]
  all_na[1:2] <- NA
  shifted <- g
  shifted[2:20] <- shifted[2:20] + 1
  for (basis in list(tfb_spline(x, k = 8, verbose = FALSE), tfb_fpc(x))) {
    rb <- tf_rebase(all_na, basis, arg = shifted)
    expect_identical(tf_arg(rb), shifted)
  }
  # tfb_fpc: the domain of an all-NA and a partly NA batch on a sub-grid agree
  x <- tfd(rv_mat(8), arg = rv_arg)
  fp <- tfb_fpc(x)
  sub <- rv_arg[3:19]
  part <- x[1:3]
  part[2] <- NA
  all_na <- x[1:2]
  all_na[1:2] <- NA
  rb_part <- suppressWarnings(
    tf_rebase(part, fp, arg = sub),
    classes = "rlang_warning"
  )
  rb_na <- tf_rebase(all_na, fp, arg = sub)
  expect_identical(tf_arg(rb_na), tf_arg(rb_part))
  expect_identical(tf_domain(rb_na), tf_domain(rb_part))
  both <- c(rb_part, rb_na)
  expect_length(both, 5)
  expect_identical(unname(is.na(both)), c(FALSE, TRUE, FALSE, TRUE, TRUE))
})

test_that("all-NA input to non-Gaussian global splines builds the basis (D4)", {
  na3 <- matrix(NA_real_, 3, 21)
  for (global in c(FALSE, TRUE)) {
    expect_warning(
      x <- tfb_spline(
        na3,
        arg = rv_arg,
        k = 6,
        family = Gamma(link = "log"),
        global = global,
        verbose = FALSE
      ),
      class = "tf_na_entries_created"
    )
    expect_true(all(is.na(x)))
    expect_identical(tf_arg(x), rv_arg)
  }
})

test_that("all-NA rebase onto tfb_fpc at a single `arg` gives a valid object", {
  x <- tfd(rv_mat(8), arg = rv_arg)
  fp <- tfb_fpc(x)
  all_na <- x[1:3]
  all_na[1:3] <- NA
  rb <- tf_rebase(all_na, fp, arg = 0.5)
  expect_identical(tf_domain(rb), tf_domain(fp))
  expect_true(all(is.na(rb)))
  expect_true(all(is.na(tfd(rb))))
  # functions with values abort informatively there, as on main
  expect_error(
    tf_rebase(x[1:3], fp, arg = 0.5),
    "Can't infer the `domain` from a single `arg` value"
  )
})
