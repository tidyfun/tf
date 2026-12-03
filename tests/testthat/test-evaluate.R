source(system.file("testdata", "make-test-data.R", package = "tf"))

test_that("tf_evaluate.tfd works for regular", {
  expect_identical(tf_evaluate(smoo), tf_evaluations(smoo))
  expect_identical(tf_evaluate(smoo, arg = tf_arg(smoo)), tf_evaluations(smoo))
  expect_identical(tf_evaluate(smoo, arg = 0.5), tf_evaluate(smoo, 0.5))
})

test_that("tf_evaluate.tfd works for irregular", {
  expect_identical(tf_evaluate(irr), tf_evaluations(irr))
  expect_identical(tf_evaluate(irr, arg = tf_arg(irr)), tf_evaluations(irr))
  expect_identical(tf_evaluate(irr, arg = 0.5), tf_evaluate(irr, 0.5))
})

test_that("tf_evaluate.tfb works", {
  smoo_tfb <- suppressMessages({
    capture.output(smoo_tfb <- tfb(smoo, penalized = FALSE, verbose = FALSE))
    smoo_tfb
  })
  expect_identical(tf_evaluate(smoo_tfb), tf_evaluations(smoo_tfb))
  expect_equal(
    tf_evaluate(smoo_tfb, arg = tf_arg(smoo_tfb)),
    tf_evaluations(smoo_tfb)
  )
  expect_equal(tf_evaluate(smoo_tfb, arg = 0.5), tf_evaluate(smoo_tfb, 0.5))
})

test_that("tf_evaluate.tfb keeps NA entries for shared arg", {
  t <- seq(0, 1, length.out = 51)
  mixed <- tfd(
    list(
      1 + abs(sin(2 * pi * t)),
      -1 - abs(cos(2 * pi * t)),
      1 + abs(sin(4 * pi * t))
    ),
    arg = t
  )
  b <- suppressWarnings(suppressMessages({
    capture.output(b <- tfb(mixed, k = 7, verbose = FALSE))
    b
  }))
  b_na <- suppressWarnings(log(b))

  eval_point <- tf_evaluate(b_na, arg = 0.5)
  expect_length(eval_point, length(b_na))
  expect_true(is.na(eval_point[[2]]))

  eval_grid <- tf_evaluate(b_na, arg = seq(0, 1, length.out = 5))
  expect_length(eval_grid, length(b_na))
  expect_equal(eval_grid[[2]], rep(NA_real_, 5))
})

test_that("tf_evaluate.tfd returns values at correct positions for duplicated args (#236)", {
  arg <- seq(0, 1, length.out = 11)
  x <- tfd(matrix(arg, nrow = 1), arg = arg)
  # duplicated unseen args must all be placed correctly
  expect_equal(
    tf_evaluate(x, c(0.25, 0.25, 0.35))[[1]],
    c(0.25, 0.25, 0.35)
  )
  # duplicated values, all unseen, more than one duplicate
  expect_equal(
    tf_evaluate(x, c(0.25, 0.25, 0.35, 0.35))[[1]],
    c(0.25, 0.25, 0.35, 0.35)
  )
  # `[` operator path reaches the same code
  expect_equal(as.numeric(x[1, c(0.25, 0.25, 0.35)]), c(0.25, 0.25, 0.35))
})

test_that("tf_evaluate.tfb works for a single off-grid arg value (#302)", {
  set.seed(1)
  x <- tf_rgp(3, arg = seq(0, 1, length.out = 21))
  fs <- tfb_spline(x, k = 8, verbose = FALSE)
  fp <- tfb_fpc(x)
  for (f in list(fs, fp)) {
    single <- tf_evaluate(f, arg = 0.123)
    expect_length(single, 3)
    expect_true(all(lengths(single) == 1))
    pair <- tf_evaluate(f, arg = c(0.123, 0.456))
    expect_equal(unlist(single), vapply(pair, `[`, numeric(1), 1))
    expect_equal(as.numeric(f[1, 0.123]), single[[1]])
    expect_equal(f[cbind(1:3, 0.123)], unname(unlist(single)))
  }
})

test_that("tf_evaluate.tfb with per-curve arg lists matches shared-arg results", {
  set.seed(2)
  x <- tf_rgp(4, arg = seq(0, 1, length.out = 21))
  f <- tfb_spline(x, k = 8, verbose = FALSE)
  f[2] <- NA
  args <- list(c(0.05, 0.5), 0.33, c(0.1, 0.9), c(0.05, 0.95))
  per_curve <- tf_evaluate(f, arg = args)
  expect_true(is.na(per_curve[[2]]))
  for (i in c(1, 3, 4)) {
    expect_equal(per_curve[[i]], tf_evaluate(f[i], arg = args[[i]])[[1]])
  }
})

test_that("evaluation on an empty arg is consistent across tf classes (#322)", {
  set.seed(322)
  x <- tf_rgp(3, arg = 11L)
  names(x) <- c("a", "b", "c")
  xs <- list(
    tfd_reg = x,
    tfd_irreg = tf_sparsify(x, dropout = 0.3),
    tfb_spline = tfb(x, k = 5, verbose = FALSE),
    tfb_fpc = tfb_fpc(x)
  )
  for (nm in names(xs)) {
    xs[[nm]][2] <- NA
    expect_identical(unname(is.na(xs[[nm]])), c(FALSE, TRUE, FALSE))
  }
  empty_evals <- setNames(rep(list(numeric(0)), 3), names(x))
  empty_mat <- structure(
    matrix(numeric(0), nrow = 3, ncol = 0, dimnames = list(names(x), NULL)),
    arg = numeric(0)
  )
  empty_df <- data_frame0(arg = numeric(0), value = numeric(0))
  for (nm in names(xs)) {
    f <- xs[[nm]]
    expect_identical(tf_evaluate(f, arg = numeric()), empty_evals, info = nm)
    expect_identical(
      tf_evaluate(f, arg = rep(list(numeric()), 3)),
      empty_evals,
      info = nm
    )
    expect_identical(f[, numeric()], empty_mat, info = nm)
    df_list <- f[, numeric(), matrix = FALSE]
    expect_named(df_list, names(x))
    for (d in df_list) {
      expect_identical(d, empty_df, info = nm)
    }
    # per-curve args mixing empty and non-empty grids: lengths & NA entry
    mixed <- tf_evaluate(f, arg = list(numeric(), c(0.2, 0.4), 0.5))
    expect_named(mixed, names(x))
    expect_identical(lengths(mixed), c(a = 0L, b = 2L, c = 1L), info = nm)
    expect_identical(mixed$b, c(NA_real_, NA_real_), info = nm)
    expect_equal(mixed$c, tf_evaluate(f[3], arg = 0.5)[[1]], info = nm)
    # evaluation vectors are never named, on any path
    per_curve <- tf_evaluate(f, arg = list(c(0.2, 0.5), 0.3, c(0.1, 0.9)))
    shared <- tf_evaluate(f, arg = c(0.2, 0.5))
    for (e in c(mixed, per_curve, shared)) {
      expect_null(names(e), info = nm)
    }
    expect_null(names(tf_evaluate(f[1], arg = c(0.2, 0.5))[[1]]), info = nm)
    expect_null(names(tf_evaluate(f[1], arg = 0.5)[[1]]), info = nm)
    if (is_tfb(f)) {
      # independent reference: basis matrix %*% coefficients
      ref <- drop(attr(f, "basis")(c(0.2, 0.5)) %*% coef(f)[[3]])
      expect_equal(shared[[3]], unname(ref), info = nm)
      expect_equal(
        per_curve[[1]],
        unname(drop(
          attr(f, "basis")(c(0.2, 0.5)) %*% coef(f)[[1]]
        )),
        info = nm
      )
    }
  }
  # tfb: shared-arg path still returns unnamed vectors of the right length
  fb <- xs$tfb_spline
  one <- tf_evaluate(fb, arg = 0.5)
  two <- tf_evaluate(fb, arg = c(0.5, 0.7))
  expect_identical(lengths(one), c(a = 1L, b = 1L, c = 1L))
  expect_identical(lengths(two), c(a = 2L, b = 2L, c = 2L))
  expect_null(names(one$a))
  expect_null(names(two$c))
  expect_identical(one$b, NA_real_)
  expect_equal(two$c[1], one$c)
})

test_that("empty arg with non-identity links and for prototypes (#322)", {
  g <- seq(0, 1, length.out = 12)
  x <- tfd(rbind(rep(c(0, 1), 6), rep(c(0, 0, 1), 4)), arg = g)
  for (fam in list(binomial(), poisson())) {
    b <- tfb_spline(x, k = 4, family = fam, verbose = FALSE) |>
      suppressMessages() |>
      suppressWarnings()
    # (unnamed: tfb_spline() keeps unnamed input unnamed since #319; was
    # list(`1` = numeric(0), `2` = numeric(0)))
    expect_identical(
      tf_evaluate(b, numeric()),
      list(numeric(0), numeric(0)),
      info = fam$family
    )
    mixed <- tf_evaluate(b, list(numeric(), 0.5))
    expect_identical(mixed[[1]], numeric(0), info = fam$family)
    # independent reference: inverse link of basis matrix %*% coefficients
    eta <- drop(attr(b, "basis")(0.5) %*% coef(b)[[2]])
    expect_equal(mixed[[2]], unname(fam$linkinv(eta)), info = fam$family)
    expect_identical(dim(b[, numeric()]), c(2L, 0L))
  }
  # length-0 prototypes evaluate like the tfd prototype
  protos <- suppressWarnings(list(tfb(), tfb_spline(), tfb_fpc()))
  for (proto in protos) {
    expect_identical(
      tf_evaluate(proto, arg = numeric()),
      tf_evaluate(tfd(), arg = numeric())
    )
    expect_identical(
      tf_evaluate(proto, arg = list()),
      tf_evaluate(tfd(), arg = list())
    )
    expect_identical(proto[, numeric()], tfd()[, numeric()])
    expect_identical(tf_evaluate(proto, arg = 0.5), list())
  }
})

test_that("tfb evaluation of zero-length slices and only-NA vectors (#322)", {
  set.seed(322)
  x <- tf_rgp(3, arg = 11L)
  names(x) <- c("a", "b", "c")
  fb <- tfb(x, k = 5, verbose = FALSE)
  for (a in list(0.5, numeric())) {
    # named zero-length list for named input, as for tfd and before #322
    for (f in list(fb, x)) {
      expect_identical(
        tf_evaluate(f[0], arg = a),
        setNames(list(), character(0))
      )
    }
    for (f in list(setNames(fb, NULL), setNames(x, NULL))) {
      expect_identical(tf_evaluate(f[0], arg = a), list())
    }
  }
  # vectors of NA entries without a basis (e.g. from rep() of a prototype)
  only_na <- list(
    suppressWarnings(rep(tfb(), length.out = 2)),
    suppressWarnings(rep(tfb_fpc(), length.out = 2)),
    suppressWarnings(rep(tfd(), length.out = 2))
  )
  for (f in only_na) {
    expect_identical(unname(is.na(f)), c(TRUE, TRUE))
    expect_identical(
      tf_evaluate(f, arg = numeric()),
      list(numeric(0), numeric(0))
    )
    expect_identical(tf_evaluate(f, arg = 0.5), list(NA_real_, NA_real_))
    expect_identical(
      tf_evaluate(f, arg = list(numeric(), c(0.2, 0.4))),
      list(numeric(0), c(NA_real_, NA_real_))
    )
  }
})

test_that("non-identity links with NA entries, empty and non-empty grids (#322)", {
  g <- seq(0, 1, length.out = 12)
  x <- tfd(
    rbind(rep(c(0, 1), 6), rep(c(0, 0, 1), 4), rep(c(1, 0, 0), 4)),
    arg = g
  )
  b <- tfb_spline(x, k = 4, family = binomial(), verbose = FALSE) |>
    suppressMessages() |>
    suppressWarnings()
  b[2] <- NA
  # (unnamed: tfb_spline() keeps unnamed input unnamed since #319; was
  # index names "1", "2", ...)
  expect_identical(
    tf_evaluate(b, numeric()),
    list(numeric(0), numeric(0), numeric(0))
  )
  eta <- function(i, a) drop(attr(b, "basis")(a) %*% coef(b)[[i]])
  shared <- tf_evaluate(b, c(0.25, 0.5))
  expect_equal(shared[[1]], unname(plogis(eta(1, c(0.25, 0.5)))))
  expect_identical(shared[[2]], c(NA_real_, NA_real_))
  expect_equal(shared[[3]], unname(plogis(eta(3, c(0.25, 0.5)))))
  mixed <- tf_evaluate(b, list(numeric(), 0.5, 0.75))
  expect_identical(lengths(mixed), c(0L, 1L, 1L))
  expect_identical(mixed[[2]], NA_real_)
  expect_equal(mixed[[3]], unname(plogis(eta(3, 0.75))))
  # as.matrix() on an empty grid: a 3 x 0 matrix
  m <- as.matrix(b, arg = numeric())
  expect_identical(
    m,
    structure(
      matrix(numeric(0), 3, 0, dimnames = list(NULL, NULL)),
      arg = numeric(0)
    )
  )
})

test_that("all-NA fitted tfb: link applied, arg still checked (#322)", {
  g <- seq(0, 1, length.out = 12)
  x <- tfd(rbind(rep(c(0, 1), 6), rep(c(0, 0, 1), 4)), arg = g)
  fam <- binomial()
  fam$linkinv <- function(eta) ifelse(is.na(eta), -999, plogis(eta))
  b <- tfb_spline(x, k = 4, family = fam, verbose = FALSE) |>
    suppressMessages() |>
    suppressWarnings()
  b_na <- b
  b_na[1:2] <- NA
  # the inverse link sees the NA evaluations, as for partly NA objects
  # (unnamed: tfb_spline() keeps unnamed input unnamed since #319; was
  # index names "1", "2", ...)
  expect_identical(tf_evaluate(b_na, 2 / 11), list(-999, -999))
  expect_identical(
    tf_evaluate(b_na, list(numeric(), c(0, 1))),
    list(numeric(0), c(-999, -999))
  )
  b_one <- b
  b_one[1] <- NA
  expect_identical(tf_evaluate(b_one, 2 / 11)[[1]], -999)
  names(b_na) <- c("a", "b")
  expect_identical(tf_evaluate(b_na, 0.5), list(a = -999, b = -999))
  # standard links: NA stays NA
  b2 <- tfb_spline(x, k = 4, family = binomial(), verbose = FALSE) |>
    suppressMessages() |>
    suppressWarnings()
  b2[1:2] <- NA
  names(b2) <- c("a", "b")
  expect_identical(
    tf_evaluate(b2, c(0, 0.5)),
    list(a = c(NA_real_, NA_real_), b = c(NA_real_, NA_real_))
  )
  # invalid arg still aborts
  expect_error(tf_evaluate(b2, list(0.5, 0.5, 0.5)))
  expect_error(tf_evaluate(b2, 2))
  expect_error(tf_evaluate(b_na, -1))
})

test_that("tf_evaluate.tfb applies inverse links of non-list families (#322)", {
  # environment-backed family objects are accepted by tfb_spline()
  fam <- list2env(gaussian())
  fam$linkinv <- function(eta) eta + 10
  b <- tfb_spline(
    tfd(1:6),
    k = 4,
    penalized = FALSE,
    verbose = FALSE,
    family = fam
  )
  expect_equal(tf_evaluate(b, 3)[[1]], 13)
  expect_equal(tf_evaluate(b, 3)[[1]], tf_evaluations(b)[[1]][3])
  # names of the basis matrix rows do not leak into evaluations
  b_re <- tfb_spline(
    tfd(rbind(1:6, (1:6)^2)),
    k = 4,
    bs = "re",
    penalized = FALSE,
    verbose = FALSE
  )
  ev <- tf_evaluate(b_re, list(2:3, 3:4))
  expect_null(names(ev[[1]]))
  expect_null(names(tf_evaluate(b_re[1], 2:3)[[1]]))
  expect_equal(ev[[1]], tf_evaluations(b_re)[[1]][2:3], ignore_attr = TRUE)
})
