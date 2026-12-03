source(system.file("testdata", "make-test-data.R", package = "tf"))

# check constructors from tfd, matrix, data.frame, list
test_that("tfb_spline defaults work for all kinds of regular input", {
  expect_s3_class(tfb_spline(smoo, verbose = FALSE), "tfb_spline")
  expect_message(tfb_spline(smoo), "100")
  expect_length(tfb_spline(smoo, verbose = FALSE), length(smoo))
  expect_equal(
    tf_evaluations(tfb_spline(smoo, verbose = FALSE)),
    tf_evaluations(smoo),
    tolerance = 1e-3
  )
  for (dat in list(smoo_list, smoo_matrix, smoo_df)) {
    smoo_ <- try(tfb_spline(dat, verbose = FALSE))
    expect_s3_class(smoo_, "tfb_spline")
    expect_length(smoo_, length(smoo))
    expect_equal(
      tf_evaluations(smoo_),
      tf_evaluations(smoo),
      tolerance = 1e-3,
      ignore_attr = TRUE
    )
    expect_valid_tf(smoo_)
  }
  expect_valid_tf(tfb_spline(smoo, verbose = FALSE))
})

test_that("tfb_spline works for fda::fd input", {
  skip_if_not_installed("fda")

  set.seed(1234)
  arg <- seq(0, 10, length.out = 100)
  i <- 5
  k <- 25
  data <- sapply(seq_len(i), \(i) sin(arg) + rnorm(length(arg), 0, 0.01))

  # b-splines
  basis <- fda::create.bspline.basis(rangeval = c(0, 10), nbasis = k)
  smoo_fda <- fda::smooth.basis(arg, data, basis)$fd
  expect_no_message(tfb_ <- tfb_spline(smoo_fda, arg = arg, verbose = FALSE))
  expect_s3_class(tfb_, "tfb_spline")
  expect_length(tfb_, i)
  expect_identical(attr(tfb_, "basis_args")$k, k)
  expect_identical(attr(tfb_, "basis_args")$bs, "bs")
  expect_identical(tf_domain(tfb_), c(0, 10))
  expect_equal(
    fda::eval.basis(arg, basis) %*% smoo_fda$coefs,
    as.matrix(tfb_) |> t(),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  # fourier
  basis <- fda::create.fourier.basis(
    rangeval = c(0, 10),
    nbasis = k,
    period = 10
  )
  smoo_fda <- fda::smooth.basis(arg, data, basis)$fd
  expect_no_message(tfb_ <- tfb_spline(smoo_fda, arg = arg, verbose = FALSE))
  expect_s3_class(tfb_, "tfb_spline")
  expect_length(tfb_, i)
  expect_identical(attr(tfb_, "basis_args")$k, k)
  expect_identical(attr(tfb_, "basis_args")$bs, "fourier")
  expect_identical(tf_domain(tfb_), c(0, 10))
  expect_equal(
    fda::eval.basis(arg, basis) %*% smoo_fda$coefs,
    as.matrix(tfb_) |> t(),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("tfb_spline works for fda::fdSmooth input", {
  skip_if_not_installed("fda")

  set.seed(1234)
  arg <- seq(0, 10, length.out = 100)
  i <- 5
  k <- 25
  data <- sapply(seq_len(i), \(i) sin(arg) + rnorm(length(arg), 0, 0.01))

  basis <- fda::create.bspline.basis(rangeval = c(0, 10), nbasis = k)
  smoo_fda <- fda::smooth.basis(arg, data, basis)
  tfb_fdsmooth <- tfb_spline(smoo_fda, verbose = FALSE)
  tfb_fd <- tfb_spline(smoo_fda$fd, arg = arg, verbose = FALSE)
  expect_identical(tfb_fdsmooth, tfb_fd)

  # custom arg vector
  expect_message(
    tfb_smooth <- tfb_spline(
      smoo_fda,
      arg = seq(0, 10, length.out = 50),
      verbose = TRUE
    )
  )
  expect_s3_class(tfb_smooth, "tfb_spline")
  expect_length(tf_arg(tfb_smooth), 50)
})

test_that("tfb_spline defaults work for all kinds of irregular input", {
  expect_warning(
    tfb_spline(irr, verbose = FALSE),
    "Sparse data"
  )
  expect_s3_class(
    tfb_spline(irr, verbose = FALSE) |> suppressWarnings(),
    "tfb_spline"
  )
  irr_tfb_1 <- tfb_spline(irr, verbose = FALSE) |> suppressWarnings()
  expect_length(irr_tfb_1, length(irr))
  expect_equal(
    tf_evaluations(irr_tfb_1),
    tfb_spline(irr_df, verbose = FALSE) |>
      tf_evaluations() |>
      suppressWarnings()
  )

  expect_warning(
    tfb_spline(irr_list, arg = tf_arg(irr), verbose = FALSE),
    "Sparse data"
  )
  irr_tfb_2 <- tfb_spline(irr_list, arg = tf_arg(irr), verbose = FALSE) |>
    suppressWarnings()
  expect_s3_class(irr_tfb_2, "tfb_spline")
  expect_length(irr_tfb_2, length(irr))
  expect_equal(
    tf_evaluate(irr_tfb_2, tf_arg(irr)),
    tf_evaluations(irr),
    tolerance = 1e-1
  )

  for (dat in list(irr_matrix, irr_df)) {
    expect_warning(
      tfb_spline(dat, verbose = FALSE),
      "Sparse data"
    )
    irr_tfb_ <- tfb_spline(dat, verbose = FALSE) |> suppressWarnings()
    expect_s3_class(irr_tfb_, "tfb_spline")
    expect_length(irr_tfb_, length(irr))
    expect_equal(
      tf_evaluate(irr_tfb_, tf_arg(irr)),
      tf_evaluations(irr),
      tolerance = 1e-1,
      ignore_attr = TRUE
    )
    expect_valid_tf(irr_tfb_)
  }
  expect_valid_tf(irr_tfb_1)
  expect_valid_tf(irr_tfb_2)
})

test_that("unpenalized tfb_spline works", {
  expect_error(
    tfb_spline(narrow, k = 11, penalized = FALSE, verbose = FALSE),
    "too sparse"
  )
  expect_s3_class(
    tfb_spline(narrow, k = 8, penalized = FALSE, verbose = FALSE),
    "tfb_spline"
  )
  expect_s3_class(
    tfb_spline(rough, k = 15, penalized = FALSE, verbose = FALSE),
    "tfb_spline"
  )

  expect_s3_class(
    tfb_spline(
      exp(smoo),
      family = Gamma(link = "log"),
      penalized = FALSE,
      verbose = FALSE
    ),
    "tfb_spline"
  )
  expect_s3_class(
    tfb_spline(
      narrow^3,
      family = scat(),
      k = 5,
      penalized = FALSE,
      verbose = FALSE
    ) |>
      suppressWarnings() |>
      suppressMessages(),
    "tfb_spline"
  )

  expect_equal(
    tfb_spline(irr, k = 11, penalized = FALSE, verbose = FALSE),
    tfb_spline(irr, k = 11, verbose = FALSE),
    tolerance = 1e-1,
    ignore_attr = TRUE
  )

  # GLM case: fitting on exp-scale and transforming back:
  actual <- tfb_spline(
    exp(smoo),
    family = gaussian(link = "log"),
    penalized = FALSE,
    verbose = FALSE
  ) |>
    tfd() |>
    log() |>
    as.matrix()
  expect_equal(actual, as.matrix(smoo), tolerance = 0.001)

  expect_message(
    try(
      tfb_spline(smoo[1], family = Gamma(link = "log"), penalized = FALSE),
      silent = TRUE
    ),
    "non-positive"
  )
  expect_error(
    suppressMessages(
      tfb_spline(smoo[1], family = Gamma(link = "log"), penalized = FALSE)
    ),
    "Basis representation failed"
  )

  approx_penalized <- abs(rough - tfd(tfb(rough, k = 40, verbose = FALSE))) |>
    as.matrix() |>
    sum()
  approx_unpenalized <- abs(
    rough - tfd(tfb(rough, k = 40, penalized = FALSE, verbose = FALSE))
  ) |>
    as.matrix() |>
    sum()
  expect_gt(approx_penalized, approx_unpenalized)
})

test_that("mgcv spline basis options work", {
  for (bs in c("tp", "ds", "gp", "ps")) {
    smoo_ <- try(tfb_spline(smoo, k = 21, bs = bs, verbose = FALSE))
    expect_s3_class(smoo_, "tfb_spline")
    expect_equal(tf_evaluations(smoo_), tf_evaluations(smoo), tolerance = 1e-2)
    smoo_spec <- environment(attr(smoo_, "basis"))$spec
    expect_equal(smoo_spec$bs.dim, 21)
    expect_s3_class(
      smoo_spec,
      class(smooth.construct(
        s(x, bs = bs),
        data = list(x = 1:40),
        knots = NULL
      ))
    )
    expect_valid_tf(smoo_)
  }
})

test_that("global and pre-specified smoothing options work", {
  rough_global <- try(tfb(rough, global = TRUE, k = 51, verbose = FALSE))
  expect_s3_class(rough_global, "tfb")
  expect_gt(
    system.time(
      tfb(c(rough, rough, rough), k = 51, verbose = FALSE)
    )["elapsed"],
    system.time(
      tfb(c(rough, rough, rough), k = 51, global = TRUE, verbose = FALSE)
    )["elapsed"]
  )

  expect_equal(
    tfb(rough, sp = 1e-15, k = 51, verbose = FALSE) |> tf_evaluations(),
    tfb(rough, penalized = FALSE, k = 51, verbose = FALSE) |> tf_evaluations()
  )
  expect_equal(
    tfb(rough, sp = 0.2, k = 75, verbose = FALSE) |>
      tf_evaluations() |>
      suppressMessages() |>
      suppressWarnings(),
    tfb(rough, sp = 0.2, k = 10, verbose = FALSE) |>
      tf_evaluations() |>
      suppressMessages() |>
      suppressWarnings(),
    tolerance = 1e-2
  )

  expect_equal(
    tfb(
      exp(rough),
      sp = 1e-15,
      k = 51,
      family = gaussian(link = "log"),
      verbose = FALSE
    ) |>
      tf_evaluations(),
    tfb(
      exp(rough),
      penalized = FALSE,
      k = 51,
      family = gaussian(link = "log"),
      verbose = FALSE
    ) |>
      tf_evaluations(),
    tolerance = 1e-3
  )
  expect_equal(
    tfb(
      exp(rough),
      sp = 0.2,
      k = 75,
      family = gaussian(link = "log"),
      verbose = FALSE
    ) |>
      tf_evaluations() |>
      suppressMessages() |>
      suppressWarnings(),
    tfb(
      exp(rough),
      sp = 0.2,
      k = 10,
      family = gaussian(link = "log"),
      verbose = FALSE
    ) |>
      tf_evaluations() |>
      suppressMessages() |>
      suppressWarnings(),
    tolerance = 1e-2
  )
})

test_that("tfb_spline inputs named like rbind()/cbind() formals (#322)", {
  nms <- c("deparse.level", "make.row.names")
  arg <- seq(0, 1, length.out = 6)
  vals <- list(sin(2 * arg), cos(2 * arg))
  ref <- tfb_spline(
    do.call(rbind, vals),
    arg = arg,
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  # list of vectors on a common grid (-> matrix method)
  from_vecs <- tfb_spline(
    setNames(vals, nms),
    arg = arg,
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_named(from_vecs, nms)
  expect_equal(tf_evaluations(from_vecs), setNames(tf_evaluations(ref), nms))
  # list of vectors on different grids (-> data.frame method)
  args <- list(arg, arg[-6])
  # (curve names come from `arg` here, as before #322; see #319)
  from_irreg <- tfb_spline(
    list(vals[[1]], vals[[2]][-6]),
    arg = setNames(args, nms),
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_named(from_irreg, nms)
  # independent reference: per-curve least squares fit on the fitted basis
  ys <- list(vals[[1]], vals[[2]][-6])
  ls_fit <- function(f, i) {
    X <- attr(f, "basis")(args[[i]])
    drop(X %*% qr.coef(qr(X), ys[[i]]))
  }
  for (i in 1:2) {
    expect_equal(
      tf_evaluate(from_irreg, arg = args[[i]])[[i]],
      ls_fit(from_irreg, i),
      tolerance = 1e-8
    )
  }
  # list of data.frames
  dfs <- map2(args, ys, \(a, v) data.frame(arg = a, value = v))
  from_dfs <- tfb_spline(
    setNames(dfs, nms),
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_named(from_dfs, nms)
  for (i in 1:2) {
    expect_equal(
      tf_evaluate(from_dfs, arg = args[[i]])[[i]],
      ls_fit(from_dfs, i),
      tolerance = 1e-8
    )
  }
  # long data.frame with such ids (unpenalized least squares on a regular grid)
  long <- data.frame(
    id = rep(nms, each = 6),
    arg = rep(arg, 2),
    value = unlist(vals)
  )
  from_long <- tfb_spline(long, k = 4, penalized = FALSE, verbose = FALSE)
  expect_named(from_long, nms)
  expect_equal(
    tf_evaluations(from_long),
    setNames(tf_evaluations(ref), nms),
    tolerance = 1e-8
  )
})

test_that("tfb constructors abort on ids that collide as labels (#322)", {
  arg <- seq(0, 1, length.out = 6)
  d <- data.frame(
    id = rep(c(1, 1 + 1e-15, 2), each = 6),
    arg = rep(arg, 3),
    value = c(sin(arg), cos(arg), arg)
  )
  expect_error(
    tfb_spline(d, k = 4, verbose = FALSE),
    "distinct as labels",
    class = "rlang_error"
  )
  expect_error(tfb_fpc(d), "distinct as labels")
  expect_error(fpc_wsvd(d), "distinct as labels")
  # unambiguous numeric ids still work and keep their order
  d$id <- rep(c(3, 1, 2), each = 6)
  f <- tfb_spline(d, k = 4, penalized = FALSE, verbose = FALSE)
  expect_named(f, c("3", "1", "2"))
  expect_equal(tf_evaluations(f)[["2"]], arg, tolerance = 1e-8)
})

test_that("tfb_spline.list: names of matrix entries and empty lists (#322)", {
  arg <- seq(0, 1, length.out = 6)
  m1 <- rbind(sin(arg), cos(arg))
  m2 <- rbind(arg + 0, arg^2)
  ref <- tfb_spline(
    rbind(m1, m2),
    arg = arg,
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  # list names are not used for matrix entries (as for rbind())
  from_mats <- tfb_spline(
    list(a = m1, b = m2),
    arg = arg,
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_length(from_mats, 4)
  expect_named(from_mats, c("1", "2", "3", "4"))
  expect_equal(tf_evaluations(from_mats), tf_evaluations(ref))
  # ... their row names are
  r1 <- matrix(sin(arg), nrow = 1, dimnames = list("r1", NULL))
  r2 <- matrix(cos(arg), nrow = 1, dimnames = list("r2", NULL))
  from_rows <- tfb_spline(
    list(r1, r2),
    arg = arg,
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_named(from_rows, c("r1", "r2"))
  expect_equal(
    unname(tf_evaluations(from_rows)),
    unname(tf_evaluations(ref)[1:2])
  )
  # empty lists give length-0 objects
  for (empty in list(list(), setNames(list(), character(0)))) {
    # (warns, as before #322)
    expect_warning(e <- tfb_spline(empty, verbose = FALSE), "prototype")
    expect_s3_class(e, "tfb_spline")
    expect_length(e, 0)
  }
})

test_that("tfb_spline.list on irregular grids: names as before #322", {
  # expected: output of tf 0.5.1 (before #322), except that names colliding
  # with formals of rbind.data.frame() errored there. List naming is to be
  # redefined in #319.
  g <- (0:5) / 5
  fit <- function(d, a) {
    tfb_spline(d, arg = a, k = 4, penalized = FALSE, verbose = FALSE)
  }
  data3 <- list(sin(g), cos(g[-6]), 2 * g[-1])
  arg3 <- list(g, g[-6], g[-1])
  # with an empty (NA) 2nd curve, which is dropped:
  data_e <- list(sin(g), numeric(), 2 * g[-1])
  arg_e <- list(g, numeric(), g[-1])
  cases <- list(
    list(nms = NULL, arg = c("1", "2", "3"), arg_e = c("1", "3")),
    list(nms = c("a", "b", "c"), arg = c("a", "b", "c"), arg_e = c("a", "c")),
    list(
      nms = c("", "", ""),
      arg = c("NA.", "NA..1", "NA..2"),
      arg_e = c("NA.", "NA..2")
    ),
    list(nms = c("a", NA, "c"), arg = c("a", "c"), arg_e = c("a", "c")),
    list(nms = c("a", "a", "b"), arg = c("a", "a.1", "b"), arg_e = c("a", "b")),
    list(nms = c("3", "1", "2"), arg = c("3", "1", "2"), arg_e = c("3", "2")),
    list(
      nms = c("deparse.level", "make.row.names", "c"),
      arg = c("deparse.level", "make.row.names", "c"),
      arg_e = c("deparse.level", "c")
    )
  )
  for (case in cases) {
    info <- deparse(case$nms)
    # names on `data` are not used on this path
    expect_named(fit(setNames(data3, case$nms), arg3), c("1", "2", "3"))
    expect_named(fit(setNames(data_e, case$nms), arg_e), c("1", "3"))
    # names on `arg` are
    on_arg <- fit(data3, setNames(arg3, case$nms))
    expect_identical(names(on_arg), case$arg, info = info)
    expect_identical(
      names(fit(data_e, setNames(arg_e, case$nms))),
      case$arg_e,
      info = info
    )
  }
  # values do not depend on the names
  ref <- fit(data3, arg3)
  odd <- fit(data3, setNames(arg3, cases[[7]]$nms))
  expect_equal(unname(tf_evaluations(odd)), unname(tf_evaluations(ref)))
})
