test_that("tf_rebase works component-wise for tf_mv", {
  set.seed(1)
  f <- tfd_mv(list(x = tf_rgp(4, arg = 101L), y = tf_rgp(4, arg = 101L)))
  # rebase to a spline basis -> tfb_mv (basis spec comes from basis_from)
  basis_from <- tfb(tf_rgp(1), k = 25, verbose = FALSE)
  tb <- tf_rebase(f, basis_from)
  expect_s3_class(tb, "tfb_mv")
  expect_identical(tf_ncomp(tb), 2L)
  expect_equal(tb$x, tf_rebase(f$x, basis_from))
  expect_equal(tb$y, tf_rebase(f$y, basis_from))
  # rebase to a new tfd grid
  tfd_basis <- tfd(tf_rgp(1))
  g <- tf_rebase(f, tfd_basis, arg = seq(0, 1, length.out = 21))
  expect_s3_class(g, "tfd_mv")
  expect_equal(tf_arg(g), seq(0, 1, length.out = 21))
  expect_equal(g$x, tf_rebase(f$x, tfd_basis, arg = seq(0, 1, length.out = 21)))
  expect_equal(g$y, tf_rebase(f$y, tfd_basis, arg = seq(0, 1, length.out = 21)))
})

test_that("tf_interpolate works component-wise for tf_mv", {
  set.seed(11)
  f <- tfd_mv(list(x = tf_rgp(3, arg = 11L), y = tf_rgp(3, arg = 11L)))
  arg <- seq(0, 1, length.out = 7)

  out <- tf_interpolate(f, arg = arg)

  expect_s3_class(out, "tfd_mv")
  expect_identical(tf_arg(out), arg)
  expect_equal(out$x, tf_interpolate(f$x, arg = arg))
  expect_equal(out$y, tf_interpolate(f$y, arg = arg))
})

test_that("tf_sparsify and tf_jiggle delegate to univariate methods for tf_mv", {
  set.seed(12)
  f <- tfd_mv(list(x = tf_rgp(3, arg = 21L), y = tf_rgp(3, arg = 21L)))

  set.seed(121)
  sp <- tf_sparsify(f, dropout = 0.3)
  set.seed(121)
  sp_x <- tf_sparsify(f$x, dropout = 0.3)
  set.seed(121)
  sp_y <- tf_sparsify(f$y, dropout = 0.3)
  expect_equal(sp$x, sp_x)
  expect_equal(sp$y, sp_y)
  expect_equal(tf_arg(sp$x), tf_arg(sp$y))

  set.seed(122)
  jig <- tf_jiggle(f, amount = 0.2)
  set.seed(122)
  jig_x <- tf_jiggle(f$x, amount = 0.2)
  set.seed(122)
  jig_y <- tf_jiggle(f$y, amount = 0.2)
  expect_equal(jig$x, jig_x)
  expect_equal(jig$y, jig_y)
  expect_equal(tf_arg(jig$x), tf_arg(jig$y))
})

test_that("tf_sparsify and tf_jiggle can operate independently per component", {
  set.seed(13)
  f <- tfd_mv(list(
    x = tf_rgp(3, arg = seq(0, 1, length.out = 21)),
    y = tf_rgp(3, arg = seq(0, 1, length.out = 31))
  ))

  expect_error(tf_sparsify(f), "same_arg = TRUE")
  expect_error(tf_jiggle(f), "same_arg = TRUE")
  expect_no_error(sp <- tf_sparsify(f, dropout = 0.3, same_arg = FALSE))
  expect_no_error(jig <- tf_jiggle(f, amount = 0.2, same_arg = FALSE))
  expect_s3_class(sp, "tfd_mv")
  expect_s3_class(jig, "tfd_mv")
})

test_that("tf_sparsify and tf_jiggle reuse random changes on shared irregular grids", {
  set.seed(131)
  x <- tf_sparsify(tf_rgp(3, arg = 21L), dropout = 0.2)
  y <- x + 1
  f <- tfd_mv(list(x = x, y = y))

  set.seed(132)
  sp <- tf_sparsify(f, dropout = 0.3)
  expect_equal(tf_arg(sp$x), tf_arg(sp$y))

  set.seed(133)
  jig <- tf_jiggle(f, amount = 0.2)
  expect_equal(tf_arg(jig$x), tf_arg(jig$y))
})

test_that("tf_sparsify and tf_jiggle handle zero-length inputs", {
  set.seed(14)
  x <- tf_rgp(3, arg = 11L)
  empty_x <- x[integer()]
  empty_mv <- tfd_mv(list(x = x, y = x))[integer()]

  expect_s3_class(tf_sparsify(empty_x), "tfd_irreg")
  expect_length(tf_sparsify(empty_x), 0L)
  expect_s3_class(tf_jiggle(empty_x), "tfd_irreg")
  expect_length(tf_jiggle(empty_x), 0L)

  sp <- tf_sparsify(empty_mv)
  jig <- tf_jiggle(empty_mv)
  expect_s3_class(sp, "tfd_mv")
  expect_s3_class(jig, "tfd_mv")
  expect_identical(vec_size(sp), 0L)
  expect_identical(vec_size(jig), 0L)
  expect_identical(tf_ncomp(sp), 2L)
  expect_identical(tf_ncomp(jig), 2L)
})

test_that("tf_derive is component-wise", {
  set.seed(2)
  f <- tfd_mv(list(x = tf_rgp(3), y = tf_rgp(3)))
  d <- tf_derive(f)
  expect_s3_class(d, "tfd_mv")
  expect_equal(
    tf_evaluations(d$x)[[1]],
    tf_evaluations(tf_derive(f$x))[[1]]
  )
  expect_equal(
    tf_evaluations(d$y)[[2]],
    tf_evaluations(tf_derive(f$y))[[2]]
  )
})

test_that("tf_integrate returns an n x d matrix (definite) or tfd_mv (indefinite)", {
  set.seed(3)
  f <- tfd_mv(list(x = tf_rgp(4), y = tf_rgp(4)))
  m <- tf_integrate(f)
  expect_true(is.matrix(m))
  expect_identical(dim(m), c(4L, 2L))
  expect_identical(colnames(m), c("x", "y"))
  expect_equal(m[, "x"], tf_integrate(f$x), ignore_attr = TRUE)
  expect_equal(m[, "y"], tf_integrate(f$y), ignore_attr = TRUE)
  ind <- tf_integrate(f, definite = FALSE)
  expect_s3_class(ind, "tfd_mv")
  expect_equal(ind$x, tf_integrate(f$x, definite = FALSE))
  expect_equal(ind$y, tf_integrate(f$y, definite = FALSE))
})

test_that("tf_zoom and tf_smooth are component-wise", {
  set.seed(4)
  f <- tfd_mv(list(x = tf_rgp(3), y = tf_rgp(3)))
  z <- tf_zoom(f, 0.25, 0.75)
  expect_s3_class(z, "tfd_mv")
  expect_true(all(tf_domain(z$x) == c(0.25, 0.75)))
  expect_equal(z$x, tf_zoom(f$x, 0.25, 0.75))
  expect_equal(z$y, tf_zoom(f$y, 0.25, 0.75))
  s <- tf_smooth(f, verbose = FALSE)
  expect_s3_class(s, "tfd_mv")
  expect_equal(s$x, tf_smooth(f$x, verbose = FALSE))
  expect_equal(s$y, tf_smooth(f$y, verbose = FALSE))
})

test_that("tf_warp / tf_align apply one shared warp to all components", {
  set.seed(5)
  t <- seq(0, 1, length.out = 101)
  n <- 4
  warp <- {
    w <- tf_rgp(n, arg = t)
    w <- exp(w - mean(w))
    tf_integrate(w, definite = FALSE) / tf_integrate(w)
  }
  f <- tfd_mv(list(x = tf_rgp(n, arg = t), y = tf_rgp(n, arg = t)))
  warped <- tf_warp(f, warp)
  expect_s3_class(warped, "tfd_mv")
  expect_identical(tf_ncomp(warped), 2L)
  # warping each component individually gives the same result
  expect_equal(
    tf_evaluations(warped$x)[[1]],
    tf_evaluations(tf_warp(f$x, warp))[[1]]
  )
  expect_equal(warped$y, tf_warp(f$y, warp))
  aligned <- tf_align(f, warp)
  expect_equal(aligned$x, tf_align(f$x, warp))
  expect_equal(aligned$y, tf_align(f$y, warp))
})

test_that("tf_register on tf_mv aligns all components with a shared warp", {
  t <- seq(0, 1, length.out = 101)
  shifts <- c(-0.08, -0.04, 0, 0.04, 0.08)
  bump <- function(shift) exp(-80 * (t - (0.5 + shift))^2)
  x <- tfd(t(sapply(shifts, bump)), arg = t)
  y <- tfd(t(sapply(shifts, \(shift) 0.5 * bump(shift))), arg = t)
  f <- tfd_mv(list(x = x, y = y))
  w <- suppressWarnings(suppressMessages(
    tf_estimate_warps(f, method = "affine", type = "shift")
  ))
  aligned <- suppressWarnings(suppressMessages(tf_align(f, w)))
  reg <- suppressWarnings(suppressMessages(
    tf_register(f, method = "affine", type = "shift")
  ))
  expect_s3_class(reg, "tf_registration")
  expect_s3_class(tf_aligned(reg), "tfd_mv")
  expect_s3_class(tf_template(reg), "tfd_mv")
  expect_s3_class(tf_inv_warps(reg), "tfd") # warps are univariate
  expect_identical(length(tf_inv_warps(reg)), 5L)
  # registration should reduce cross-curve (phase) variability
  meanvar <- function(mv) {
    mean(sapply(tf_components(mv), function(c) {
      suppressWarnings(mean(tf_evaluations(var(c))[[1]], na.rm = TRUE))
    }))
  }
  expect_lt(meanvar(aligned), 0.1 * meanvar(f))
  expect_equal(aligned$x, suppressWarnings(tf_align(x, w)))
  expect_equal(aligned$y, suppressWarnings(tf_align(y, w)))
  expect_equal(tf_aligned(reg), aligned)
})

test_that("SRVF registration for tf_mv applies one shared warp to every component", {
  skip_if_not_installed("fdasrvf")

  t <- seq(0, 1, length.out = 101)
  centers <- c(0.4, 0.5, 0.6)
  bump <- function(center) exp(-80 * (t - center)^2)
  x <- tfd(t(sapply(centers, bump)), arg = t)
  y <- tfd(t(sapply(centers, \(center) 0.5 * bump(center))), arg = t)
  f <- tfd_mv(list(x = x, y = y))

  w <- suppressWarnings(suppressMessages(
    tf_estimate_warps(f, method = "srvf")
  ))
  aligned <- suppressWarnings(suppressMessages(tf_align(f, w)))

  meanvar <- function(mv) {
    mean(sapply(tf_components(mv), function(comp) {
      suppressWarnings(mean(tf_evaluations(var(comp))[[1]], na.rm = TRUE))
    }))
  }

  expect_s3_class(w, "tfd")
  expect_s3_class(aligned, "tfd_mv")
  expect_lt(meanvar(aligned), 0.1 * meanvar(f))
  expect_equal(aligned$x, suppressWarnings(tf_align(x, w)))
  expect_equal(aligned$y, suppressWarnings(tf_align(y, w)))
})

test_that("tf_estimate_warps respects ref_component", {
  t <- seq(0, 1, length.out = 101)
  shifts <- c(-0.08, 0, 0.08)
  x <- tfd(t(sapply(shifts, \(s) exp(-80 * (t - (0.5 + s))^2))), arg = t)
  y <- tfd(t(sapply(shifts, \(s) exp(-80 * (t - (0.3 - s))^2))), arg = t)
  f <- tfd_mv(list(x = x, y = y))
  w_first <- suppressWarnings(suppressMessages(
    tf_estimate_warps(f, method = "affine", type = "shift")
  ))
  w_y <- suppressWarnings(suppressMessages(
    tf_estimate_warps(f, method = "affine", type = "shift", ref_component = "y")
  ))
  expect_s3_class(w_first, "tfd")
  expect_length(w_first, 3)
  expect_length(w_y, 3)
  expect_equal(
    as.matrix(w_first),
    as.matrix(suppressWarnings(suppressMessages(
      tf_estimate_warps(x, method = "affine", type = "shift")
    )))
  )
  expect_equal(
    as.matrix(w_y),
    as.matrix(suppressWarnings(suppressMessages(
      tf_estimate_warps(y, method = "affine", type = "shift")
    )))
  )
  expect_false(isTRUE(all.equal(as.matrix(w_first), as.matrix(w_y))))
})

# ---- tf_arclength ------------------------------------------------------------

test_that("tf_arclength on the unit circle returns ~ 2*pi", {
  t <- seq(0, 1, length.out = 401)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  expect_equal(tf_arclength(circ), 2 * pi, tolerance = 1e-2)
})

test_that("tf_arclength is vectorised over curves (k-loop has length 2*pi*k)", {
  t <- seq(0, 1, length.out = 401)
  ks <- 1:3
  xs <- tfd(do.call(rbind, lapply(ks, \(k) cos(2 * pi * k * t))), arg = t)
  ys <- tfd(do.call(rbind, lapply(ks, \(k) sin(2 * pi * k * t))), arg = t)
  mv <- tfd_mv(list(x = xs, y = ys))
  ls <- tf_arclength(mv)
  expect_length(ls, 3L)
  expect_equal(ls, 2 * pi * ks, tolerance = 5e-2)
})

test_that("tf_arclength definite = FALSE returns cumulative s(t) as a tfd", {
  t <- seq(0, 1, length.out = 401)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  s <- tf_arclength(circ, definite = FALSE)
  expect_s3_class(s, "tfd")
  expect_length(s, 1L)
  # s(0) = 0, s(0.5) = pi, s(1) = 2*pi (uniform-speed parameterisation)
  vals <- unlist(tf_evaluate(s, arg = c(0, 0.5, 1)))
  expect_equal(vals, c(0, pi, 2 * pi), tolerance = 1e-2)
})

test_that("tf_arclength respects lower / upper limits", {
  t <- seq(0, 1, length.out = 401)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  expect_equal(
    tf_arclength(circ, lower = 0, upper = 0.25),
    pi / 2,
    tolerance = 1e-2
  )
  expect_equal(
    tf_arclength(circ, lower = 0.25, upper = 0.75),
    pi,
    tolerance = 1e-2
  )
  expect_equal(tf_arclength(circ, lower = 0.5, upper = 0.5), 0)
  expect_equal(
    tf_arclength(circ, lower = 0.5, upper = 0.5, method = "derive"),
    0
  )
  point <- tfd_mv(
    list(
      x = tfd(matrix(1, nrow = 1), arg = 0.5, domain = c(0, 1)),
      y = tfd(matrix(2, nrow = 1), arg = 0.5, domain = c(0, 1))
    ),
    domain = c(0, 1)
  )
  expect_equal(tf_arclength(point), 0)
})

test_that("tf_arclength rejects limits outside the domain (both methods)", {
  t <- seq(0, 1, length.out = 41)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  # a zero-width interval *outside* the domain must error, not silently give 0
  expect_error(tf_arclength(circ, lower = 2, upper = 2), "within the domain")
  expect_error(
    tf_arclength(circ, lower = 2, upper = 2, method = "derive"),
    "within the domain"
  )
  expect_error(tf_arclength(circ, lower = -1, upper = 0.5), "within the domain")
  expect_error(tf_arclength(circ, lower = 0.5, upper = 5), "within the domain")
})

test_that("tf_arclength(definite = FALSE) rejects a zero-width interval", {
  t <- seq(0, 1, length.out = 41)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  expect_error(
    tf_arclength(circ, lower = 0.5, upper = 0.5, definite = FALSE),
    "zero-width"
  )
  # a proper interval still returns a cumulative tfd
  expect_s3_class(
    tf_arclength(circ, lower = 0.25, upper = 0.75, definite = FALSE),
    "tfd"
  )
})

test_that("tf_arclength polyline is more accurate than derive on raw tfd", {
  t <- seq(0, 1, length.out = 401)
  circ <- tfd_mv(list(
    x = tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t),
    y = tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  ))
  err_poly <- abs(tf_arclength(circ, method = "polyline") - 2 * pi)
  err_der <- abs(tf_arclength(circ, method = "derive") - 2 * pi)
  expect_lt(err_poly, err_der)
  # both still in the right ballpark
  expect_equal(tf_arclength(circ, method = "derive"), 2 * pi, tolerance = 1e-2)
})

test_that("tf_arclength works for a 3-d helix", {
  # one full turn of a unit-radius helix climbing 2pi*c in z over t in [0, 1]:
  # f(t) = (cos(2*pi*t), sin(2*pi*t), 2*pi*c*t)
  # arc length = sqrt((2*pi)^2 + (2*pi*c)^2) = 2*pi*sqrt(1 + c^2)
  t <- seq(0, 1, length.out = 401)
  c0 <- 0.5
  hx <- tfd(matrix(cos(2 * pi * t), nrow = 1), arg = t)
  hy <- tfd(matrix(sin(2 * pi * t), nrow = 1), arg = t)
  hz <- tfd(matrix(2 * pi * c0 * t, nrow = 1), arg = t)
  helix <- tfd_mv(list(x = hx, y = hy, z = hz))
  expect_equal(tf_arclength(helix), 2 * pi * sqrt(1 + c0^2), tolerance = 1e-2)
})

test_that("tf_arclength errors clearly when component domains only partially overlap", {
  x <- tfd(matrix(c(0, 1), nrow = 1), arg = c(0, 1))
  y <- tfd(matrix(c(0, 0.5, 1), nrow = 1), arg = c(0.5, 0.75, 1))
  expect_warning(f <- tfd_mv(list(x = x, y = y)), "Widening domain")

  expect_error(tf_arclength(f), "missing paired component")
  expect_equal(
    tf_arclength(f, lower = 0.5, upper = 1),
    sqrt(1.25),
    tolerance = 1e-8
  )
})

test_that("tf_integrate.tf_mv forwards explicit limits and arg per component", {
  arg <- seq(0, 1, length.out = 21)
  mv <- tfd_mv(list(
    x = tfd(matrix(rep(1, 21), nrow = 1), arg = arg),
    y = tfd(matrix(2 * arg, nrow = 1), arg = arg)
  ))
  part <- tf_integrate(mv, lower = 0.25, upper = 0.75)
  expect_equal(unname(part[1, ]), c(0.5, 0.5))
  coarse <- tf_integrate(mv, arg = seq(0, 1, length.out = 6))
  expect_equal(unname(coarse[1, ]), c(1, 1))
})

# --- tf_crosscov / tf_crosscor (#274) -----------------------------------------

test_that("tf_crosscov/tf_crosscor on tf_mv match the univariate pairs (#274)", {
  set.seed(274)
  x <- tf_rgp(4)
  names(x) <- letters[1:4]
  w <- tf_rgp(4)
  names(w) <- names(x)
  fm <- tfd_mv(list(u = x, v = x^2, w = w))
  comps <- tf_components(fm)
  cv <- tf_crosscov(fm)
  cr <- tf_crosscor(fm)
  expect_identical(dim(cv), c(4L, 3L, 3L))
  expect_identical(
    dimnames(cv),
    list(letters[1:4], c("u", "v", "w"), c("u", "v", "w"))
  )
  expect_identical(dimnames(cr), dimnames(cv))
  for (i in 1:3) {
    for (j in 1:3) {
      expect_equal(
        cv[, i, j],
        tf_crosscov(comps[[i]], comps[[j]]),
        ignore_attr = TRUE
      )
      expect_equal(
        cr[, i, j],
        tf_crosscor(comps[[i]], comps[[j]]),
        ignore_attr = TRUE
      )
    }
    # diagonal: function-wise variances
    expect_equal(cv[, i, i], tf_fvar(comps[[i]]), ignore_attr = TRUE)
    expect_equal(cr[, i, i], rep(1, 4), ignore_attr = TRUE)
  }
  expect_equal(cv, aperm(cv, c(1, 3, 2)))
  expect_equal(cr, aperm(cr, c(1, 3, 2)))
  expect_true(all(abs(cr) <= 1 + 1e-8))
  # single-argument form is the two-argument form with itself
  expect_identical(tf_crosscov(fm, fm), cv)
  expect_identical(tf_crosscor(fm, fm), cr)
})

test_that("tf_crosscov/tf_crosscor work between tf_mv and other tf (#274)", {
  set.seed(2741)
  fm <- tfd_mv(list(u = tf_rgp(3), v = tf_rgp(3)))
  gm <- tfd_mv(list(a = tf_rgp(3), b = tf_rgp(3), c = tf_rgp(3)))
  cv <- tf_crosscov(fm, gm)
  expect_identical(dim(cv), c(3L, 2L, 3L))
  expect_identical(dimnames(cv)[2:3], list(c("u", "v"), c("a", "b", "c")))
  expect_equal(cv[, "v", "c"], tf_crosscov(fm$v, gm$c), ignore_attr = TRUE)
  expect_equal(cv, aperm(tf_crosscov(gm, fm), c(1, 3, 2)))
  # univariate tf counts as a single component
  y <- tf_rgp(3)
  expect_identical(dim(tf_crosscov(fm, y)), c(3L, 2L, 1L))
  expect_identical(dim(tf_crosscor(y, fm)), c(3L, 1L, 2L))
  expect_equal(
    tf_crosscor(fm, y)[, "u", 1],
    tf_crosscor(fm$u, y),
    ignore_attr = TRUE
  )
  expect_equal(
    tf_crosscov(y, fm)[, 1, "v"],
    tf_crosscov(y, fm$v),
    ignore_attr = TRUE
  )
  # length-1 recycling as for univariate tf
  expect_identical(dim(tf_crosscov(fm, gm[1])), c(3L, 2L, 3L))
  expect_equal(
    tf_crosscov(fm, gm[1])[, "u", "a"],
    tf_crosscov(fm$u, gm$a[1]),
    ignore_attr = TRUE
  )
  # ... also for components with per-function grids
  irreg <- function() {
    tf_rgp(3) |> tf_jiggle() |> tfd(evaluator = tf_approx_fill_extend)
  }
  fi <- tfd_mv(list(u = irreg(), v = irreg()))
  for (f in list(tf_crosscov, tf_crosscor)) {
    expect_equal(
      f(fi, gm[1])[, "v", "b"],
      f(fi$v, gm$b[1]),
      ignore_attr = TRUE
    )
    expect_equal(f(fi, gm[1])[2, , ], f(fi[2], gm[1])[1, , ])
    expect_equal(f(fi[1], gm)[3, , ], f(fi[1], gm[3])[1, , ])
  }
  expect_error(tf_crosscov(fm, gm[1:2]), "length")
  other_domain <- tfd_mv(list(a = tf_rgp(3, arg = seq(0, 2, length.out = 51))))
  expect_error(tf_crosscov(fm, other_domain), "domain")
  expect_error(tf_crosscov(fm, 1:3))
})

test_that("tf_crosscov/tf_crosscor handle other tf_mv flavours (#274)", {
  set.seed(2742)
  x <- tf_rgp(3)
  # components on different grids: each pair uses the grid of x's component
  fm <- tfd_mv(list(
    u = x,
    v = tfd(tf_rgp(3), arg = seq(0, 1, length.out = 21))
  ))
  cv <- tf_crosscov(fm)
  expect_equal(cv[, "u", "v"], tf_crosscov(fm$u, fm$v), ignore_attr = TRUE)
  expect_equal(cv[, "v", "u"], tf_crosscov(fm$v, fm$u), ignore_attr = TRUE)
  expect_equal(cv[, "u", "v"], cv[, "v", "u"], tolerance = 0.05)
  # user-supplied arg
  arg <- seq(0, 1, length.out = 11)
  expect_equal(
    tf_crosscov(fm, arg = arg)[, "u", "v"],
    tf_crosscov(fm$u, fm$v, arg = arg),
    ignore_attr = TRUE
  )
  # basis representation
  suppressMessages(fb <- tfb_mv(tfd_mv(list(u = x, v = x^2)), k = 15))
  expect_equal(
    tf_crosscor(fb)[, "u", "v"],
    tf_crosscor(fb$u, fb$v),
    ignore_attr = TRUE
  )
  # NA functions, empty vectors, no components
  fna <- tfd_mv(list(u = x, v = x^2))
  fna[2] <- NA
  cv <- suppressWarnings(tf_crosscov(fna))
  expect_true(all(is.na(cv[2, , ])))
  expect_false(anyNA(cv[-2, , ]))
  expect_identical(dim(tf_crosscov(fna[0])), c(0L, 2L, 2L))
  expect_identical(dim(tf_crosscor(tfd_mv(list()))), c(0L, 0L, 0L))
})

test_that("tf_mv function-wise summaries give hand-computed values (#274)", {
  arg <- c(0, 0.5, 1)
  fm <- tfd_mv(list(u = tfd(arg, arg = arg), v = tfd(2 * arg, arg = arg)))
  expect_equal(
    tf_crosscov(fm)[1, , ],
    matrix(
      c(0.125, 0.25, 0.25, 0.5),
      2,
      dimnames = list(c("u", "v"), c("u", "v"))
    )
  )
  expect_equal(unname(tf_crosscor(fm)[1, , ]), matrix(1, 2, 2))
})

test_that("tf_mv summaries use component grids if names(x) == comp_names (#318)", {
  # all-irregular components sharing per-function grids: tf_arg(m) is a list
  # with one grid per *function*, named like the *components*
  g <- list(a = c(0, 0.2, 0.5, 1), b = c(0, 0.3, 0.4, 0.7, 0.9, 1))
  x <- tfd(list(a = c(0, 1, -1, 0), b = c(1, 0, 2, 0, -1, 0.5)), arg = g)
  m <- tfd_mv(list(a = x, b = x^2))
  expect_equal(tf_crosscov(m)[, "a", "a"], tf_fvar(x))
  expect_equal(tf_crosscov(m)[, "a", "b"], tf_crosscov(x, x^2))
  expect_equal(tf_crosscor(m)[, "b", "a"], tf_crosscor(x^2, x))
  expect_equal(tf_fvar(m)[, "a"], tf_fvar(x))
  expect_equal(tf_fmean(m)[, "b"], tf_fmean(x^2))
  expect_equal(tf_fsd(m)[, "a"], tf_fsd(x))
  expect_equal(tf_fmax(m)[, "a"], tf_fmax(x))
  expect_equal(tf_fmax(m)[, "b"], tf_fmax(x^2))
  expect_equal(tf_fmin(m)[, "a"], tf_fmin(x))
  expect_equal(tf_fmedian(m)[, "a"], tf_fmedian(x))
  expect_equal(lapply(tf_frange(m), \(r) r$a), tf_frange(x))
  expect_equal(lapply(tf_fwise(m, \(.x) .x$arg), \(r) r$b), g)
  # explicit per-function arg: unnamed list
  expect_equal(tf_fvar(m, arg = unname(tf_arg(m)))[, "a"], tf_fvar(x))
})

test_that("tf_crosscov/tf_crosscor on tf_mv take per-component arg lists", {
  set.seed(3184)
  fm <- tfd_mv(list(u = tf_rgp(3), v = tf_rgp(3)))
  arg_u <- seq(0, 1, length.out = 21)
  arg_v <- seq(0, 1, length.out = 11)
  for (f in list(tf_crosscov, tf_crosscor)) {
    res <- f(fm, arg = list(v = arg_v, u = arg_u))
    expect_equal(
      res[, "u", "v"],
      f(fm$u, fm$v, arg = arg_u),
      ignore_attr = TRUE
    )
    expect_equal(
      res[, "v", "u"],
      f(fm$v, fm$u, arg = arg_v),
      ignore_attr = TRUE
    )
  }
})

test_that("tf_crosscov/tf_crosscor on tf_mv: names, empty inputs, domains (#318)", {
  set.seed(3183)
  fm <- tfd_mv(list(u = tf_rgp(3), v = tf_rgp(3)))
  names(fm) <- c("f1", "f2", "f3")
  gm <- tfd_mv(list(a = tf_rgp(3), b = tf_rgp(3), c = tf_rgp(3)))
  names(gm) <- c("g1", "g2", "g3")
  expect_identical(
    dimnames(tf_crosscov(fm, gm[1])),
    list(c("f1", "f2", "f3"), c("u", "v"), c("a", "b", "c"))
  )
  expect_identical(dimnames(tf_crosscov(fm[1], gm))[[1]], c("g1", "g2", "g3"))
  expect_identical(
    dimnames(tf_crosscor(fm, tf_rgp(3))),
    list(c("f1", "f2", "f3"), c("u", "v"), NULL)
  )
  # empty inputs return empty arrays
  for (f in list(tf_crosscov, tf_crosscor)) {
    expect_identical(dim(f(fm[1], gm[0])), c(0L, 2L, 3L))
    expect_identical(dim(f(fm[0], gm[1])), c(0L, 2L, 3L))
    expect_identical(dim(f(tfd_mv(list(x = tfd(), y = tfd())))), c(0L, 2L, 2L))
  }
  fi <- tfd_mv(list(
    u = tf_rgp(3) |> tf_jiggle(),
    v = tf_rgp(3) |> tf_jiggle()
  ))
  expect_identical(dim(tf_crosscov(fi[0])), c(0L, 2L, 2L))
  # `arg` is validated also for empty inputs
  expect_error(tf_crosscov(fm[0], arg = c(-10, 10)))
  expect_error(tf_crosscov(fm$u[0], fm[1], arg = c(-10, 10)))
  expect_error(tf_crosscov(fm$u[1], fm[0], arg = c(-10, 10)))
  expect_error(tf_crosscor(fm[0], arg = list(u = c(0, 1), v = c(-10, 10))))
  expect_error(tf_crosscov(tfd_mv(list()), fm[1], arg = c(-10, 10)))
  expect_error(tf_crosscov(tfd_mv(list()), arg = "bad"))
  expect_error(tf_crosscov(tfd_mv(list()), fm[1], arg = c(1, 0)))
  expect_error(tf_crosscov(
    tfd_mv(list()),
    fm[1],
    arg = list(c(0, 1), c(0, 0.5))
  ))
  expect_identical(
    dim(tf_crosscov(tfd_mv(list()), arg = list())),
    c(0L, 0L, 0L)
  )
  expect_identical(
    dim(tf_crosscov(tfd_mv(list()), fm[1], arg = c(0, 1))),
    c(0L, 0L, 2L)
  )
  # integer and double domain endpoints are the same domain
  fd <- tfd_mv(list(
    a = tfd(0:2, arg = 0:2),
    b = tfd(c(0, 1, 2), arg = c(0, 1, 2))
  ))
  expect_equal(unname(tf_crosscov(fd)[1, , ]), matrix(tf_fvar(fd$a), 2, 2))
})
