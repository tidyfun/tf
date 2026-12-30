set.seed(12)
g <- 201
from <- -3.5
to <- 3.5
domain <- c(from, to)
grid <- seq(from, to, length.out = g)
dgrid <- seq(from + 0.5, to - 0.5, length.out = 50)

eval_irreg <- function(expression, g, domain) {
  args <- unique(round(sort(runif(g, domain[1], domain[2])), 3))
  f <- eval(expression, list(x = args))
  tfd(f, arg = args)
}

cubic <- tfd(grid^3, grid)
square <- 3 * tfd(grid^2, grid)
lin <- 6 * tfd(grid, grid)
cubic_irreg <- eval_irreg(expression(x^3), g, domain)
cubic_b <- tfb(cubic, k = 45, bs = "tp", verbose = FALSE)
square_irreg <- eval_irreg(expression(3 * x^2), g, domain)
square_b <- tfb(square, k = 45, bs = "tp", verbose = FALSE)

test_that("basic derivatives work", {
  dgrid <- seq(from + 0.5, to - 0.5, length.out = 50)

  expect_equal(tf_derive(cubic)[, dgrid], square[, dgrid], tolerance = 0.01)
  expect_equal(
    tf_derive(cubic_irreg)[, dgrid],
    square[, dgrid],
    tolerance = 0.1
  )
  expect_equal(
    tf_derive(cubic_b)[, dgrid],
    square[, dgrid],
    tolerance = 0.1,
    ignore_attr = TRUE
  )
  expect_equal(
    tf_derive(cubic, order = 2)[, dgrid],
    lin[, dgrid],
    tolerance = 0.1
  )
  expect_equal(
    tf_derive(cubic_irreg, order = 2)[, dgrid],
    lin[, dgrid],
    tolerance = 0.1
  )
  expect_equal(
    tf_derive(cubic_b, order = 2)[, dgrid],
    lin[, dgrid],
    tolerance = 0.1,
    ignore_attr = TRUE
  )
  expect_valid_tf(tf_derive(cubic))
  expect_valid_tf(tf_derive(cubic_irreg))
  expect_valid_tf(tf_derive(cubic_b))
})

test_that("basic definite integration works", {
  expect_equal(tf_integrate(square), to^3 - from^3, tolerance = 0.1)
  expect_equal(tf_integrate(square_irreg), to^3 - from^3, tolerance = 0.1)
  expect_equal(
    tf_integrate(square_b),
    to^3 - from^3,
    tolerance = 0.1,
    ignore_attr = TRUE
  )
})

test_that("basic antiderivatives work", {
  expect_equal(
    tf_integrate(square, definite = FALSE)[, dgrid],
    cubic[, dgrid] - from^3,
    tolerance = 0.1
  )
  expect_equal(
    tf_integrate(square_irreg, definite = FALSE)[, dgrid],
    cubic[, dgrid] - from^3,
    tolerance = 0.1
  )
  expect_equal(
    tf_integrate(square_b, definite = FALSE)[, dgrid],
    cubic[, dgrid] - from^3,
    tolerance = 0.1,
    ignore_attr = TRUE
  )
  expect_valid_tf(tf_integrate(square, definite = FALSE))
  expect_valid_tf(tf_integrate(square_irreg, definite = FALSE))
  expect_valid_tf(tf_integrate(square_b, definite = FALSE))
})

test_that("calculus works for tfb_spline with non-identity link", {
  set.seed(481)
  f_pos <- exp(tf_rgp(4, arg = grid, nugget = 0) / 4)
  f_link <- suppressMessages({
    capture.output(
      f_link <- tfb(
        f_pos,
        k = 35,
        bs = "tp",
        family = gaussian(link = "log"),
        verbose = FALSE
      )
    )
    f_link
  })

  d1 <- expect_no_error(suppressMessages(tf_derive(f_link, order = 1)))
  d2 <- expect_no_error(suppressMessages(tf_derive(f_link, order = 2)))
  d1_ref <- tf_derive(tfd(f_link), order = 1)
  d2_ref <- tf_derive(tfd(f_link), order = 2)
  expect_s3_class(d1, "tfd")
  expect_s3_class(d2, "tfd")
  expect_equal(d1[, dgrid], d1_ref[, dgrid], tolerance = 1e-8)
  expect_equal(d2[, dgrid], d2_ref[, dgrid], tolerance = 1e-8)

  i1 <- expect_no_error(suppressMessages(tf_integrate(
    f_link,
    definite = FALSE
  )))
  i1_ref <- tf_integrate(tfd(f_link), definite = FALSE)
  expect_s3_class(i1, "tfd")
  expect_equal(i1[, dgrid], i1_ref[, dgrid], tolerance = 1e-8)

  int_grid <- seq(-0.8, 0.8, length.out = 21)
  i2 <- expect_no_error(suppressMessages(tf_integrate(
    f_link,
    lower = -1,
    upper = 1,
    definite = FALSE
  )))
  i2_ref <- tf_integrate(tfd(f_link), lower = -1, upper = 1, definite = FALSE)
  expect_equal(i2[, int_grid], i2_ref[, int_grid], tolerance = 1e-5)
})

test_that("deriv & tf_integrate are reversible (approximately)", {
  set.seed(1337)
  f <- tf_rgp(10, arg = grid, nugget = 0)
  f <- f - f[, grid[1]] # start at  0
  f2 <- tf_integrate(tf_derive(f), definite = FALSE)
  f3 <- tf_derive(tf_integrate(f, definite = FALSE))
  expect_equal(f[, dgrid], f2[, dgrid], tolerance = 0.1)
  expect_equal(f[, dgrid], f3[, dgrid], tolerance = 0.1)

  expect_error(
    tf_integrate(tf_derive(tfb(f, verbose = FALSE)), definite = FALSE),
    "previously"
  )

  f_pc <- tfb_fpc(
    f[1:3, seq(tf_domain(f)[1], tf_domain(f)[2], length.out = 101)],
    smooth = FALSE,
    verbose = FALSE
  )
  f_pc2 <- tf_integrate(tf_derive(f_pc), definite = FALSE)
  f_pc3 <- tf_derive(tf_integrate(f_pc, definite = FALSE))
  expect_equal(f_pc[, dgrid], f_pc2[, dgrid], tolerance = 0.1)
  expect_equal(f_pc[, dgrid], f_pc3[, dgrid], tolerance = 0.1)
  expect_equal(tf_integrate(f_pc), tf_integrate(f[1:3]), tolerance = 0.01)
})

test_that("calculus methods are quiet and preserve existing NA entries", {
  f_na <- tf_rgp(4, arg = grid)
  f_na[2] <- f_na[2] * NA_real_

  d_na <- expect_no_warning(tf_derive(f_na))
  i_def <- expect_no_warning(tf_integrate(f_na))
  i_indef <- expect_no_warning(tf_integrate(f_na, definite = FALSE))

  expect_true(is.na(d_na[2]))
  expect_true(is.na(i_indef[2]))
  expect_true(is.na(i_def[2]))
})

test_that("tf_derive preserves grid and domain", {
  expect_equal(tf_arg(tf_derive(cubic)), tf_arg(cubic))
  expect_equal(tf_domain(tf_derive(cubic)), tf_domain(cubic))
  expect_equal(tf_domain(tf_derive(cubic, order = 2)), tf_domain(cubic))
  expect_equal(tf_domain(tf_derive(cubic_irreg)), tf_domain(cubic_irreg))
})

test_that("tf_derive works on 2-point and 3-point grids", {
  f2 <- tfd(c(1, 4), arg = c(0, 1))
  d2 <- tf_derive(f2)
  expect_equal(as.numeric(d2[, c(0, 1)]), c(3, 3))

  f3 <- tfd(c(0, 1, 4), arg = c(0, 1, 2))
  d3 <- tf_derive(f3)
  expect_equal(as.numeric(d3[, 1]), 2)
})

test_that("derivative at extremum is near zero", {
  # quadratic f(x) = -(x-2)^2 + 5 has extremum at x=2, f'(2) = 0
  qgrid <- seq(0, 4, length.out = 201)
  f_quad <- tfd(-(qgrid - 2)^2 + 5, arg = qgrid)
  f_deriv <- tf_derive(f_quad)
  expect_equal(as.numeric(f_deriv[, 2]), 0, tolerance = 1e-4)
})

test_that("tf_integrate antiderivative for irregular tfd does not crash (#237)", {
  set.seed(11)
  f <- tf_sparsify(tf_rgp(3))
  anti <- expect_no_error(tf_integrate(f, definite = FALSE))
  expect_s3_class(anti, "tfd")
  expect_length(anti, length(f))
  # cumsum-based antiderivative starts at 0 at each curve's first arg
  expect_equal(
    vapply(tf_evaluations(anti), `[`, numeric(1), 1),
    rep(0, length(anti)),
    ignore_attr = TRUE
  )
})
test_that("tf_integrate definite for irregular tfd is non-NA under defaults (#253)", {
  set.seed(11)
  f <- tf_sparsify(tf_rgp(3))
  res <- expect_no_warning(tf_integrate(f))
  expect_true(all(!is.na(res)))
  # compare to explicit per-curve limits: should agree exactly
  ranges <- lapply(tf_arg(f), range)
  lo <- vapply(ranges, `[`, numeric(1), 1)
  up <- vapply(ranges, `[`, numeric(1), 2)
  res_explicit <- tf_integrate(f, lower = lo, upper = up)
  expect_equal(unname(res), unname(res_explicit))
})

test_that("indefinite tf_integrate tolerates float-mismatched limits on irregular tfd", {
  set.seed(12)
  arg <- seq(0, 1, length.out = 11)
  x <- tf_rgp(3, arg = arg)
  keep <- list(1:11, c(1:5, 7:11), c(1:4, 6:11))
  xi <- tfd(
    Map(function(ev, i) ev[i], tf_evaluations(x), keep),
    arg = lapply(keep, function(i) arg[i])
  )
  expect_s3_class(xi, "tfd_irreg")
  # 0.3 float-mismatches the interior grid point 0.30000000000000004 from
  # seq(); the strict-comparison limit insertion used to keep both values,
  # silently constructing an invalid tfd whose per-curve arg grid has
  # (almost-)duplicate values
  anti <- tf_integrate(xi, lower = c(0.2, 0.2, 0.3), definite = FALSE)
  expect_true(all(unlist(lapply(tf_arg(anti), diff)) > 1e-8))
  # downstream use must not abort with "(Almost) non-unique `arg` values"
  expect_output(print(anti))
  ev <- expect_no_error(tf_evaluate(anti, arg = 0.5))
  expect_true(all(is.finite(unlist(ev))))
  # antiderivative starts at 0 at each curve's (snapped) lower limit
  expect_equal(
    vapply(tf_evaluations(anti), `[`, numeric(1), 1),
    rep(0, length(anti)),
    ignore_attr = TRUE
  )
})

test_that("tf_derive.tfd keeps the exact grid for non-round-tripping endpoints (#310)", {
  arg <- seq(0, 2 * pi, length.out = 101)
  f <- tfd(rbind(sin(arg), cos(arg)), arg = arg)
  df <- tf_derive(f)
  expect_identical(tf_arg(df), arg)
  expect_identical(tf_domain(df), tf_domain(f))
  expect_equal(as.numeric(df[1, pi]), cos(pi), tolerance = 1e-3)
  expect_s3_class(tf_derive(f, order = 2), "tfd")
})

test_that("indefinite integrals of irregular tfd named like rbind() formals (#322)", {
  args <- list(c(0, 0.5, 1), c(0, 0.25, 1))
  f <- tfd(args, arg = args) # f(t) = t
  nms <- c("deparse.level", "make.row.names")
  named <- setNames(f, nms)
  int_named <- tf_integrate(named, definite = FALSE)
  int_ref <- tf_integrate(f, definite = FALSE)
  expect_named(int_named, nms)
  expect_identical(tf_domain(int_named), c(0, 1))
  expect_identical(tf_domain(int_named), tf_domain(int_ref))
  expect_equal(tf_arg(int_named), setNames(args, nms))
  expect_equal(
    tf_evaluations(int_named),
    list(deparse.level = c(0, 0.125, 0.5), make.row.names = c(0, 0.03125, 0.5))
  )
  expect_equal(
    unname(tf_evaluations(int_named)),
    unname(tf_evaluations(int_ref))
  )
})

test_that("tf_derive & tf_integrate for tfb_spline store the new arg", {
  set.seed(327)
  f <- tfb(tf_rgp(3), k = 10, verbose = FALSE)
  grid <- seq(0, 1, length.out = 21)
  results <- list(
    tf_derive(f, arg = grid),
    tf_derive(f, arg = grid, order = 2),
    tf_integrate(f, arg = grid, definite = FALSE)
  )
  for (res in results) {
    expect_identical(tf_arg(res), grid)
    expect_identical(nrow(attr(res, "basis_matrix")), length(grid))
    expect_identical(dim(as.matrix(res)), c(3L, length(grid)))
  }
  # same derivative as on the original (finer) grid
  fine <- tf_derive(f, arg = seq(0, 1, length.out = 201))
  expect_equal(
    as.matrix(results[[1]]),
    as.matrix(fine, arg = grid),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )

  # integration limits inside the domain become part of the grid
  int <- tf_integrate(f, lower = 0.205, upper = 0.795, definite = FALSE)
  expect_identical(range(tf_arg(int)), c(0.205, 0.795))
  expect_identical(ncol(as.matrix(int)), length(tf_arg(int)))
})

# reference: integrals / derivatives of the evaluated splines on a fine grid
numeric_antiderivative <- function(f, at, lower = 0) {
  fine <- seq(0, 1, length.out = 4001)
  evals <- tf_evaluate(f, arg = fine)
  unname(lapply(evals, \(y) {
    integral <- cumsum(quad_trapez(fine, y))
    approx(fine, integral, at)$y - approx(fine, integral, lower)$y
  }))
}

test_that("antiderivatives of tfb_spline are correct on and off the grid (#328)", {
  set.seed(328)
  grid <- seq(0, 1, length.out = 51)
  x <- tf_rgp(2, arg = grid)
  off_grid <- c(0.013, 0.137, 0.333, 0.61, 0.887)
  for (bs in c("cr", "tp", "ds", "ps", "bs", "gp")) {
    f <- suppressMessages(tfb(x, bs = bs, k = 12, verbose = FALSE))
    int <- tf_integrate(f, definite = FALSE)
    expect_identical(tf_arg(int), grid)
    for (at in list(grid, off_grid, 0.137)) {
      expect_equal(
        unname(tf_evaluate(int, arg = at)),
        numeric_antiderivative(f, at),
        tolerance = 1e-5,
        info = bs
      )
    }
    # integration limits inside the domain
    int <- tf_integrate(f, lower = 0.205, upper = 0.795, definite = FALSE)
    at <- c(0.205, 0.31, 0.5, 0.795)
    expect_equal(
      unname(tf_evaluate(int, arg = at)),
      numeric_antiderivative(f, at, lower = 0.205),
      tolerance = 1e-5,
      info = bs
    )
  }
})

test_that("antiderivatives of tfb_spline don't depend on other points (#328)", {
  g <- seq(0, 1, length.out = 11)
  x <- tfd(rbind(sin(2 * pi * g), cos(2 * pi * g), sin(3 * pi * g)), arg = g)
  f <- tfb(x, bs = "cr", k = 6, penalized = FALSE, verbose = FALSE)
  int <- tf_derive(f, order = -1)
  at <- c(0, 0.13, 0.2, 0.38, 0.51, 0.7, 0.83, 1)
  ref <- lapply(1:3, \(i) {
    vapply(at, \(a) tf_evaluate(int[i], arg = a)[[1]], numeric(1))
  })
  expect_equal(unname(tf_evaluate(int, arg = at)), ref)
  expect_equal(unname(tf_evaluations(tf_interpolate(int, arg = at))), ref)
  expect_equal(unname(tf_evaluations(tfd(int, arg = at))), ref)
  # per-function args
  per_function <- tf_evaluate(int, arg = list(at, at[c(2, 5)], at[4]))
  expect_equal(
    unname(per_function),
    list(ref[[1]], ref[[2]][c(2, 5)], ref[[3]][4])
  )
  # the grid of the antiderivative does not affect its values
  int_coarse <- tf_integrate(f, arg = c(0, 0.4, 1), definite = FALSE)
  expect_equal(unname(tf_evaluate(int_coarse, arg = at)), ref)
})

test_that("integration limits snap to the grid for tfb_spline", {
  set.seed(328)
  grid <- seq(0, 1, by = 0.1) # grid[4] != 0.3
  f <- tfb(tf_rgp(2, arg = grid), k = 6, verbose = FALSE)
  int <- tf_integrate(f, lower = 0.3, upper = 0.7, definite = FALSE)
  expect_identical(tf_arg(int), grid[4:8])
  expect_s3_class(tfd(int), "tfd_reg")
})

test_that("tf_derive.tfb_spline keeps the knots for a new arg (#328)", {
  set.seed(328)
  x <- tf_rgp(2, arg = seq(0, 1, length.out = 51))
  at <- c(0.05, 0.21, 0.5, 0.77, 0.93)
  for (bs in c("cr", "tp", "ps")) {
    f <- tfb(x, bs = bs, k = 12, verbose = FALSE)
    ref <- tf_evaluate(tf_derive(f), arg = at)
    args <- list(sort(c(0, 1, seq(0.02, 0.98, length.out = 25)^3)), at)
    for (arg in args) {
      expect_equal(
        tf_evaluate(tf_derive(f, arg = arg), arg = at),
        ref,
        tolerance = 1e-3,
        info = bs
      )
    }
  }
})

test_that("coarse grids preserve distinct spline integration limits", {
  g <- seq(0, 1, length.out = 51)
  f <- tfb(
    tfd(g, arg = g),
    bs = "cr",
    k = 10,
    penalized = FALSE,
    verbose = FALSE
  )
  for (upper in c(0.95, 0.075)) {
    int <- tf_integrate(
      f,
      arg = c(0, 1),
      lower = 0.05,
      upper = upper,
      definite = FALSE
    )
    expect_identical(tf_arg(int), c(0.05, upper))
    expect_equal(tf_evaluate(int, arg = upper)[[1]], (upper^2 - 0.05^2) / 2)
  }
})

test_that("spline derivatives work on clustered and singleton grids", {
  g <- seq(0, 1, length.out = 51)
  f <- tfb(
    tfd(g, arg = g),
    bs = "cr",
    k = 10,
    penalized = FALSE,
    verbose = FALSE
  )
  for (at in list(c(0.49, 0.5, 0.50000001, 0.51), 0.5)) {
    for (order in 1:2) {
      d <- tf_derive(f, arg = at, order = order)
      expect_equal(
        tf_evaluations(d)[[1]],
        rep(2 - order, length(at)),
        tolerance = 1e-6
      )
    }
  }
})

test_that("integration limits snap to the grid far from 0", {
  for (offset in c(0, 10, 2000, 1e6)) {
    grid <- offset + seq(0, 1, by = 0.1)
    x <- tfd(rbind(sin(grid), cos(grid)), arg = grid)
    f <- tfb(x, k = 6, verbose = FALSE)
    # a few units in the last place below / above a grid point
    noise <- 4 * 2^(floor(log2(grid[4])) - 52)
    for (lower in grid[4] + c(-noise, noise)) {
      expect_false(lower == grid[4])
      for (y in list(x, f)) {
        int <- tf_integrate(y, lower = lower, definite = FALSE)
        expect_identical(tf_arg(int), grid[4:11])
      }
    }
  }
})

test_that("spline derivatives on subgrids retain the fitted domain", {
  g <- seq(0, 1, length.out = 51)
  f <- tfb(
    tfd(g, arg = g),
    bs = "cr",
    k = 10,
    penalized = FALSE,
    verbose = FALSE
  )
  for (at in list(c(0.2, 0.8), 0.5)) {
    for (order in 1:2) {
      d <- tf_derive(f, arg = at, order = order)
      expect_identical(tf_domain(d), tf_domain(f))
      expect_equal(tf_evaluate(d, arg = 0.1)[[1]], 2 - order, tolerance = 1e-6)
      expect_identical(tf_domain(tfd(d)), tf_domain(f))
    }
  }
})

test_that("singleton spline antiderivatives are zero at the requested point", {
  g <- seq(0, 1, length.out = 51)
  f <- tfb(
    tfd(g, arg = g),
    bs = "cr",
    k = 10,
    penalized = FALSE,
    verbose = FALSE
  )
  at <- c(0, 0.25, 0.75, 1)
  for (origin in c(0, 0.53, 1)) {
    int <- tf_derive(f, arg = origin, order = -1)
    expect_identical(tf_domain(tfd(int)), tf_domain(f))
    expect_equal(tf_evaluations(int)[[1]], 0)
    expect_equal(tf_evaluate(int, arg = at)[[1]], (at^2 - origin^2) / 2)
  }
})

test_that("spline derivatives use representable steps on shifted domains", {
  x <- seq(0, 1, length.out = 51)
  for (offset in c(1e9, 1e11, -1e13)) {
    g <- offset + x
    f <- tfb(
      tfd(g - offset, arg = g),
      bs = "cr",
      k = 10,
      penalized = FALSE,
      verbose = FALSE
    )
    d <- tf_derive(f)
    expect_equal(tf_evaluations(d)[[1]], rep(1, length(g)), tolerance = 1e-6)
  }
})

test_that("second differences resolve curvature far from zero", {
  offset <- -1e13
  g <- offset + seq(0, 1, length.out = 51)
  f <- tfb(
    tfd((g - offset)^2, arg = g),
    bs = "bs",
    k = 10,
    penalized = FALSE,
    verbose = FALSE
  )
  d <- tf_derive(f, arg = offset + 0.5, order = 2)
  expect_equal(tf_evaluations(d)[[1]], 2, tolerance = 1e-6)
})

test_that("snapping preserves narrow integration intervals", {
  g <- seq(0, 1, length.out = 51)
  x <- tfd(g, arg = g)
  f <- tfb(x, bs = "cr", k = 10, penalized = FALSE, verbose = FALSE)
  limits <- 0.5 + c(-1e-9, 1e-9)
  for (y in list(x, f)) {
    int <- tf_integrate(
      y,
      lower = limits[1],
      upper = limits[2],
      definite = FALSE
    )
    expect_identical(tf_domain(int), limits)
    expect_equal(tail(tf_evaluations(int)[[1]], 1) / diff(limits), 0.5)
  }
})

test_that("response-scale integration uses snapped limits throughout", {
  g <- seq(0, 1, length.out = 101)
  x <- tfd(exp(sin(2 * pi * g)), arg = g)
  f <- tfb(x, family = Gamma(link = "log"), k = 10, verbose = FALSE)
  int <- suppressMessages(tf_integrate(
    f,
    lower = 0.5 - 1e-9,
    upper = 0.51 + 1e-9,
    definite = FALSE
  ))
  expect_identical(tf_arg(int), g[51:52])
})
