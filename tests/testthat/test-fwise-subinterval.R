# Function-wise summaries on a sub-interval of the domain: `arg` defines the
# interval of integration (trapezoidal rule on `arg`, divided by its length),
# independently of how re-gridding treats the domain (C16, #319: re-gridding
# with tfd(x, arg = ...) keeps the input domain).

fw_arg <- seq(0, 1, length.out = 21)
fw_trapz <- function(a, v) sum(trapezoid_weights(a) * v)
fw_ref <- function(x, y, arg) {
  arg_l <- if (is.list(arg)) arg else rep(list(arg), length(x))
  ex <- map2(seq_along(x), arg_l, \(i, a) tf_evaluate(x[i], arg = a)[[1]])
  ey <- map2(seq_along(y), arg_l, \(i, a) tf_evaluate(y[i], arg = a)[[1]])
  len <- map_dbl(arg_l, \(a) max(a) - min(a))
  mx <- map2_dbl(arg_l, ex, fw_trapz) / len
  my <- map2_dbl(arg_l, ey, fw_trapz) / len
  vx <- pmap_dbl(list(arg_l, ex, mx), \(a, e, m) fw_trapz(a, (e - m)^2)) / len
  vy <- pmap_dbl(list(arg_l, ey, my), \(a, e, m) fw_trapz(a, (e - m)^2)) / len
  cv <- pmap_dbl(
    list(arg_l, ex, ey, mx, my),
    \(a, e, f, m, n) fw_trapz(a, (e - m) * (f - n))
  ) /
    len
  list(
    fmean = mx,
    fvar = vx,
    fsd = sqrt(vx),
    crosscov = cv,
    crosscor = cv / sqrt(vx * vy)
  )
}
fw_check <- function(x, y, arg, info) {
  ref <- fw_ref(x, y, arg)
  expect_equal(unname(tf_fmean(x, arg = arg)), ref$fmean, info = info)
  expect_equal(unname(tf_fvar(x, arg = arg)), ref$fvar, info = info)
  expect_equal(unname(tf_fsd(x, arg = arg)), ref$fsd, info = info)
  expect_equal(unname(tf_crosscov(x, y, arg = arg)), ref$crosscov, info = info)
  expect_equal(unname(tf_crosscor(x, y, arg = arg)), ref$crosscor, info = info)
}

test_that("function-wise summaries on a sub-interval of the domain", {
  m <- t(vapply(1:3, \(i) sin(2 * pi * fw_arg + i) + i * fw_arg, numeric(21)))
  x <- tfd(m, arg = fw_arg)
  y <- tfd(m^2 + 1, arg = fw_arg)
  inputs <- list(
    tfd_reg = list(x, y),
    tfd_irreg = list(as.tfd_irreg(x), as.tfd_irreg(y)),
    tfb_spline = list(
      tfb_spline(x, k = 8, verbose = FALSE),
      tfb_spline(y, k = 8, verbose = FALSE)
    ),
    tfb_fpc = list(tfb_fpc(x), tfb_fpc(y))
  )
  args <- list(
    on_grid = fw_arg[5:15],
    off_grid = seq(0.13, 0.77, length.out = 9)
  )
  for (nm in names(inputs)) {
    for (a in names(args)) {
      fw_check(inputs[[nm]][[1]], inputs[[nm]][[2]], args[[a]], paste(nm, a))
    }
  }
  # per-function arg
  per_fun <- list(fw_arg[2:10], fw_arg[5:21], seq(0.31, 0.62, length.out = 7))
  for (nm in c("tfd_reg", "tfd_irreg")) {
    fw_check(
      inputs[[nm]][[1]],
      inputs[[nm]][[2]],
      per_fun,
      paste(nm, "per function")
    )
  }
})

test_that("tf_integrate() of tfb: limits outside and inside of `arg`", {
  g <- seq(0, 1, length.out = 101)
  xb <- tfb_spline(tfd(rbind(g^2, g), arg = g), k = 15, verbose = FALSE)
  sub <- g[21:61]
  # limits outside of `arg`: the basis is evaluated there (main: error);
  # reference: trapezoidal rule for t^2 and t on c(0, sub, 1)
  grid <- c(0, sub, 1)
  trapz <- \(v) sum(trapezoid_weights(grid) * v)
  ref <- c(trapz(grid^2), trapz(grid))
  expect_equal(unname(tf_integrate(xb, arg = sub)), ref, tolerance = 1e-3)
  # per-function and list `arg` (main: error "'x' must be atomic")
  expect_equal(
    tf_integrate(xb, arg = list(g)),
    tf_integrate(xb, arg = g)
  )
  expect_equal(
    unname(tf_integrate(xb, arg = list(sub, g))),
    c(ref[1], 1 / 2),
    tolerance = 1e-3
  )
  # limits inside of `arg` are interpolated on `arg` as before (main values)
  gf <- seq(0, 1, by = 0.25)
  xf <- tfb_fpc(tfd(rbind(gf^2, gf^2 + gf, gf), arg = gf))
  expect_equal(unname(tf_integrate(xf[1], lower = 0.1, upper = 0.9)), 0.25125)
})
