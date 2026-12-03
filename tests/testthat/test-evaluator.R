grid <- round(seq(0, 1, length.out = 21), 3)
lin <- 2 * grid
curve <- sin(3 * pi * grid)

f_lin <- tfd(data_frame(x = 1, grid = grid, lin = lin))
f_curve <- tfd(data_frame(x = 1, grid = grid, curve = curve))

new_grid <- round(seq(0, 1, length.out = 41), 3)

test_that("argval checking works", {
  expect_error(tf_evaluate(f_lin, min(grid) - 1), ">=")
  expect_error(tf_evaluate(f_lin, max(grid) + 1), "<=")
  expect_error(tf_evaluate(f_lin, 1 * NA), "missing")
  expect_error(tf_evaluate(f_lin, list(1, 2)), "length")
})

test_that("evaluator tf_approx_linear works", {
  expect_identical(
    lin,
    suppressWarnings(tf_evaluator(f_lin)(grid, arg = grid, evaluations = lin))
  )
  expect_identical(
    2 * new_grid,
    suppressWarnings(
      tf_evaluator(f_lin)(new_grid, arg = grid, evaluations = lin)
    )
  )
  expect_identical(lin, tf_evaluate(f_lin, grid)[[1]])
  expect_equal(2 * new_grid, tf_evaluate(f_lin, new_grid)[[1]])
  expect_equal(curve, tf_evaluate(f_curve, new_grid)[[1]][new_grid %in% grid])
})

test_that("re-assigning & extracting evaluator works", {
  tf_evaluator(f_lin) <- tf_approx_spline
  tf_evaluator(f_curve) <- tf_approx_spline
  expect_equal(
    body(environment(tf_evaluator(f_lin))[["f"]]),
    body(environment(tf_approx_spline)[["f"]])
  )
  expect_equal(
    body(environment(tf_evaluator(f_lin))[["f"]]),
    body(environment(tf_evaluator(f_curve))[["f"]])
  )
})

tf_evaluator(f_lin) <- tf_approx_spline
tf_evaluator(f_curve) <- tf_approx_spline

test_that("evaluator tf_approx_spline works", {
  expect_identical(
    lin,
    suppressWarnings(tf_evaluator(f_lin)(grid, arg = grid, evaluations = lin))
  )
  expect_identical(
    2 * new_grid,
    suppressWarnings(
      tf_evaluator(f_lin)(new_grid, arg = grid, evaluations = lin)
    )
  )
  expect_identical(lin, tf_evaluate(f_lin, grid)[[1]])
  expect_equal(2 * new_grid, tf_evaluate(f_lin, new_grid)[[1]])
})

test_that("multiple arg-vectors work for tfb", {
  fb <- tfb(tf_rgp(3), verbose = FALSE)
  expect_equal(
    unlist(tf_evaluate(fb, as.list(c(0, 0.5, 1)))),
    unlist(c(
      tf_evaluate(fb[1], 0),
      tf_evaluate(fb[2], 0.5),
      tf_evaluate(fb[3], 1)
    ))
  )
})

# locally defined evaluators (#323) -------------------------------------------

# an evaluator whose values differ from all built-in ones: linear + 100
make_offset_ev <- function() {
  function(x, arg, evaluations) tf_approx_linear(x, arg, evaluations) + 100
}

# checks that `x` uses `ev` (with label `label`): stored function, label and an
# off-grid evaluation of its first non-NA function
expect_custom_ev <- function(x, ev, label = "my_ev") {
  if (!is.null(ev)) {
    expect_identical(attr(x, "evaluator"), ev)
  }
  expect_identical(attr(x, "evaluator_name"), label)
  x1 <- x[!is.na(x)][1]
  arg <- tf_arg(x1)
  if (is.list(arg)) arg <- arg[[1]]
  at <- mean(arg[1:2])
  expect_equal(
    tf_evaluate(x1, at)[[1]],
    tf_approx_linear(at, arg, tf_evaluations(x1)[[1]]) + 100
  )
}

test_that("local evaluators work in every constructor (#323)", {
  make_all <- function() {
    my_ev <- make_offset_ev()
    m <- matrix(c(1, 2, 4, 3, 5, 9), 2, dimnames = list(NULL, 1:3))
    df <- data.frame(id = rep(1:2, each = 3), arg = rep(1:3, 2), value = 1:6)
    list(
      ev = my_ev,
      numeric = suppressWarnings(tfd(c(1, NA, 3, 7), evaluator = my_ev)),
      matrix = tfd(m, evaluator = my_ev),
      data.frame = tfd(df, evaluator = my_ev),
      list = tfd(list(c(1, 3, 2), c(2, 2, 8)), arg = 1:3, evaluator = my_ev),
      tfd = tfd(tfd(m), evaluator = my_ev),
      tfd_arg = tfd(tfd(m), arg = c(1, 1.5, 3), evaluator = my_ev),
      as.tfd = as.tfd(m, evaluator = my_ev),
      string = tfd(m, evaluator = "my_ev"),
      mv_list = tfd_mv(list(a = m, b = 2 * m), evaluator = my_ev),
      mv_array = tfd_mv(array(1:12, c(2, 3, 2)), arg = 1:3, evaluator = my_ev),
      mv_df = tfd_mv(
        data.frame(df, value2 = 6:1),
        value = c("value", "value2"),
        evaluator = my_ev
      )
    )
  }
  res <- make_all()
  ev <- res$ev
  for (nm in setdiff(names(res), c("ev", "mv_list", "mv_array", "mv_df"))) {
    expect_custom_ev(res[[nm]], ev)
  }
  for (nm in c("mv_list", "mv_array", "mv_df")) {
    walk(tf_components(res[[nm]]), \(comp) expect_custom_ev(comp, ev))
  }
  # re-evaluation on a new grid used the new evaluator, too (row 1 of `m` is
  # (1, 4, 5) on 1:3, so linear interpolation at 1.5 gives 2.5):
  expect_equal(tf_evaluations(res$tfd_arg)[[1]][2], 2.5 + 100)
})

test_that("local evaluators work when forwarded by wrappers (#323)", {
  wrap_embrace <- function(data, ev) tfd(data, evaluator = {{ ev }})
  wrap_dots <- function(data, ...) tfd(data, ...)
  wrap_plain <- function(data, ev) tfd(data, evaluator = ev)
  make <- function() {
    my_ev <- make_offset_ev()
    list(
      ev = my_ev,
      embrace = wrap_embrace(1:4, my_ev),
      dots = wrap_dots(1:4, evaluator = my_ev),
      plain = wrap_plain(1:4, my_ev),
      mv_dots = as.tfd_mv(
        list(a = matrix(1:4, 1, dimnames = list(NULL, 1:4))),
        evaluator = my_ev
      )
    )
  }
  res <- make()
  expect_custom_ev(res$embrace, res$ev)
  expect_custom_ev(res$dots, res$ev)
  # the label of a plain forwarded argument is the wrapper's argument name
  expect_custom_ev(res$plain, res$ev, label = "ev")
  expect_custom_ev(tf_components(res$mv_dots)$a, res$ev)
})

test_that("evaluator forms give the expected function and label (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    ev_name <- "tf_approx_spline"
    list(
      ns = tfd(1:4, evaluator = tf::tf_approx_spline),
      string_tf = tfd(1:4, evaluator = "tf_approx_spline"),
      string_var = tfd(1:4, evaluator = ev_name),
      anon = tfd(
        1:4,
        evaluator = \(x, arg, evaluations) {
          tf_approx_linear(x, arg, evaluations) + 100
        }
      ),
      do_call = do.call(tfd, list(1:4, evaluator = my_ev)),
      do_call_builtin = do.call(tfd, list(1:4, evaluator = tf_approx_spline))
    )
  }
  res <- make()
  expect_identical(attr(res$ns, "evaluator"), tf_approx_spline)
  expect_identical(attr(res$ns, "evaluator_name"), "tf::tf_approx_spline")
  for (x in res[c("string_tf", "string_var", "do_call_builtin")]) {
    expect_identical(attr(x, "evaluator"), tf_approx_spline)
    expect_identical(attr(x, "evaluator_name"), "tf_approx_spline")
  }
  expect_custom_ev(res$anon, attr(res$anon, "evaluator"), "<anonymous>")
  expect_custom_ev(res$do_call, attr(res$do_call, "evaluator"), "<anonymous>")
  expect_output(print(res$anon), "interpolation by <anonymous>")
  expect_error(tfd(1:3, evaluator = "no_such_evaluator_323"), "Can't find")
  expect_error(tfd(1:3, evaluator = 1), "must be a function")
})

test_that("tf_evaluator<- resolves locally defined evaluators (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(matrix(c(1, 2, 4, 3, 5, 9), 2, dimnames = list(NULL, 1:3)))
    y <- x
    tf_evaluator(x) <- my_ev
    tf_evaluator(y) <- "my_ev"
    list(ev = my_ev, x = x, y = y)
  }
  res <- make()
  expect_custom_ev(res$x, res$ev)
  expect_custom_ev(res$y, res$ev)
  z <- tfd(1:3)
  tf_evaluator(z) <- tf::tf_approx_spline
  expect_identical(attr(z, "evaluator"), tf_approx_spline)
  expect_identical(attr(z, "evaluator_name"), "tf::tf_approx_spline")
  expect_error(tf_evaluator(z) <- function(x) x)
})

test_that("operations re-use a local evaluator after its scope is gone (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(matrix(c(1, 2, 4, 3, 5, 9, 2, 2, 7, 1, 0, 3), 2), arg = 1:6)
    tf_evaluator(x) <- my_ev
    list(ev = my_ev, x = x)
  }
  res <- make()
  x <- res$x
  ev <- res$ev
  expect_custom_ev(x, ev)
  expect_custom_ev(x + x, ev)
  expect_custom_ev(x * 2, ev)
  expect_custom_ev(2 - x, ev)
  expect_custom_ev(tf_derive(x), ev)
  expect_custom_ev(tf_integrate(x, definite = FALSE), ev)
  expect_custom_ev(mean(x), ev)
  expect_custom_ev(suppressMessages(tf_smooth(x)), ev)
  expect_custom_ev(tf_zoom(x, 2, 5), ev)
  expect_custom_ev(tfd(x, arg = seq(1, 6, by = 0.5)), ev)
  expect_custom_ev(tf_interpolate(x, arg = seq(1, 6, by = 0.5)), ev)
  set.seed(323)
  expect_custom_ev(tf_sparsify(x, dropout = 0.3), ev)
  expect_custom_ev(tf_jiggle(x), ev)
  expect_custom_ev(x[2:1], ev)
  x2 <- x
  x2[2] <- x[1] * 3
  expect_custom_ev(x2, ev)
  expect_output(print(x), "interpolation by my_ev")
  # tf_rebase onto the local-evaluator tfd
  b <- tfb(tf_rgp(2, arg = 1:6), k = 5, penalized = FALSE, verbose = FALSE)
  expect_custom_ev(tf_rebase(b, x), ev)
  expect_custom_ev(tf_rebase(tfd(matrix(1:6 + 0.5, 1), arg = 1:6), x), ev)
  # serialization keeps the function (and its enclosure)
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(x, file)
  # (a deserialized closure has a copy of its enclosure, so it is not
  # identical() to the original: check label and values only)
  expect_custom_ev(readRDS(file), NULL)
})

test_that("non-domain-preserving alignment keeps a local evaluator (#323)", {
  grid <- seq(0, 1, length.out = 31)
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(matrix(sin(3 * grid), 1), arg = grid)
    tf_evaluator(x) <- my_ev
    list(ev = my_ev, x = x)
  }
  res <- make()
  # a shift warp leaves the domain: x(h(t)) is only partially observed
  warp <- tfd(matrix(grid * 0.8 + 0.2, 1), arg = grid)
  aligned <- suppressWarnings(tf_align(res$x, warp))
  expect_identical(attr(aligned, "evaluator"), res$ev)
  expect_identical(attr(aligned, "evaluator_name"), "my_ev")
})

test_that("combining with a local evaluator keeps the precedence (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(matrix(c(1, 2, 4), 1, dimnames = list(NULL, 1:3)))
    tf_evaluator(x) <- my_ev
    list(ev = my_ev, x = x)
  }
  res <- make()
  x <- res$x
  y <- tfd(matrix(c(3, 2, 1), 1, dimnames = list(NULL, 1:3)))
  # the first argument's evaluator wins in c()/vec_c(), as before
  expect_custom_ev(c(x, y), res$ev)
  expect_custom_ev(vec_c(x, y), res$ev)
  expect_identical(attr(c(y, x), "evaluator"), tf_approx_linear)
  expect_identical(attr(vec_c(y, x), "evaluator_name"), "tf_approx_linear")
  # arithmetic: the longer (or, if equal, the left) operand's evaluator wins
  expect_message(xy <- x + y, "different evaluators")
  expect_custom_ev(xy, res$ev)
  expect_message(yx <- y + x, "different evaluators")
  expect_identical(attr(yx, "evaluator"), tf_approx_linear)
  expect_message(yyx <- c(y, y) + x, "tf_approx_linear")
  expect_identical(attr(yyx, "evaluator_name"), "tf_approx_linear")
})

test_that("built-in evaluators are stored as before (#323)", {
  m <- matrix(1:6, 2, dimnames = list(NULL, 1:3))
  check_builtin <- function(
    x,
    fun = tf_approx_linear,
    label = "tf_approx_linear"
  ) {
    expect_identical(attr(x, "evaluator"), fun)
    expect_identical(attr(x, "evaluator_name"), label)
  }
  check_builtin(tfd(1:3))
  check_builtin(tfd(m))
  check_builtin(tfd(list(1:3, 2:4), arg = 1:3))
  check_builtin(tfd(data.frame(id = 1, arg = 1:3, value = 1:3)))
  check_builtin(tfd())
  check_builtin(suppressWarnings(tfd(NA)))
  check_builtin(tfd(numeric(0), arg = 1:3))
  check_builtin(tfd(tfb(tf_rgp(3), verbose = FALSE)))
  check_builtin(
    tfd(m, evaluator = tf_approx_spline),
    tf_approx_spline,
    "tf_approx_spline"
  )
  check_builtin(
    tfd(m, evaluator = "tf_approx_locf"),
    tf_approx_locf,
    "tf_approx_locf"
  )
  check_builtin(
    tfd(tfd(m, evaluator = tf_approx_spline)),
    tf_approx_spline,
    "tf_approx_spline"
  )
  check_builtin(
    tfd(tfd(m), arg = c(1, 2, 3), evaluator = tf_approx_nocb),
    tf_approx_nocb,
    "tf_approx_nocb"
  )
  check_builtin(tf_components(tfd_mv(list(a = m), arg = 1:3))$a)
  x <- tfd(m)
  tf_evaluator(x) <- tf_approx_fill_extend
  check_builtin(x, tf_approx_fill_extend, "tf_approx_fill_extend")
  expect_output(print(tfd(m)), "interpolation by tf_approx_linear")
})

test_that("objects with a stale evaluator label keep their function (#323)", {
  my_ev <- make_offset_ev()
  x <- tfd(matrix(c(1, 2, 4, 3, 5, 9), 2, dimnames = list(NULL, 1:3)))
  attr(x, "evaluator") <- my_ev
  attr(x, "evaluator_name") <- "no_longer_existing_ev_323"
  expect_custom_ev(x + x, my_ev, "no_longer_existing_ev_323")
  expect_custom_ev(
    tfd(x, arg = c(1, 1.5, 2, 3)),
    my_ev,
    "no_longer_existing_ev_323"
  )
  expect_custom_ev(tf_derive(x), my_ev, "no_longer_existing_ev_323")
})
