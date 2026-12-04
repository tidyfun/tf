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

# an evaluator whose values differ from all built-in ones: linear + `offset`.
# It reads `offset` from its enclosure, so it only works if that is kept.
make_offset_ev <- function(offset = 100) {
  force(offset)
  function(x, arg, evaluations) {
    tf_approx_linear(x, arg, evaluations) + offset
  }
}

# checks that `x` uses `ev` (if not NULL) with label `label`, and evaluates
# off-grid like linear interpolation + `offset` (first non-NA function)
expect_custom_ev <- function(x, ev, label = "my_ev", offset = 100) {
  if (!is.null(ev)) {
    expect_identical(attr(x, "evaluator"), ev)
  }
  expect_identical(attr(x, "evaluator_name"), label)
  x1 <- x[!is.na(x)][1]
  arg <- tf_arg(x1)
  if (is.list(arg)) {
    arg <- arg[[1]]
  }
  at <- mean(arg[1:2])
  expect_equal(
    tf_evaluate(x1, at)[[1]],
    tf_approx_linear(at, arg, tf_evaluations(x1)[[1]]) + offset
  )
}

m3 <- function() {
  matrix(c(1, 2, 4, 3, 5, 9), 2, dimnames = list(NULL, 1:3))
}

test_that("local evaluators work in every constructor (#323)", {
  make_all <- function() {
    my_ev <- make_offset_ev()
    m <- m3()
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
      ),
      mv_tfs = tfd_mv(list(a = tfd(m), b = tfd(m)), evaluator = my_ev),
      as_mv = as.tfd_mv(list(a = m), evaluator = my_ev),
      as_mv_mv = as.tfd_mv(tfd_mv(list(a = tfd(m))), evaluator = my_ev)
    )
  }
  res <- make_all()
  ev <- res$ev
  mv <- c("mv_list", "mv_array", "mv_df", "mv_tfs", "as_mv", "as_mv_mv")
  for (nm in setdiff(names(res), c("ev", mv))) {
    expect_custom_ev(res[[nm]], ev)
  }
  for (nm in mv) {
    walk(tf_components(res[[nm]]), \(comp) expect_custom_ev(comp, ev))
  }
  # re-evaluation on a new grid used the new evaluator, too (row 1 of `m` is
  # (1, 4, 5) on 1:3, so linear interpolation at 1.5 gives 2.5):
  expect_equal(tf_evaluations(res$tfd_arg)[[1]][2], 2.5 + 100)
  expect_output(print(res$mv_list), "interpolation by my_ev")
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
      lapply = lapply(list(my_ev), \(e) tfd(1:4, evaluator = e))[[1]],
      map = map(list(my_ev), \(e) tfd(1:4, evaluator = e))[[1]]
    )
  }
  res <- make()
  expect_custom_ev(res$embrace, res$ev)
  expect_custom_ev(res$dots, res$ev)
  # a plain forwarded argument is labelled by its name in the wrapper
  expect_custom_ev(res$plain, res$ev, label = "ev")
  expect_custom_ev(res$lapply, res$ev, label = "e")
  expect_custom_ev(res$map, res$ev, label = "e")
})

test_that("evaluator labels follow the expression form (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    evs <- list(my_ev)
    ev_name <- "tf_approx_spline"
    x <- tfd(1:4, evaluator = my_ev)
    tf_approx_linear <- make_offset_ev() # masks the built-in
    list(
      ev = my_ev,
      ns = tfd(1:4, evaluator = tf::tf_approx_spline),
      string_tf = tfd(1:4, evaluator = "tf_approx_spline"),
      string_var = tfd(1:4, evaluator = ev_name),
      get_builtin = tfd(1:4, evaluator = get("tf_approx_locf")),
      lapply_builtin = lapply(
        list(tf_approx_nocb),
        \(e) tfd(1:4, evaluator = e)
      )[[1]],
      anon = tfd(
        1:4,
        evaluator = \(x, arg, evaluations) {
          tf::tf_approx_linear(x, arg, evaluations) + 100
        }
      ),
      do_call = do.call(tfd, list(1:4, evaluator = my_ev)),
      do_call_builtin = do.call(tfd, list(1:4, evaluator = tf_approx_spline)),
      subset = tfd(1:4, evaluator = evs[[1]]),
      copy = tfd(1:4, evaluator = tf_evaluator(x)),
      masked = tfd(1:4, evaluator = tf_approx_linear)
    )
  }
  res <- make()
  builtin_label <- c(
    ns = "tf_approx_spline",
    string_tf = "tf_approx_spline",
    string_var = "tf_approx_spline",
    get_builtin = "tf_approx_locf",
    lapply_builtin = "tf_approx_nocb",
    do_call_builtin = "tf_approx_spline"
  )
  for (nm in names(builtin_label)) {
    expect_identical(
      attr(res[[nm]], "evaluator"),
      get(builtin_label[[nm]], envir = asNamespace("tf"))
    )
    expect_identical(attr(res[[nm]], "evaluator_name"), builtin_label[[nm]])
  }
  for (nm in c("do_call", "subset", "copy")) {
    expect_custom_ev(res[[nm]], res$ev, "<anonymous>")
  }
  expect_custom_ev(res$anon, NULL, "<anonymous>")
  expect_output(print(res$anon), "interpolation by <anonymous>")
  # a local function that masks a built-in is used, also after re-building
  expect_custom_ev(res$masked, NULL, "tf_approx_linear (local)")
  expect_custom_ev(res$masked + res$masked, NULL, "tf_approx_linear (local)")
})

test_that("built-in evaluators are found when tf is not attached (#323)", {
  # an environment that sees neither tf nor anything else, like a call to
  # tf::tfd() from a session in which tf is not attached
  env <- new.env(parent = emptyenv())
  env$tfd <- tfd
  x <- eval(call("tfd", 1:3, evaluator = quote(tf_approx_spline)), env)
  expect_identical(attr(x, "evaluator"), tf_approx_spline)
  y <- eval(call("tfd", 1:3, evaluator = "tf_approx_nocb"), env)
  expect_identical(attr(y, "evaluator"), tf_approx_nocb)
  # a non-function object of the same name (e.g. a data column) is skipped
  z <- rlang::eval_tidy(
    quote(tfd(1:3, evaluator = tf_approx_spline)),
    data = list(tf_approx_spline = 1)
  )
  expect_identical(attr(z, "evaluator"), tf_approx_spline)
  tf_approx_locf <- "not a function"
  expect_identical(
    attr(tfd(1:3, evaluator = tf_approx_locf), "evaluator"),
    tf::tf_approx_locf
  )
  # a string naming a variable that holds the name (as before #323)
  my_alias_323 <- "tf_approx_spline"
  expect_identical(
    attr(tfd(1:3, evaluator = "my_alias_323"), "evaluator"),
    tf_approx_spline
  )
  expect_error(tfd(1:3, evaluator = no_such_evaluator_323), "Can't find")
  expect_error(tfd(1:3, evaluator = "no_such_evaluator_323"), "Can't find")
  expect_error(tfd(1:3, evaluator = 1), "must be a function")
})

test_that("evaluator expressions are evaluated once, as usual (#323)", {
  make <- function() {
    n <- 0
    x <- tfd(1:3, evaluator = {
      n <- n + 1
      tf_approx_spline
    })
    y <- tfd(1:3, evaluator = \(x, arg, evaluations) {
      tf::tf_approx_linear(x, arg, evaluations)
    })
    list(n = n, x = x, y = y, env = environment())
  }
  res <- make()
  # side effects happen in the caller's environment:
  expect_identical(res$n, 1)
  expect_identical(attr(res$x, "evaluator"), tf_approx_spline)
  # an inline closure encloses the caller's environment, not a data mask:
  expect_identical(environment(attr(res$y, "evaluator")), res$env)
})

test_that("forwarding entry points evaluate the evaluator once (#323)", {
  grid <- seq(0, 1, length.out = 11)
  make <- function() {
    n <- 0
    # returns a different closure on every call
    fac <- function() {
      n <<- n + 1
      make_offset_ev(100 * n)
    }
    x <- tfd(rbind(grid^2, sqrt(grid)), arg = grid)
    w <- tfd(rbind(grid, grid, deparse.level = 0), arg = grid)
    b <- tfb(tf_rgp(2, arg = grid), k = 5, penalized = FALSE, verbose = FALSE)
    count <- function(expr) {
      n <<- 0
      ret <- expr
      list(n = n, ret = ret)
    }
    list(
      tfd_mv = count(tfd_mv(
        list(
          a = rbind(grid, deparse.level = 0),
          b = rbind(grid, deparse.level = 0)
        ),
        arg = grid,
        evaluator = fac()
      )),
      as.tfd_mv = count(as.tfd_mv(
        list(
          a = rbind(grid, deparse.level = 0),
          b = rbind(grid, deparse.level = 0)
        ),
        arg = grid,
        evaluator = fac()
      )),
      as.tfd_mv_mv = count(as.tfd_mv(
        tfd_mv(list(a = x, b = x)),
        evaluator = fac()
      )),
      as.tfd = count(as.tfd(
        rbind(grid, deparse.level = 0),
        arg = grid,
        evaluator = fac()
      )),
      tf_interpolate = count(tf_interpolate(
        x,
        arg = grid[-2],
        evaluator = fac()
      )),
      tf_interpolate_mv = count(tf_interpolate(
        tfd_mv(list(a = x, b = x)),
        arg = grid[-2],
        evaluator = fac()
      )),
      tf_warp = count(tf_warp(x, w, evaluator = fac())),
      tf_align = count(tf_align(x, w, evaluator = fac())),
      tf_rebase_tfb = count(tf_rebase(b, x, evaluator = fac())),
      tf_rebase_tfd = count(tf_rebase(
        x,
        x[2:1],
        arg = grid[-2],
        evaluator = fac()
      )),
      tf_jiggle = count(tf_jiggle(x, evaluator = fac())),
      tf_jiggle_mv = count(tf_jiggle(
        tfd_mv(list(a = x, b = x)),
        evaluator = fac()
      )),
      tf_invert = count(tf_invert(x, evaluator = fac()))
    )
  }
  res <- make()
  for (nm in names(res)) {
    expect_identical(res[[nm]]$n, 1, info = nm)
    ret <- res[[nm]]$ret
    comps <- if (is_tf_mv(ret)) tf_components(ret) else list(ret)
    for (comp in comps) {
      expect_custom_ev(comp, NULL, "<anonymous>")
    }
    if (length(comps) == 2) {
      expect_identical(
        attr(comps[[1]], "evaluator"),
        attr(comps[[2]], "evaluator"),
        info = nm
      )
    }
  }
})

test_that("local evaluator names work through tf's forwarding functions (#323)", {
  grid <- seq(0, 1, length.out = 11)
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(rbind(grid^2, sqrt(grid)), arg = grid)
    w <- tfd(rbind(grid, grid, deparse.level = 0), arg = grid)
    b <- tfb(tf_rgp(2, arg = grid), k = 5, penalized = FALSE, verbose = FALSE)
    mv <- tfd_mv(list(a = x, b = x))
    list(
      ev = my_ev,
      as.tfd = as.tfd(
        rbind(grid, deparse.level = 0),
        arg = grid,
        evaluator = "my_ev"
      ),
      as.tfd_mv = as.tfd_mv(
        list(a = rbind(grid, deparse.level = 0)),
        arg = grid,
        evaluator = "my_ev"
      ),
      as.tfd_mv_mv = as.tfd_mv(mv, evaluator = "my_ev"),
      tfd_mv = tfd_mv(
        list(a = rbind(grid, deparse.level = 0)),
        arg = grid,
        evaluator = "my_ev"
      ),
      tf_interpolate = tf_interpolate(x, arg = grid[-2], evaluator = "my_ev"),
      tf_interpolate_mv = tf_interpolate(
        mv,
        arg = grid[-2],
        evaluator = "my_ev"
      ),
      tf_warp = tf_warp(x, w, evaluator = "my_ev"),
      tf_warp_tfb = tf_warp(b, w, evaluator = "my_ev"),
      tf_align = tf_align(x, w, evaluator = "my_ev"),
      tf_rebase = tf_rebase(b, x, evaluator = "my_ev"),
      tf_rebase_tfd = tf_rebase(x, x[2:1], evaluator = "my_ev"),
      tf_jiggle = tf_jiggle(x, evaluator = "my_ev"),
      tf_jiggle_mv = tf_jiggle(mv, evaluator = "my_ev"),
      tf_invert = tf_invert(x, evaluator = "my_ev")
    )
  }
  res <- suppressWarnings(make())
  for (nm in setdiff(names(res), c("ev", "tf_warp_tfb"))) {
    ret <- res[[nm]]
    comps <- if (is_tf_mv(ret)) tf_components(ret) else list(ret)
    for (comp in comps) expect_custom_ev(comp, res$ev)
  }
  # (a tfb result has no evaluator, but the name was found)
  expect_s3_class(res$tf_warp_tfb, "tfb")
})

test_that("names from a foreign wrapper's frame are not searched for (#323)", {
  # like tidyfun::tf_nest(): the string comes from the wrapper, not the user
  foreign <- function(data, ev) {
    ev_name <- as.character(ev)
    tfd(data, evaluator = ev_name)
  }
  make <- function() {
    my_ev <- make_offset_ev()
    list(
      ev = my_ev,
      string = tryCatch(foreign(1:3, "my_ev"), error = identity),
      fun = tfd(1:3, evaluator = my_ev)
    )
  }
  res <- make()
  expect_s3_class(res$string, "error")
  expect_match(conditionMessage(res$string), "Can't find evaluator")
  # passing the function itself works:
  expect_custom_ev(res$fun, res$ev)
})

test_that("evaluators are validated before they are stored or used (#323)", {
  bad <- function(x) x
  expect_error(
    tfd(numeric(0), evaluator = bad),
    "evaluator.*must be a function with"
  )
  expect_error(
    suppressWarnings(tfd(c(NA_real_, NA), evaluator = bad)),
    "evaluator.*must be a function with"
  )
  expect_error(
    tfd(tfd(1:3), arg = c(1, 1.5), evaluator = bad),
    "must be a function with"
  )
  expect_error(as.tfd(1:3, evaluator = bad), "must be a function with")
  x <- tfd(1:3)
  expect_error(tf_evaluator(x) <- bad, "value.*must be a function with")
  # the error points to the user's call:
  err <- tryCatch(tfd(1:3, evaluator = bad), error = identity)
  expect_match(deparse(conditionCall(err))[1], "tfd")
})

test_that("tf_evaluator<- resolves locally defined evaluators (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(m3())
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
  expect_identical(attr(z, "evaluator_name"), "tf_approx_spline")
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
  # tf_combine() (#323) keeps it, too
  expect_custom_ev(tf_combine(tf_zoom(x, 1, 3), tf_zoom(x, 4, 6)), ev)
  # tf_rebase onto the local-evaluator tfd
  b <- tfb(tf_rgp(2, arg = 1:6), k = 5, penalized = FALSE, verbose = FALSE)
  expect_custom_ev(tf_rebase(b, x), ev)
  expect_custom_ev(tf_rebase(tfd(matrix(1:6 + 0.5, 1), arg = 1:6), x), ev)
  # serialization keeps the function and the enclosure it reads `offset` from
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  saveRDS(x, file)
  expect_custom_ev(readRDS(file), NULL)
})

test_that("warping and alignment keep a local evaluator (#323)", {
  grid <- seq(0, 1, length.out = 31)
  make <- function() {
    my_ev <- make_offset_ev()
    x <- tfd(rbind(sin(3 * grid), cos(2 * grid)), arg = grid)
    tf_evaluator(x) <- my_ev
    list(ev = my_ev, x = x)
  }
  res <- make()
  identity_warp <- tfd(rbind(grid, grid, deparse.level = 0), arg = grid)
  # domain-preserving (identity) warps:
  expect_custom_ev(tf_warp(res$x, identity_warp), res$ev)
  expect_custom_ev(tf_align(res$x, identity_warp), res$ev)
  expect_custom_ev(tf_align(res$x, identity_warp, keep_new_arg = TRUE), res$ev)
  # a shift warp leaves the domain: x(h(t)) is only partially observed
  shift <- tfd(rbind(grid * 0.8 + 0.2, grid * 0.8 + 0.2), arg = grid)
  aligned <- suppressWarnings(tf_align(res$x, shift))
  expect_custom_ev(aligned, res$ev)
  # an explicit evaluator overrides the stored one:
  expect_identical(
    attr(
      tf_warp(res$x, identity_warp, evaluator = tf_approx_spline),
      "evaluator"
    ),
    tf_approx_spline
  )
})

test_that("evaluators are compared by function, the first one wins (#323)", {
  make <- function() {
    my_ev <- make_offset_ev()
    ev2 <- my_ev
    m <- m3()
    list(
      ev = my_ev,
      x = tfd(m[1, , drop = FALSE], evaluator = my_ev),
      x_alias = tfd(m[2, , drop = FALSE], evaluator = ev2)
    )
  }
  res <- make()
  x <- res$x
  y <- tfd(matrix(c(3, 2, 1), 1, dimnames = list(NULL, 1:3)))
  # the same function under two labels: no message
  expect_no_message(xx <- x + res$x_alias)
  expect_custom_ev(xx, res$ev)
  # built-ins are recognized whatever their expression:
  expect_no_message(
    tfd(m3(), evaluator = tf::tf_approx_spline) +
      tfd(m3(), evaluator = tf_approx_spline)
  )
  # two different anonymous functions: a message
  expect_message(
    tfd(m3(), evaluator = \(x, arg, evaluations) rep(1, length(x))) +
      tfd(m3(), evaluator = \(x, arg, evaluations) rep(2, length(x))),
    "different evaluators"
  )
  # the first argument's evaluator wins in c()/vec_c(), as before
  expect_custom_ev(c(x, y), res$ev)
  expect_custom_ev(vec_c(x, y), res$ev)
  expect_identical(attr(c(y, x), "evaluator"), tf_approx_linear)
  expect_identical(attr(vec_c(y, x), "evaluator_name"), "tf_approx_linear")
  # arithmetic: the longer (or, if equal, the left) operand's evaluator wins
  expect_message(xy <- x + y, "different evaluators, result has my_ev")
  expect_custom_ev(xy, res$ev)
  expect_message(yx <- y + x, "result has tf_approx_linear")
  expect_identical(attr(yx, "evaluator"), tf_approx_linear)
  expect_message(yyx <- c(y, y) + x, "tf_approx_linear")
  expect_identical(attr(yyx, "evaluator_name"), "tf_approx_linear")
  # tf_combine(): the same rule
  suppressWarnings(
    expect_message(xy_comb <- tf_combine(x, y), "result has my_ev"),
    classes = "tf_combine_duplicates"
  )
  expect_custom_ev(xy_comb, res$ev)
  suppressWarnings(
    expect_message(yx_comb <- tf_combine(y, x), "result has tf_approx_linear"),
    classes = "tf_combine_duplicates"
  )
  expect_identical(attr(yx_comb, "evaluator"), tf_approx_linear)
  # legacy objects with an NA label don't error
  z <- x
  attr(z, "evaluator_name") <- NA_character_
  expect_no_error(zz <- z + z)
  expect_custom_ev(zz, res$ev, "<anonymous>")
})

test_that("explicit evaluators in tfd_mv() and tf_rebase() (#323)", {
  m <- m3()
  mv <- tfd_mv(list(a = tfd(m), b = tfd(m)), evaluator = tf_approx_none)
  expect_identical(
    map(tf_components(mv), \(comp) attr(comp, "evaluator")),
    list(a = tf_approx_none, b = tf_approx_none)
  )
  # without an explicit evaluator, the components are used as they are:
  mv <- tfd_mv(list(a = tfd(m, evaluator = tf_approx_spline), b = tfd(m)))
  expect_identical(
    attr(tf_components(mv)$a, "evaluator"),
    tf_approx_spline
  )
  set.seed(323)
  grid <- seq(0, 1, length.out = 11)
  b <- tfb(tf_rgp(2, arg = grid), k = 5, penalized = FALSE, verbose = FALSE)
  x <- tfd(tf_rgp(2, arg = grid), evaluator = tf_approx_spline)
  # tfb -> tfd: omitted: basis_from's evaluator; explicit NULL: the default
  expect_identical(attr(tf_rebase(b, x), "evaluator"), tf_approx_spline)
  expect_identical(
    attr(tf_rebase(b, x, evaluator = NULL), "evaluator"),
    tf_approx_linear
  )
  # tfd -> tfd: the same, and an explicit evaluator is stored
  y <- tfd(tf_rgp(2, arg = grid))
  expect_identical(attr(tf_rebase(y, x), "evaluator"), tf_approx_spline)
  expect_identical(
    attr(tf_rebase(y, x, evaluator = tf_approx_nocb), "evaluator"),
    tf_approx_nocb
  )
  expect_identical(
    attr(tf_rebase(y, x, arg = grid[-2], evaluator = NULL), "evaluator"),
    tf_approx_linear
  )
})

test_that("built-in evaluators are stored as before (#323)", {
  m <- m3()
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

test_that("stored evaluators: stale labels and outdated built-ins (#323)", {
  my_ev <- make_offset_ev()
  x <- tfd(m3())
  attr(x, "evaluator") <- my_ev
  attr(x, "evaluator_name") <- "no_longer_existing_ev_323"
  expect_custom_ev(x + x, my_ev, "no_longer_existing_ev_323")
  expect_custom_ev(
    tfd(x, arg = c(1, 1.5, 2, 3)),
    my_ev,
    "no_longer_existing_ev_323"
  )
  expect_custom_ev(tf_derive(x), my_ev, "no_longer_existing_ev_323")
  # an object read from disk carries its own copy of a built-in, which may
  # be outdated: re-built objects use the current built-in of that name
  y <- tfd(m3(), evaluator = tf_approx_spline)
  attr(y, "evaluator") <- make_offset_ev() # "outdated copy"
  for (res in list(y + y, mean(y), tfd(y, arg = c(1, 1.5, 3)), tf_derive(y))) {
    expect_identical(attr(res, "evaluator"), tf_approx_spline)
    expect_identical(attr(res, "evaluator_name"), "tf_approx_spline")
  }
})

# council round 2 on #323 -----------------------------------------------------

test_that("warping and alignment compute as before, store x's evaluator (#323)", {
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  x_lin <- tfd((1:5)^2)
  for (ev in c("tf_approx_none", "tf_approx_spline", "tf_approx_locf")) {
    x <- tfd((1:5)^2, evaluator = ev)
    for (f in list(tf_warp, tf_align)) {
      ret <- f(x, w)
      expect_identical(tf_arg(ret), tf_arg(x_lin), info = ev)
      # the values don't depend on the evaluator of `x` ...
      expect_identical(tf_evaluations(ret), tf_evaluations(f(x_lin, w)))
      # ... which is stored in the result
      expect_identical(attr(ret, "evaluator"), attr(x, "evaluator"))
      expect_identical(attr(ret, "evaluator_name"), ev)
    }
  }
  # the values of tf_warp(): linear interpolation of the warped function
  expect_equal(
    tf_evaluations(tf_warp(tfd((1:5)^2, evaluator = "tf_approx_none"), w))[[1]],
    approx(c(1, 1.4, 2.3, 3.8, 5), (1:5)^2, xout = 1:5)$y
  )
  # an explicit evaluator computes the re-evaluation and is stored
  x <- tfd((1:5)^2, evaluator = "tf_approx_none")
  ret <- tf_align(x, w, evaluator = "tf_approx_spline")
  expected <- tf_align(x_lin, w, keep_new_arg = TRUE)
  tf_evaluator(expected) <- tf_approx_spline
  expect_equal(
    tf_evaluations(ret),
    tf_evaluations(tfd(expected, arg = tf_arg(x)))
  )
  expect_identical(attr(ret, "evaluator"), tf_approx_spline)
  # evaluator = NULL is the same as omitting it
  expect_identical(tf_align(x, w, evaluator = NULL), tf_align(x, w))
  expect_identical(tf_warp(x, w, evaluator = NULL), tf_warp(x, w))
})

test_that("a string naming a local function masking a built-in (#323)", {
  make <- function() {
    tf_approx_spline <- function(x, arg, evaluations) rep(42, length(x))
    z <- tfd(1:5, evaluator = "tf_approx_spline")
    y <- tfd(1:5)
    tf_evaluator(y) <- "tf_approx_spline"
    my_alias <- "tf_approx_spline"
    a <- tfd(1:5, evaluator = "my_alias")
    list(z = z, y = y, a = a)
  }
  res <- make()
  for (x in res) {
    expect_identical(attr(x, "evaluator_name"), "tf_approx_spline (local)")
    expect_identical(tf_evaluate(x, 2.5)[[1]], 42)
    expect_identical(tf_evaluate(x + x, 2.5)[[1]], 42)
  }
})

test_that("string aliases: one level of indirection, as before (#323)", {
  a_323 <- "b_323"
  b_323 <- "a_323"
  expect_error(tfd(1:5, evaluator = "a_323"), "Can't find evaluator")
})

test_that("evaluator signatures may contain `...`, as before (#323)", {
  ev <- function(x, arg, evaluations, ...) {
    tf_approx_linear(x, arg, evaluations) + 1
  }
  x <- tfd(1:5, evaluator = ev)
  expect_identical(tf_evaluate(x, 2.5)[[1]], 3.5)
  expect_error(
    tfd(1:5, evaluator = function(x, arg, evaluations, y) x),
    "must be a function with"
  )
})

test_that("re-based tfds use the current built-in evaluator (#323)", {
  target <- tfd(1:5, evaluator = tf_approx_spline)
  attr(target, "evaluator") <- make_offset_ev() # outdated copy
  src <- tfd(c(2, 3, 4, 5, 6))
  for (res in list(tf_rebase(src, target), vctrs::vec_cast(src, target))) {
    expect_identical(attr(res, "evaluator"), tf_approx_spline)
    expect_identical(attr(res, "evaluator_name"), "tf_approx_spline")
  }
  # an explicit evaluator re-evaluates on new `arg` values and is stored:
  grid <- seq(0, 1, length.out = 11)
  y <- tfd(grid^2, arg = grid)
  new_arg <- sort(c(grid, 0.05))
  nocb <- tf_rebase(y, y, arg = new_arg, evaluator = tf_approx_nocb)
  expect_identical(tf_evaluate(nocb, 0.05)[[1]], 0.1^2)
  expect_identical(attr(nocb, "evaluator"), tf_approx_nocb)
  # without it, the stored evaluator of `object` computes, `basis_from`'s is
  # stored:
  none <- tf_rebase(y, tfd(y, evaluator = tf_approx_none), arg = new_arg)
  expect_equal(tf_evaluations(none)[[1]][2], (0 + 0.1^2) / 2)
  expect_identical(attr(none, "evaluator"), tf_approx_none)
})

test_that("bare evaluator names are looked up once, NULL falls through (#323)", {
  make <- function() {
    n <- 0
    env <- environment()
    makeActiveBinding(
      "ev",
      function() {
        n <<- n + 1
        tf_approx_spline
      },
      env
    )
    a <- as.tfd(1:5, evaluator = ev)
    n_as <- n
    b <- tfd(1:5, evaluator = ev)
    list(n_as = n_as, n = n, a = a, b = b)
  }
  res <- make()
  expect_identical(res$n_as, 1)
  expect_identical(res$n, 2)
  expect_identical(attr(res$b, "evaluator"), tf_approx_spline)
  make_num <- function() {
    n <- 0
    makeActiveBinding(
      "tf_approx_spline",
      function() {
        n <<- n + 1
        3
      },
      environment()
    )
    x <- tfd(1:5, evaluator = tf_approx_spline)
    list(n = n, x = x)
  }
  res <- make_num()
  expect_identical(res$n, 1)
  expect_identical(attr(res$x, "evaluator"), tf::tf_approx_spline)
  # a name bound to NULL is skipped like other non-functions ...
  make_null <- function() {
    tf_approx_spline <- NULL
    tfd(1:5, evaluator = tf_approx_spline)
  }
  expect_identical(attr(make_null(), "evaluator"), tf::tf_approx_spline)
  # ... but a literal NULL requests the default
  expect_identical(
    attr(tfd(1:5, evaluator = NULL), "evaluator"),
    tf_approx_linear
  )
})

test_that("tf_jiggle() uses an explicit evaluator also for empty input (#323)", {
  x <- tfd(1:5, evaluator = tf_approx_spline)
  ret <- tf_jiggle(x[0], evaluator = "tf_approx_nocb")
  expect_identical(attr(ret, "evaluator"), tf_approx_nocb)
  expect_identical(attr(tf_jiggle(x[0]), "evaluator"), tf_approx_spline)
  expect_error(
    tf_jiggle(x[0], evaluator = function(x) x),
    "must be a function"
  )
})

test_that("forwarding functions leave the other `...` alone (#323)", {
  x <- as.tfd(1:5, , c(1, 5), evaluator = "tf_approx_spline")
  expect_identical(attr(x, "evaluator"), tf_approx_spline)
  y <- tf_interpolate(tfd(1:5), 1:5, , evaluator = "tf_approx_spline")
  expect_identical(attr(y, "evaluator"), tf_approx_spline)
  # unused arguments are not evaluated, as before
  expect_no_error(as.tfd(1:5, ignored = stop("unused")))
  # positional evaluators reach tfd() and are looked up from there: built-ins
  # work, local functions don't (as before)
  z <- as.tfd(1:5, NULL, NULL, "tf_approx_spline")
  expect_identical(attr(z, "evaluator"), tf_approx_spline)
  make <- function() {
    ev <- make_offset_ev()
    as.tfd(1:5, NULL, NULL, "ev")
  }
  expect_error(make(), "Can't find evaluator")
  # abbreviations of `evaluator` are rejected instead of ignored
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  expect_error(
    tf_warp(z, w, eva = "tf_approx_spline"),
    "can't be abbreviated"
  )
  expect_error(
    as.tfd(1:5, evaluat = "tf_approx_spline"),
    "can't be abbreviated"
  )
  expect_error(
    tf_interpolate(z, 1:5, ev = "tf_approx_spline"),
    "can't be abbreviated"
  )
})

test_that("tf_warp()/tf_align() check their `...` normally (#323)", {
  x <- tfd((1:5)^2)
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  expect_error(
    tf_align(x, w, keep_new_arg = TRUE, typo = TRUE),
    class = "rlib_error_dots_unused"
  )
  expect_error(
    tf_warp(x, w, evaluator = "does_not_exist_323"),
    "Can't find evaluator function"
  )
  # a built-in name works with tf not attached
  env <- new.env(parent = emptyenv())
  env$tf_warp <- tf_warp
  env$x <- x
  env$w <- w
  ret <- eval(quote(tf_warp(x, w, evaluator = tf_approx_spline)), env)
  expect_identical(attr(ret, "evaluator"), tf_approx_spline)
})

test_that("tf_mv methods resolve the evaluator before the loop (#323)", {
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  make <- function() {
    ev <- make_offset_ev()
    x <- tfd(c(1, 4, 9, 16, 25))
    mv <- tfd_mv(list(a = x, b = x))
    list(
      ev = ev,
      warp = tf_warp(mv, w, evaluator = "ev"),
      align = tf_align(mv, w, evaluator = "ev"),
      rebase = tf_rebase(mv, mv, evaluator = "ev")
    )
  }
  res <- make()
  for (nm in c("warp", "align", "rebase")) {
    for (comp in tf_components(res[[nm]])) {
      expect_identical(attr(comp, "evaluator"), res$ev, info = nm)
      expect_identical(attr(comp, "evaluator_name"), "ev", info = nm)
    }
  }
})

test_that("explicit NULL evaluators and mixed tf_combine() inputs (#323)", {
  m <- m3()
  a <- tfd(m, evaluator = tf_approx_spline)
  # tfd_mv() from tfds: NULL keeps the components' evaluators, like tfd(<tfd>)
  mv <- tfd_mv(list(a = a, b = tfd(m)), evaluator = NULL)
  expect_identical(attr(tf_components(mv)$a, "evaluator"), tf_approx_spline)
  expect_identical(attr(tf_components(mv)$b, "evaluator"), tf_approx_linear)
  expect_identical(
    attr(tfd(a, evaluator = NULL), "evaluator"),
    tf_approx_spline
  )
  # tf_combine(): the first *tfd* input's evaluator, also after a tfb
  grid <- seq(0, 1, length.out = 21)
  x <- tfd(rbind(sin(3 * grid), cos(3 * grid)), arg = grid)
  b <- tfb(tfd(x, arg = grid[seq(2, 20, 2)]), k = 7, verbose = FALSE)
  s <- tfd(x, arg = grid[seq(1, 21, 2)], evaluator = tf_approx_spline)
  for (ret in list(tf_combine(s, b), tf_combine(b, s))) {
    expect_identical(attr(ret, "evaluator"), tf_approx_spline)
  }
})

# council round 3 on #323 -----------------------------------------------------

test_that("evaluators given by position in `...` work as before (#323)", {
  x <- tfd((1:5)^2, evaluator = "tf_approx_locf")
  grid <- c(1, 1.5, 3, 5)
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  # (values and stored evaluators as on the base branch)
  rb <- tf_rebase(x, x, grid, "tf_approx_nocb")
  expect_identical(tf_evaluations(rb)[[1]], c(1, 4, 9, 25))
  expect_identical(attr(rb, "evaluator"), tf_approx_locf)
  wp <- tf_warp(x, w, "tf_approx_nocb")
  expect_identical(tf_evaluations(wp)[[1]], c(1, 9, 16, 25, 25))
  expect_identical(attr(wp, "evaluator"), tf_approx_nocb)
  al <- tf_align(x, w, "tf_approx_nocb")
  expect_identical(tf_evaluations(al)[[1]], c(1, 4, 9, 16, 25))
  expect_identical(attr(al, "evaluator"), tf_approx_nocb)
  ip <- tf_interpolate(x, grid, NULL, "tf_approx_nocb")
  expect_identical(tf_evaluations(ip)[[1]], c(1, 4, 9, 25))
  expect_identical(attr(ip, "evaluator"), tf_approx_nocb)
})

test_that("tf_align() passes `domain` on to tfd() as before (#323)", {
  x <- tfd((1:5)^2, evaluator = "tf_approx_locf")
  w <- tfd(c(1, 1.4, 2.3, 3.8, 5))
  expect_identical(tf_domain(tf_align(x, w, domain = c(0, 6))), c(0, 6))
  expect_identical(tf_domain(tf_align(x, w, domain = NULL)), tf_domain(x))
})

test_that("tf_rebase(evaluator = NULL) computes with `object`'s evaluator (#323)", {
  x <- tfd((1:5)^2, evaluator = "tf_approx_locf")
  ret <- tf_rebase(x, x, c(1, 1.5, 3, 5), evaluator = NULL)
  # the off-grid value at 1.5 comes from locf, the default is stored
  expect_identical(tf_evaluations(ret)[[1]], c(1, 1, 9, 25))
  expect_identical(attr(ret, "evaluator"), tf_approx_linear)
})

test_that("tf's namespace is the last place an evaluator name is looked up (#323)", {
  n <- 0
  makeActiveBinding(
    "ev_active_323",
    function() {
      n <<- n + 1
      if (n == 1) "tf_approx_locf" else tf_approx_nocb
    },
    globalenv()
  )
  on.exit(rm("ev_active_323", envir = globalenv()), add = TRUE)
  x <- tfd(1:5, evaluator = ev_active_323)
  expect_identical(n, 1)
  expect_identical(attr(x, "evaluator"), tf_approx_locf)
})

test_that("tf_register_shape() keeps the components' evaluators (#323)", {
  skip_if_not_installed("fdasrvf")
  t <- seq(0, 1, length.out = 31)
  beta <- array(NA_real_, dim = c(3, length(t), 2))
  for (i in 1:3) {
    beta[i, , 1] <- t + 0.05 * i * sin(2 * pi * t)
    beta[i, , 2] <- t^2
  }
  lin <- tfd_mv(beta, arg = t)
  curves <- lin
  comps <- tf_components(curves)
  tf_evaluator(comps[[1]]) <- tf_approx_locf
  tf_evaluator(comps[[2]]) <- tf_approx_nocb
  curves <- tfd_mv(comps)
  aligned <- tf_aligned(suppressWarnings(tf_register_shape(
    curves,
    max_iter = 1
  )))
  aligned_lin <- tf_aligned(suppressWarnings(tf_register_shape(
    lin,
    max_iter = 1
  )))
  expect_identical(
    unname(map(tf_components(aligned), \(comp) attr(comp, "evaluator"))),
    list(tf_approx_locf, tf_approx_nocb)
  )
  # values on the grid are unchanged
  expect_equal(
    map(tf_components(aligned), tf_evaluations),
    map(tf_components(aligned_lin), tf_evaluations)
  )
})

test_that("tf_align() with a shift warp computes as before (#323)", {
  grid <- seq(0, 1, length.out = 21)
  x <- tfd(rbind(sin(2 * pi * grid), (grid - 0.3)^2), arg = grid)
  shift <- tfd(rbind(grid + 0.1, grid - 0.05), arg = grid)
  # as before: x(h(t)) by linear interpolation where h(t) is in the domain,
  # then re-evaluated on the grid with the evaluator of x (or the given one)
  unwarped <- map2(tf_evaluations(x), tf_evaluations(shift), \(v, h) {
    vals <- approx(grid, v, xout = h, rule = 1)$y
    ok <- !is.na(vals)
    cbind(arg = grid[ok], value = vals[ok])
  })
  expected <- function(ev) {
    suppressWarnings(tfd(
      tfd(unwarped, domain = c(0, 1), evaluator = ev),
      arg = grid,
      domain = c(0, 1)
    ))
  }
  for (ev in c("tf_approx_spline", "tf_approx_locf", "tf_approx_nocb")) {
    xe <- tfd(x, evaluator = ev)
    ret <- suppressWarnings(tf_align(xe, shift))
    exp_ev <- expected(ev)
    expect_identical(tf_arg(ret), tf_arg(exp_ev), info = ev)
    expect_equal(tf_evaluations(ret), tf_evaluations(exp_ev), info = ev)
    expect_identical(attr(ret, "evaluator_name"), ev)
    # an explicit evaluator re-evaluates (and is stored)
    ret_none <- suppressWarnings(tf_align(
      xe,
      shift,
      evaluator = tf_approx_none
    ))
    exp_none <- expected("tf_approx_none")
    expect_identical(tf_arg(ret_none), tf_arg(exp_none), info = ev)
    expect_equal(tf_evaluations(ret_none), tf_evaluations(exp_none), info = ev)
    expect_identical(attr(ret_none, "evaluator"), tf_approx_none)
  }
})

test_that("tfd_mv() applies an explicit evaluator to tfd components only (#323)", {
  grid <- seq(0, 1, length.out = 11)
  a <- tfd(rbind(grid, grid^2), arg = grid)
  b <- tfb(a, k = 5, penalized = FALSE, verbose = FALSE)
  ev <- make_offset_ev()
  # mixed lists are rejected (as before), whatever the evaluator
  expect_error(tfd_mv(list(a = a, b = b), evaluator = ev), "same kind")
  # tfb components have no evaluator and are left alone
  mv_b <- tfd_mv(list(a = b, b = b), evaluator = ev)
  expect_identical(
    map(tf_components(mv_b), class),
    map(list(a = b, b = b), class)
  )
  mv_d <- tfd_mv(list(a = a, b = a), evaluator = ev)
  expect_identical(attr(tf_components(mv_d)$b, "evaluator"), ev)
})
