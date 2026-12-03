test_that("plot.tf(points = TRUE) passes col (not 'ol') to matlines (#248)", {
  x <- tf_rgp(3)
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)

  # Capture the call matlines() receives. Use an env in globalenv() so the
  # tracer (which runs in the traced function's frame) can reach it.
  capture_env <- new.env(parent = emptyenv())
  assign(".tf_matlines_call", capture_env, envir = globalenv())
  on.exit(rm(".tf_matlines_call", envir = globalenv()), add = TRUE)

  trace(
    graphics::matlines,
    tracer = quote(
      assign(
        "call",
        match.call(),
        envir = get(".tf_matlines_call", envir = globalenv())
      )
    ),
    print = FALSE
  )
  on.exit(suppressMessages(untrace(graphics::matlines)), add = TRUE)

  plot(x, points = TRUE)

  arg_names <- names(as.list(capture_env$call)[-1])
  expect_true("col" %in% arg_names)
  expect_false("ol" %in% arg_names)
})

test_that("plot.tf smoke test for basic types", {
  x <- tf_rgp(3)
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_no_error(plot(x))
  expect_no_error(plot(x, points = TRUE))
  expect_no_error(plot(x, type = "lasagna"))
  expect_no_error(lines(x))
})

test_that("lines()/points() of only NA functions are a silent no-op (#323)", {
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  calls <- 0
  local_mocked_bindings(matlines = function(...) calls <<- calls + 1)
  plot(tfd(1:3))
  calls <- 0
  na_x <- suppressWarnings(tfd(c(NA_real_, NA, NA)))
  na_irreg <- suppressWarnings(tfd(list(c(NA_real_, NA)), arg = list(1:2)))
  for (x in list(na_x, na_x[0], tfd(), na_irreg, tfb(tf_rgp(2))[0])) {
    expect_silent(lines(x))
    expect_silent(points(x))
    expect_silent(lines(x, n_grid = NA))
  }
  expect_silent(lines(na_x, arg = 1:3))
  expect_identical(calls, 0)
  expect_identical(lines(na_x), na_x)
})

test_that("lines()/points() of tf_mv with only NA curves are a no-op (#323)", {
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  plot(tfd_mv(list(a = tfd(1:3), b = tfd(3:1))))
  na_mv <- suppressWarnings(
    tfd_mv(list(a = tfd(c(NA_real_, NA)), b = tfd(c(NA_real_, NA))))
  )
  for (type in c("trajectory", "facet")) {
    expect_silent(lines(na_mv, type = type))
    expect_silent(points(na_mv, type = type))
  }
})

test_that("lines()/points() draw the non-NA functions as before (#323)", {
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  captured <- list()
  local_mocked_bindings(
    matlines = function(...) captured[[length(captured) + 1]] <<- list(...)
  )
  set.seed(323)
  x <- tf_rgp(2, arg = seq(0, 1, length.out = 11))
  mixed <- suppressWarnings(c(x[1], NA, x[2]))
  plot(x)
  captured <- list()
  expect_no_warning(lines(mixed, alpha = 1))
  expect_no_warning(lines(x, alpha = 1))
  expect_no_warning(points(mixed, alpha = 1))
  expect_no_warning(points(x, alpha = 1))
  expect_length(captured, 4)
  for (i in c(1, 3)) {
    expect_equal(captured[[i]]$x, captured[[i + 1]]$x)
    expect_equal(
      captured[[i]]$y[, c(1, 3)],
      captured[[i + 1]]$y,
      ignore_attr = TRUE
    )
    expect_true(all(is.na(captured[[i]]$y[, 2])))
  }
  expect_identical(captured[[1]]$type, "l")
  expect_identical(captured[[3]]$type, "p")
})
