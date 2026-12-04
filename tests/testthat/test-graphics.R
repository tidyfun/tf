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
  na_irreg <- suppressWarnings(
    as.tfd_irreg(tfd(matrix(NA_real_, 2, 3), arg = 1:3))
  )
  expect_s3_class(na_irreg, "tfd_irreg")
  na_tfb <- tfb(tf_rgp(3), verbose = FALSE)
  na_tfb[1:3] <- NA
  expect_length(na_tfb, 3)
  for (x in list(na_x, na_x[0], tfd(), na_irreg, na_tfb, na_tfb[0])) {
    expect_silent(lines(x))
    expect_silent(points(x))
    expect_silent(lines(x, n_grid = NA))
  }
  expect_silent(lines(na_x, arg = 1:3))
  expect_identical(calls, 0)
  expect_identical(lines(na_x), na_x)
  # an invalid `arg` is still an error
  expect_error(lines(na_x, arg = c(3, 1)), "sorted")
  expect_error(points(na_x, arg = c(0, 10)), ">= 1")
})

test_that("lines()/points() of tf_mv with only NA curves are a no-op (#323)", {
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  plot(tfd_mv(list(a = tfd(1:3), b = tfd(3:1))))
  na_mv <- suppressWarnings(
    tfd_mv(list(a = tfd(c(NA_real_, NA)), b = tfd(c(NA_real_, NA))))
  )
  calls <- 0
  local_mocked_bindings(
    draw_trajectory = function(...) calls <<- calls + 1,
    matlines = function(...) calls <<- calls + 1
  )
  for (type in c("trajectory", "facet")) {
    expect_silent(lines(na_mv, type = type))
    expect_silent(points(na_mv, type = type))
  }
  expect_identical(calls, 0)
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
