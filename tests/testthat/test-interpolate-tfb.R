test_that("tf_interpolate.tfb works", {
  x <- tf_rgp(4) |> tfb() |> suppressMessages()
  x2 <- tf_interpolate(x, arg = seq(0, 1, length.out = 11))
  expect_s3_class(x2, class = "tfb_spline")
  expect_identical(
    tf_interpolate(x2, seq(0, 1, length.out = 31)),
    tf_interpolate(x, arg = seq(0, 1, length.out = 31))
  )
  expect_error(
    tf_interpolate(x, arg = seq(-1, 1, length.out = 3)),
    "Assertion on 'arg' failed"
  )
})

test_that("tf_interpolate.tfb_fpc works", {
  x <- tf_rgp(4) |> tfb_fpc()
  expect_s3_class(
    tf_interpolate(x, arg = seq(0, 1, length.out = 11)),
    "tfb_fpc"
  )
  expect_identical(
    tf_interpolate(x, arg = seq(0, 1, length.out = 11)) |>
      tf_interpolate(seq(0, 1, length.out = 31)),
    tf_interpolate(x, arg = seq(0, 1, length.out = 31))
  )
  expect_error(
    tf_interpolate(x, arg = seq(-1, 1, length.out = 3)),
    "Assertion on 'arg' failed"
  )
})

test_that("tf_interpolate.tfb rejects different per-function args (#327)", {
  set.seed(327)
  grid <- c(0, 0.5, 1)
  f <- tf_rgp(3)
  for (fb in list(tfb(f, k = 10, verbose = FALSE), tfb_fpc(f))) {
    fb <- fb[1:2]
    msg <- "different `arg` for each function"
    expect_error(
      tf_interpolate(fb, arg = list(grid, c(0, 0.25, 0.75, 1))),
      msg
    )
    # same length, and differences below all.equal()'s tolerance
    expect_error(tf_interpolate(fb, arg = list(grid, c(0, 0.3, 1))), msg)
    expect_error(tf_interpolate(fb, arg = list(grid, c(0, 0.5 + 1e-9, 1))), msg)

    # lists that define a single grid still work
    ref <- tf_interpolate(fb, arg = grid)
    expect_identical(tf_interpolate(fb, arg = list(grid)), ref)
    expect_identical(tf_interpolate(fb, arg = list(grid, grid)), ref)
    mixed_types <- tf_interpolate(fb, arg = list(0:1, c(0, 1)))
    expect_identical(tf_arg(mixed_types), c(0, 1))
  }
})

test_that("tf_interpolate for tfb_mv: per-component but not per-function args (#327)", {
  set.seed(327)
  f <- tfb_mv(
    tfd_mv(list(x = tf_rgp(2), y = tf_rgp(2))),
    k = 10,
    verbose = FALSE
  )
  args <- list(x = c(0, 0.5, 1), y = c(0, 0.25, 0.75, 1))
  res <- tf_interpolate(f, arg = args)
  expect_identical(tf_arg(res$x), args$x)
  expect_identical(tf_arg(res$y), args$y)
  expect_error(tf_interpolate(f, arg = unname(args)))
})
