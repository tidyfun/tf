test_that("round_resolution works", {
  # works with default and updown = 0
  expect_equal(round_resolution(1.5, 1), 2)
  expect_equal(round_resolution(2.5, 1), 2)
  expect_equal(round_resolution(2.49, 1, updown = 0), 2)
  # works with updown > 0
  expect_equal(round_resolution(1.1, 1, 1), 2)
  expect_equal(round_resolution(2.9, 1, 1), 3)
  # works with updown < 0
  expect_equal(round_resolution(1.9, 1, -1), 1)
  expect_equal(round_resolution(2.1, 1, -1), 2)
  # negative numbers
  expect_equal(round_resolution(-1.5, 1), -2)
  expect_equal(round_resolution(-2.5, 1, 1), -2)
  expect_equal(round_resolution(-2.5, 1, -1), -3)
  # handle NA
  expect_true(is.na(round_resolution(NA, 1)))
  expect_true(is.na(round_resolution(1.5, NA)))
})

test_that("format_bib", {
  bibentries <- list(checkmate = citation("checkmate"), R = citation())
  expect_string(format_bib("checkmate", "R"))
})

test_that("trapezoid_weights matches the trapezoidal rule", {
  # On an equidistant grid all interior weights equal the spacing,
  # boundary weights equal half the spacing -> the discrete integral
  # of v == 1 on [0, 1] is 1.
  arg <- seq(0, 1, length.out = 11)
  w <- trapezoid_weights(arg)
  expect_equal(sum(w), 1)
  expect_equal(w[1], 0.05)
  expect_equal(w[length(w)], 0.05)
  expect_true(all(abs(w[2:10] - 0.1) < 1e-12))

  # On a non-equidistant grid, weights still integrate constant 1 to the
  # domain length and weights equal the average of adjacent spacings interior,
  # half-spacings at the boundary.
  arg <- c(0, 0.1, 0.3, 0.7, 1)
  w <- trapezoid_weights(arg)
  expect_equal(sum(w), 1)
  expect_equal(w[1], 0.05)
  expect_equal(w[5], 0.15)
  expect_equal(w[2], 0.15)
  expect_equal(w[3], 0.3)
  expect_equal(w[4], 0.35)

  # Equivalence with the by-hand sum((dev[-n] + dev[-1])/2 * dt) formulation.
  set.seed(42)
  v <- runif(5)
  dt <- diff(arg)
  by_hand <- sum((v[-length(v)] + v[-1]) / 2 * dt)
  expect_equal(sum(w * v), by_hand)
})

test_that("unique_id replaces empty strings after coercion", {
  ids <- unique_id(factor(c("", "a", "")))
  expect_true(all(nzchar(ids)))
  expect_false(anyDuplicated(ids) > 0)
})

test_that("bind_list() is do.call(rbind/cbind) without formal matching (#322)", {
  x <- list(1:2, 3:4, 5:6)
  for (nms in list(NULL, c("a", "b", "c"), c("", "", ""), c("a", "", "a"))) {
    names(x) <- nms
    expect_identical(bind_list(x), do.call(rbind, x))
    expect_identical(bind_list(x, "cbind"), do.call(cbind, x))
  }
  names(x) <- c("deparse.level", "deparse.level_", "c")
  expect_identical(
    bind_list(x),
    matrix(1:6, nrow = 3, byrow = TRUE, dimnames = list(names(x), NULL))
  )
  expect_identical(
    bind_list(x, "cbind"),
    matrix(1:6, nrow = 2, dimnames = list(NULL, names(x)))
  )
  expect_null(bind_list(list()))
  expect_null(bind_list(setNames(list(), character(0))))
  expect_null(bind_list(list(), "cbind"))
})

test_that("bind_list() with matrices, NULLs, NA and repeated names (#322)", {
  # an element's own dimname equal to the placeholder stays untouched
  x <- list(
    deparse.level = 5:6,
    matrix(1:2, 1, dimnames = list("deparse.level_", NULL))
  )
  expect_identical(
    bind_list(x),
    matrix(
      c(5L, 1L, 6L, 2L),
      2,
      dimnames = list(c("deparse.level", "deparse.level_"), NULL)
    )
  )
  xc <- list(
    deparse.level = 5:6,
    matrix(1:2, 2, dimnames = list(NULL, "deparse.level_"))
  )
  expect_identical(
    bind_list(xc, "cbind"),
    matrix(
      c(5L, 6L, 1L, 2L),
      2,
      dimnames = list(NULL, c("deparse.level", "deparse.level_"))
    )
  )
  # 1-d arrays with dimnames (no dimnames on the bound margin) (#322)
  a1 <- array(1:2, dim = 2, dimnames = list(c("r1", "r2")))
  expect_identical(
    bind_list(list(deparse.level = 5:6, a1), "cbind"),
    matrix(
      c(5L, 6L, 1L, 2L),
      2,
      dimnames = list(c("r1", "r2"), c("deparse.level", ""))
    )
  )
  expect_identical(
    bind_list(list(deparse.level = 5:6, a1)),
    matrix(
      c(5L, 1L, 6L, 2L),
      2,
      dimnames = list(c("deparse.level", ""), c("r1", "r2"))
    )
  )
  a_ph <- array(1:2, dim = 2, dimnames = list(c("deparse.level_", "r2")))
  expect_identical(
    bind_list(list(deparse.level = 5:6, a_ph), "cbind"),
    matrix(
      c(5L, 6L, 1L, 2L),
      2,
      dimnames = list(c("deparse.level_", "r2"), c("deparse.level", ""))
    )
  )
  # mixed vector / matrix / NULL entries: list names only name vectors
  mixed <- list(
    deparse.level = 1:2,
    m = matrix(3:6, 2, byrow = TRUE),
    n = NULL,
    b = 7:8
  )
  expect_identical(
    bind_list(mixed),
    matrix(
      c(1L, 3L, 5L, 7L, 2L, 4L, 6L, 8L),
      4,
      dimnames = list(c("deparse.level", "", "", "b"), NULL)
    )
  )
  expect_identical(
    bind_list(mixed, "cbind"),
    matrix(
      c(1:2, 3L, 5L, 4L, 6L, 7:8),
      2,
      dimnames = list(NULL, c("deparse.level", "", "", "b"))
    )
  )
  # NA names next to "deparse.level", and repeated "deparse.level"
  na_nms <- setNames(list(1:2, 3:4, 5:6), c("deparse.level", NA, "c"))
  expect_identical(
    bind_list(na_nms),
    matrix(
      c(1L, 3L, 5L, 2L, 4L, 6L),
      3,
      dimnames = list(c("deparse.level", "NA", "c"), NULL)
    )
  )
  twice <- setNames(list(1:2, 3:4), c("deparse.level", "deparse.level"))
  expect_identical(
    bind_list(twice),
    matrix(
      c(1L, 3L, 2L, 4L),
      2,
      dimnames = list(c("deparse.level", "deparse.level"), NULL)
    )
  )
  expect_identical(
    bind_list(twice, "cbind"),
    matrix(1:4, 2, dimnames = list(NULL, c("deparse.level", "deparse.level")))
  )
})
