test_that("as.data.frame.tf works", {
  # unnest = FALSE
  set.seed(1312)
  x <- tf_rgp(3)
  expected <- data_frame(x = 1:3)
  expected$x <- x
  df <- as.data.frame(x)
  expect_data_frame(df)
  expect_identical(df, expected)
  expect_identical(as.data.frame(df), expected)

  x <- tf_sparsify(x)
  expected <- data_frame(x = 1:3)
  expected$x <- x
  df <- as.data.frame(x)
  expect_identical(df, expected)
  expect_identical(as.data.frame(df), expected)

  # unnest = TRUE
  set.seed(1312)
  x <- tf_rgp(3)
  df <- as.data.frame(x, unnest = TRUE)
  expect_data_frame(
    df,
    types = c("factor", "numeric", "numeric"),
    nrows = 153,
    ncols = 3,
    row.names = "named"
  )
  expect_named(df, c("id", "arg", "value"))
  expect_identical(df$id, as.factor(rep(1:3, each = 51)))
  expect_identical(df$arg, rep(seq(0, 1, by = 0.02), 3))
  expect_identical(df$value, unlist(tf_evaluations(x), use.names = FALSE))
  expect_identical(as.data.frame(df), df)

  x <- tf_sparsify(x)
  df <- as.data.frame(x, unnest = TRUE)
  expect_data_frame(
    df,
    types = c("factor", "numeric", "numeric"),
    nrow = 74,
    ncol = 3,
    row.names = "named"
  )
  expect_named(df, c("id", "arg", "value"))
  expect_factor(df$id)
  expect_identical(df$arg, unlist(tf_arg(x), use.names = FALSE))
  expect_identical(df$value, unlist(tf_evaluations(x), use.names = FALSE))
  expect_identical(as.data.frame(df), df)
})

test_that("as.matrix.tf works", {
  set.seed(1312)
  x <- tf_rgp(3)

  # missing arg regular
  mat <- as.matrix(x)
  expect_matrix(mat, mode = "numeric", nrows = 3, ncols = 51)
  expect_identical(row.names(mat), as.character(1:3))
  expect_identical(colnames(mat), as.character(tf_arg(x)))
  expect_identical(attr(mat, "arg"), tf_arg(x))

  # missing arg irregular
  x_irreg <- tf_sparsify(x)
  expect_warning(
    mat <- as.matrix(x_irreg),
    "`interpolate = FALSE` and no values present for some `j`"
  )
  expect_matrix(mat, mode = "numeric", nrows = 3, ncols = 49)
  expect_identical(row.names(mat), as.character(1:3))
  arg <- tf_arg(x_irreg) |> sort_unique(simplify = TRUE)
  expect_identical(
    colnames(mat),
    as.character(arg)
  )
  expect_identical(attr(mat, "arg"), arg)

  # interpolate = TRUE
  expect_no_warning(mat <- as.matrix(x_irreg, interpolate = TRUE))
  expect_matrix(mat, mode = "numeric", nrows = 3, ncols = 49)
  expect_identical(row.names(mat), as.character(1:3))
  arg <- tf_arg(x_irreg) |> sort_unique(simplify = TRUE)
  expect_identical(
    colnames(mat),
    as.character(arg)
  )
  expect_identical(attr(mat, "arg"), arg)

  # arg provided
  arg <- seq(0, 1, by = 0.04)
  mat <- as.matrix(x, arg = arg)
  expect_matrix(mat, mode = "numeric", nrows = 3, ncols = 26)
  expect_identical(row.names(mat), as.character(1:3))
  expect_identical(colnames(mat), as.character(arg))
  expect_identical(attr(mat, "arg"), arg)
})

test_that("as.function.tf works", {
  set.seed(1312)
  x <- tf_rgp(3)
  fn <- as.function(x)
  expect_function(fn, args = "arg")
})

test_that("as.data.frame.tf_mv honours interpolate = FALSE on the union grid (#303)", {
  mv <- suppressWarnings(tfd_mv(list(
    x = tfd(matrix(1:22, nrow = 2), arg = seq(0, 1, length.out = 11)),
    y = tfd(matrix(1:14, nrow = 2), arg = seq(0, 1, length.out = 7))
  )))
  wide <- suppressWarnings(
    as.data.frame(mv, unnest = TRUE, long = FALSE, interpolate = FALSE)
  )
  mat <- suppressWarnings(as.matrix(mv, interpolate = FALSE))
  first <- wide[wide$id == "1", ]
  expect_equal(first$x, unname(mat[1, , "x"]))
  expect_equal(first$y, unname(mat[1, , "y"]))
  expect_true(anyNA(first$x) && anyNA(first$y))
  # default interpolation is unchanged
  expect_false(anyNA(as.data.frame(mv, unnest = TRUE, long = FALSE)$y))
  # explicit arg with interpolate = FALSE: only observed values survive
  at <- suppressWarnings(as.data.frame(
    mv,
    unnest = TRUE,
    long = FALSE,
    arg = c(0, 0.1),
    interpolate = FALSE
  ))
  expect_equal(at$x[at$id == "1"], c(1, 3))
  expect_equal(at$y[at$id == "1"], c(1, NA))
})

test_that("as.data.frame.tf_mv forwards ... (evaluator) on the union grid", {
  mv <- tfd_mv(list(
    x = tfd(matrix(1:6, nrow = 2), arg = c(0, 0.5, 1)),
    y = tfd(matrix(1:6, nrow = 2), arg = c(0, 0.5, 1))
  ))
  linear <- as.data.frame(mv, unnest = TRUE, long = FALSE, arg = 0.25)
  none <- as.data.frame(
    mv,
    unnest = TRUE,
    long = FALSE,
    arg = 0.25,
    evaluator = tf_approx_none
  )
  expect_equal(linear$x, c(2, 3))
  expect_true(all(is.na(none$x)))
})

test_that("curve names matching formals of rbind() survive unnesting (#322)", {
  y <- tfd(rbind(1:3, 4:6), arg = 1:3)
  nms <- c("deparse.level", "make.row.names")
  names(y) <- nms
  df <- as.data.frame(y, unnest = TRUE)
  expect_identical(dim(df), c(6L, 3L))
  expect_identical(levels(df$id), nms)
  expect_identical(as.character(df$id), rep(nms, each = 3))
  expect_equal(df$arg, rep(1:3, 2))
  expect_equal(df$value, 1:6)
  # same result as for ordinary names
  df_ab <- as.data.frame(setNames(y, c("a", "b")), unnest = TRUE)
  expect_equal(df[, -1], df_ab[, -1])
  # round trip restores names and values
  y_rt <- tfd(df)
  expect_named(y_rt, nms)
  expect_equal(tf_evaluations(y_rt), tf_evaluations(y))
  # tfb constructors go through tf_2_df()
  y5 <- tfd(rbind(1:5, c(6, 9, 7, 8, 10)), arg = 1:5)
  names(y5) <- nms
  yb <- tfb(y5, k = 4, penalized = FALSE, verbose = FALSE)
  expect_named(yb, nms)
  yb_ab <- tfb(
    setNames(y5, c("a", "b")),
    k = 4,
    penalized = FALSE,
    verbose = FALSE
  )
  expect_equal(tf_evaluations(yb), setNames(tf_evaluations(yb_ab), nms))
})

test_that("component names matching data_frame() formals survive (#322)", {
  set.seed(322)
  x <- tf_rgp(2, arg = 5L)
  y <- tf_rgp(2, arg = 5L)
  m <- tfd_mv(list(.size = x, .name_repair = y))
  wide <- as.data.frame(m, unnest = TRUE, long = FALSE)
  expect_named(wide, c("id", "arg", ".size", ".name_repair"))
  expect_identical(nrow(wide), 10L)
  expect_equal(wide$.size, as.vector(t(as.matrix(x))))
  expect_equal(wide$.name_repair, as.vector(t(as.matrix(y))))
  wide_c <- as.data.frame(m, unnest = TRUE, long = FALSE, grids = "component")
  expect_named(wide_c, c("id", "arg", ".size", ".name_repair"))
  expect_equal(wide_c$.size, wide$.size)
  expect_equal(wide_c$.name_repair, wide$.name_repair)
  empty <- as.data.frame(m[0], unnest = TRUE, long = FALSE)
  expect_named(empty, c("id", "arg", ".size", ".name_repair"))
  expect_identical(nrow(empty), 0L)
  evals <- tf_evaluations(m)
  expect_length(evals, 2)
  expect_named(evals[[2]], c("arg", ".size", ".name_repair"))
  expect_equal(evals[[2]]$.size, tf_evaluations(x)[[2]])
  expect_equal(evals[[2]]$.name_repair, tf_evaluations(y)[[2]])
})

test_that("unnesting on an empty grid gives 0 rows for tfd and tfb (#322)", {
  set.seed(322)
  x <- tf_rgp(3, arg = 11L)
  xs <- list(
    tfd_reg = x,
    tfd_irreg = tf_sparsify(x, dropout = 0.3),
    tfb_spline = tfb(x, k = 5, verbose = FALSE),
    tfb_fpc = tfb_fpc(x)
  )
  for (nm in names(xs)) {
    xs[[nm]][2] <- NA
  }
  for (nm in names(xs)) {
    df <- tf_2_df(xs[[nm]], arg = numeric())
    expect_identical(dim(df), c(0L, 3L), info = nm)
    expect_named(df, c("id", "arg", "value"), info = nm)
    expect_true(is.factor(df$id), info = nm)
    # with placeholder rows (as for as.data.frame(unnest = TRUE)): the NA
    # function keeps its row, the observed ones get none (no evaluations)
    df <- tf_2_df(xs[[nm]], arg = numeric(), na_rows = TRUE)
    expect_identical(nrow(df), 1L, info = nm)
    expect_identical(as.character(df$id), "2", info = nm)
    expect_true(is.na(df$arg) && is.na(df$value), info = nm)
    # only NA functions: one placeholder row each, in order
    all_na <- xs[[nm]]
    all_na[1:3] <- NA
    df <- tf_2_df(all_na, arg = numeric(), na_rows = TRUE)
    expect_identical(dim(df), c(3L, 3L), info = nm)
    expect_identical(as.character(df$id), c("1", "2", "3"), info = nm)
    expect_identical(levels(df$id), c("1", "2", "3"), info = nm)
    expect_true(all(is.na(df$arg)) && all(is.na(df$value)), info = nm)
    expect_identical(
      dim(tf_2_df(all_na, arg = numeric())),
      c(0L, 3L),
      info = nm
    )
  }
})

test_that("unnested data frames have default row names 1..N (#322)", {
  # (before #322, named tf gave row names "a.1", "a.2", ... from rbind())
  x <- tfd(rbind(1:3, 4:6), arg = 1:3)
  for (nms in list(NULL, c("a", "b"), c("deparse.level", "b"))) {
    names(x) <- nms
    df <- as.data.frame(x, unnest = TRUE)
    expect_identical(attr(df, "row.names"), 1:6)
    expect_identical(rownames(df), as.character(1:6))
  }
})
