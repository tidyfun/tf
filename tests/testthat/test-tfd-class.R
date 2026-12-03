test_that("tfd.numeric works", {
  # regular data
  set.seed(1234)
  x <- runif(100)
  f <- tfd(x)
  expect_s3_class(f, "tfd_reg")
  expect_length(f, 1)
  expect_identical(attr(f, "arg"), list(1:100))
  expect_identical(attr(f, "domain"), c(1L, 100L))
  expect_function(attr(f, "evaluator"), args = c("x", "arg", "evaluations"))
  expect_identical(attr(f, "evaluator_name"), "tf_approx_linear")

  # missing values: dropped with their arg, domain unchanged
  x[c(2, 4, 6)] <- NA
  f <- tfd(x)
  expect_s3_class(f, "tfd_reg")
  expect_length(f, 1)
  expect_identical(attr(f, "arg"), list((1:100)[-c(2, 4, 6)]))
  expect_identical(attr(f, "domain"), c(1L, 100L))
  expect_function(attr(f, "evaluator"), args = c("x", "arg", "evaluations"))
  expect_identical(attr(f, "evaluator_name"), "tf_approx_linear")

  # empty data: length-0 prototype with NA sentinel domain
  f <- tfd(numeric())
  expect_s3_class(f, "tfd_reg")
  expect_length(f, 0)
  expect_identical(attr(f, "arg"), list(numeric()))
  expect_identical(attr(f, "domain"), c(NA_real_, NA_real_))
  expect_function(attr(f, "evaluator"), args = c("x", "arg", "evaluations"))
  expect_identical(attr(f, "evaluator_name"), "tf_approx_linear")

  # single NA -> length-1 vector of NA functions (#241)
  for (x in list(NA_real_, NA_integer_)) {
    f <- suppressWarnings(tfd(x))
    expect_s3_class(f, "tfd_reg")
    expect_length(f, 1)
    expect_true(is.na(f))
    expect_function(attr(f, "evaluator"), args = c("x", "arg", "evaluations"))
    expect_identical(attr(f, "evaluator_name"), "tf_approx_linear")
  }
  # warn on NA-only input
  expect_warning(tfd(NA_real_), "NA")

  # evaluations must be inside the domain
  x <- 1:10
  expect_no_error(tfd(x, domain = c(1, 10)))
  expect_error(
    tfd(x, domain = c(2, 10)),
    "Evaluations must be inside the domain."
  )
  expect_error(
    tfd(x, domain = c(1, 9)),
    "Evaluations must be inside the domain."
  )
  expect_error(
    tfd(x, domain = c(2, 9)),
    "Evaluations must be inside the domain."
  )

  # constructor invariants
  expect_valid_tf(tfd(runif(100)))
  x_na <- runif(100)
  x_na[c(2, 4, 6)] <- NA
  expect_valid_tf(tfd(x_na))
  expect_valid_tf(tfd(numeric()))
})

test_that("tfd works consistently for partially missing data", {
  x <- tf_rgp(10)
  x_df <- x |> tf_2_df()
  x_df[x_df$id == "2", "value"] <- NA
  x_mat <- x |> as.matrix()
  x_mat[2, ] <- NA
  expect_warning(tfd(x_df), "NA")
  expect_class(tfd(x_df) |> suppressWarnings(), "tfd_reg")
  expect_equal(
    tfd(x_df) |> suppressWarnings(),
    tfd(x_mat) |> suppressWarnings()
  )

  x <- tf_rgp(10) |> tf_sparsify(0.8)
  x_df <- x |> tf_2_df()
  x_df[x_df$id == "2", "value"] <- NA
  x_mat <- x |> as.matrix() |> suppressWarnings()
  x_mat[2, ] <- NA
  expect_warning(tfd(x_df), "NA")
  expect_class(tfd(x_df) |> suppressWarnings(), "tfd_irreg")
  expect_equal(
    tfd(x_df) |> suppressWarnings(),
    tfd(x_mat) |> suppressWarnings()
  )

  expect_valid_tf(suppressWarnings(tfd(x_df)))
  expect_valid_tf(suppressWarnings(tfd(x_mat)))
})

test_that("NA creation warning uses singular/plural wording and lists indices", {
  x_one_na <- rbind(
    1:5,
    rep(NA_real_, 5)
  )
  expect_warning(
    tfd(x_one_na, arg = 1:5),
    "1 `NA` entry \\(empty function\\) created\\."
  )
  expect_warning(
    tfd(x_one_na, arg = 1:5),
    "Affected index: 2"
  )

  x_two_na <- rbind(
    rep(NA_real_, 5),
    1:5,
    rep(NA_real_, 5)
  )
  expect_warning(
    tfd(x_two_na, arg = 1:5),
    "2 `NA` entries \\(empty functions\\) created\\."
  )
  expect_warning(
    tfd(x_two_na, arg = 1:5),
    "Affected indices: 1, 3"
  )

  x_many_na <- rbind(
    1:5,
    matrix(NA_real_, nrow = 12, ncol = 5)
  )
  expect_warning(
    tfd(x_many_na, arg = 1:5),
    "Affected indices: 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, \\.{3}"
  )
})

test_that("tfd.list errors on mismatched per-entry lengths (#235)", {
  # different lengths with shared arg -> must not silently return tfd_reg
  expect_error(
    tfd(list(1:3, 1:5), arg = 1:5),
    "arg"
  )
  # different lengths and arg list -> irregular path catches it
  expect_error(
    tfd(list(1:3, 1:5), arg = list(1:3, 1:4)),
    "do not match"
  )
})

test_that("all-NA input yields length-n NA functions, not length-0 (#241)", {
  # vector of NAs
  x <- rep(NA_real_, 3)
  expect_warning(f <- tfd(x), "NA")
  expect_s3_class(f, "tfd")
  expect_length(f, 1) # one curve, all NA evaluations
  expect_true(is.na(f))

  # matrix with all-NA rows -> one NA function per row
  m <- matrix(NA_real_, nrow = 3, ncol = 5)
  expect_warning(f <- tfd(m, arg = 1:5), "NA")
  expect_length(f, 3)
  expect_true(all(is.na(f)))
})

test_that("all-NA list input preserves vec_size (#262)", {
  x <- suppressWarnings(tfd(
    list(NA_real_, NA_real_),
    arg = list(c(1, 2), c(1, 2))
  ))
  expect_length(x, 2)
  expect_true(all(is.na(x)))
  expect_warning(
    tfd(list(NA_real_, NA_real_), arg = list(c(1, 2), c(1, 2))),
    "NA"
  )
  # mixed NA and real entries keep working
  y <- suppressWarnings(tfd(
    list(NA_real_, c(1, 2)),
    arg = list(c(1, 2), c(1, 2))
  ))
  expect_length(y, 2)
  expect_equal(is.na(y), c(TRUE, FALSE))
  # validate_tf() accepts the result
  expect_valid_tf(x)
  expect_valid_tf(y)
})

test_that("tfd() length-0 prototype uses NA sentinel domain (#241)", {
  f <- tfd(numeric())
  expect_identical(attr(f, "domain"), c(NA_real_, NA_real_))
  expect_length(f, 0)
})

test_that("tfd.list infers irregular when lengths differ but arg list matches (#235)", {
  f <- tfd(list(1:3, 1:5), arg = list(1:3, 1:5))
  expect_s3_class(f, "tfd_irreg")
  expect_length(f, 2)
  expect_equal(tf_evaluations(f)[[1]], 1:3)
  expect_equal(tf_evaluations(f)[[2]], 1:5)
})

dup_id_arg_data <- function() {
  list(
    padded = data.frame(
      id = rep(1:2, each = 4),
      arg = rep(c(0, 0, 2, 2), 2),
      value = c(1, 1, 3, 3, 5, 5, 7, 7)
    ),
    irreg = data.frame(
      id = c("a", "a", "a", "b", "b", "b", "b"),
      arg = c(0, 0.3, 1, 0, 0.5, 0.5, 1),
      value = c(1, 2, 3, 1, 2, 2.5, 3)
    ),
    many = data.frame(
      id = factor(rep(letters[1:8], each = 12)),
      arg = rep(c(1:8, 1:4), 8),
      value = rep(c(1:8, 11:14), 8)
    ),
    mixed = data.frame(
      id = "a",
      arg = c(0, 0, 1, 1),
      value = c(1, 1, 2, 3)
    )
  )
}

test_that("tfd.data.frame reports duplicated (id, arg) pairs informatively (#311)", {
  # regular, "padded" long data: every row repeated
  padded <- dup_id_arg_data()$padded
  expect_error(tfd(padded), "duplicated \\(id, arg\\) pairs")
  # same data with custom column positions / names
  swapped <- padded[c("value", "arg", "id")]
  expect_error(
    tfd(swapped, id = "id", arg = "arg", value = "value"),
    "duplicated \\(id, arg\\) pairs"
  )

  # irregular, one bad id with conflicting values
  irreg <- dup_id_arg_data()$irreg
  err <- tryCatch(tfd(irreg), error = identity)
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "\"b\" has `arg` 0.5", fixed = TRUE)
  expect_no_match(msg, "\"a\"", fixed = TRUE)
  expect_match(msg, "aggregated first")
  expect_no_match(msg, "distinct")

  # exact duplicates only: hint at distinct(), not at aggregation
  err <- tryCatch(tfd(padded), error = identity)
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "distinct")
  expect_no_match(msg, "aggregated first")
  expect_match(msg, "padded")

  # mixed id: each duplicated arg is classified separately
  mixed <- dup_id_arg_data()$mixed
  err <- tryCatch(tfd(mixed), error = identity)
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(
    msg,
    "`arg` 1 more than once with different values, and `arg` 0 in identical rows",
    fixed = TRUE
  )
  expect_match(msg, "distinct")
  expect_match(msg, "aggregated first")

  # conflicting values only: no hint at padding
  msg <- cli::ansi_strip(conditionMessage(tryCatch(
    tfd(irreg),
    error = identity
  )))
  expect_no_match(msg, "padded")

  # many duplicated args for one id: listing is capped
  long <- data.frame(id = 1, arg = rep(1:8, 2), value = 1)
  msg <- cli::ansi_strip(conditionMessage(tryCatch(
    tfd(long),
    error = identity
  )))
  expect_match(msg, "1, 2, 3, ..., 7, and 8", fixed = TRUE)

  # many bad ids: listing is capped
  many <- dup_id_arg_data()$many
  err <- tryCatch(tfd(many), error = identity)
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "and 3 other ids")
  expect_no_match(msg, "\"f\"", fixed = TRUE)
})

test_that("tfd.data.frame aborts on ids that collide as labels (#322)", {
  noisy <- data.frame(
    id = c(1, 1, 1 + 1e-15, 1 + 1e-15),
    arg = c(0, 1, 0, 1),
    value = 1:4
  )
  err <- tryCatch(tfd(noisy), error = identity)
  expect_s3_class(err, "rlang_error")
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "distinct as labels", fixed = TRUE)
  expect_match(msg, "2 different id values collapse to the label \"1\"")
  expect_match(msg, "unambiguous ids")
  expect_match(msg, "match(id, unique(id))", fixed = TRUE)
  expect_match(
    msg,
    "Converting them with `as.character()` does not help",
    fixed = TRUE
  )
  # also when the colliding ids are not adjacent, and via tfd_mv()
  sums <- data.frame(id = c(0.1 + 0.2, 2, 0.3), arg = 0, value = 1:3)
  expect_error(tfd(sums), "label \"0.3\"")
  expect_error(tfd_mv(cbind(noisy, v2 = 1), value = 3:4), "distinct as labels")
  # several collision groups are all listed
  two <- data.frame(
    id = c(1, 1 + 1e-15, 2, 2 + 1e-15),
    arg = 0,
    value = 1:4
  )
  expect_match(
    cli::ansi_strip(conditionMessage(tryCatch(tfd(two), error = identity))),
    "4 different id values collapse to the labels \"1\" and \"2\""
  )
  # unambiguous numeric ids, NA ids, factor and character ids are fine
  ok <- data.frame(
    id = c(0.3, 0.3, 1e-15, 1e-15, NA),
    arg = c(0, 1, 0, 1, 0),
    value = 1:5
  )
  f <- tfd(ok)
  expect_named(f, c("0.3", "1e-15"))
  expect_equal(tf_evaluations(f), list(`0.3` = c(1, 2), `1e-15` = c(3, 4)))
  ok$id <- factor(ok$id)
  expect_named(tfd(ok), c("0.3", "1e-15"))
})

test_that("ids with classes are still checked and still work (#322)", {
  # integer-backed S3 ids (Date): checked via their labels, which are fine
  d <- structure(c(19000L, 19000L, 19001L, 19001L), class = "Date")
  expect_identical(typeof(d), "integer")
  f <- tfd(data.frame(id = d, arg = c(0, 1, 0, 1), value = 1:4))
  expect_named(f, c("2022-01-08", "2022-01-09"))
  expect_equal(unname(tf_evaluations(f)), list(c(1, 2), c(3, 4)))
  # sub-second POSIXct ids: whether their labels differ depends on the R
  # version's as.character() -- distinct labels work, others abort ...
  p <- as.POSIXct(c(0, 0, 0.5, 0.5), origin = "1970-01-01", tz = "UTC")
  labels <- as.character(unique(p))
  df <- data.frame(id = p, arg = c(0, 1, 0, 1), value = 1:4)
  if (anyDuplicated(labels)) {
    expect_error(tfd(df), "distinct as labels")
  } else {
    f <- tfd(df)
    expect_length(f, 2)
    expect_named(f, labels)
    expect_equal(unname(tf_evaluations(f)), list(c(1, 2), c(3, 4)))
  }
  # ... ids that differ below the printed precision are caught
  p_noisy <- as.POSIXct(
    c(0.5, 0.5, 0.5 + 1e-9, 0.5 + 1e-9),
    origin = "1970-01-01",
    tz = "UTC"
  )
  expect_error(
    tfd(data.frame(id = p_noisy, arg = c(0, 1, 0, 1), value = 1:4)),
    "distinct as labels"
  )
})

test_that("assert_unambiguous_ids() checks labels, not values (#322)", {
  expect_identical(assert_unambiguous_ids(c(2, 1, 2)), c(2, 1, 2))
  expect_identical(assert_unambiguous_ids(c("a", "a")), c("a", "a"))
  expect_silent(assert_unambiguous_ids(factor(c("b", "a", "b"))))
  expect_silent(assert_unambiguous_ids(c(1, NA, NA)))
  expect_silent(assert_unambiguous_ids(integer(0)))
  expect_identical(assert_unambiguous_ids(c(3L, NA, 3L)), c(3L, NA, 3L))
  expect_identical(assert_unambiguous_ids(c(TRUE, NA)), c(TRUE, NA))
  expect_error(assert_unambiguous_ids(c(1, 1 + 1e-15)), "label \"1\"")
  expect_error(assert_unambiguous_ids(c(NA, 1, 1 + 1e-15, NA)), "label \"1\"")
  # as.character() would merge the colliding ids silently, as the message says
  noisy <- data.frame(id = c(1, 1 + 1e-15), arg = c(0, 1), value = 1:2)
  noisy$id <- as.character(noisy$id)
  expect_length(tfd(noisy), 1)
})

test_that("tfd.data.frame duplicate check has no false positives (#311)", {
  set.seed(1312)
  arg <- c(0, 0.5, 1)
  for (id in list(rep(1:3, each = 3), rep(c("x", "y", "z"), each = 3))) {
    d <- data.frame(id = id, arg = rep(arg, 3), value = rnorm(9))
    expect_no_error(tfd(d))
    d$id <- factor(d$id, levels = rev(unique(d$id)))
    expect_no_error(tfd(d))
  }
  # same arg in different ids is fine, also for irregular data
  irreg <- data.frame(
    id = c(1, 1, 2, 2, 2),
    arg = c(0, 1, 0, 0.2, 1),
    value = 1:5
  )
  expect_s3_class(tfd(irreg), "tfd_irreg")
  # NA values sharing an (id, arg) with an observed value are dropped as before
  with_na <- data.frame(
    id = c(1, 1, 1, 2, 2, 2),
    arg = c(0, 0, 1, 0, 0.5, 1),
    value = c(NA, 5, 1, 1, 2, 3)
  )
  f <- tfd(with_na)
  expect_equal(tf_evaluations(f)[[1]], c(5, 1))
})

test_that("duplicated (id, arg) error message (#311)", {
  dat <- dup_id_arg_data()
  expect_snapshot(tfd(dat$padded), error = TRUE)
  expect_snapshot(tfd(dat$irreg), error = TRUE)
  expect_snapshot(tfd(dat$many), error = TRUE)
  expect_snapshot(tfd(dat$mixed), error = TRUE)
})

test_that("tfd.data.frame handles NA rows in regular data (#314)", {
  # NA values at args not observed in all functions, incl. duplicated
  # (id, arg) pairs (#311) and leading all-NA functions on another grid:
  # previously cryptic errors or corrupt objects
  cases <- list(
    leading_all_na = list(
      data.frame(
        id = c(1, 1, 2, 2, 2),
        arg = c(0, .5, 0, .7, 1),
        value = c(NA, NA, 1, 2, 3)
      ),
      arg = c(0, .7, 1),
      evals = list(NULL, c(1, 2, 3))
    ),
    # same grid length, different args
    leading_all_na_same_length = list(
      data.frame(
        id = c(1, 1, 2, 2),
        arg = c(0, .5, 0, 1),
        value = c(NA, NA, 1, 2)
      ),
      arg = c(0, 1),
      evals = list(NULL, c(1, 2))
    ),
    first_partial = list(
      data.frame(
        id = c(1, 1, 1, 2, 2),
        arg = c(0, .5, 1, 0, 1),
        value = c(1, NA, 2, 3, 4)
      ),
      arg = c(0, 1),
      evals = list(c(1, 2), c(3, 4))
    ),
    later_partial = list(
      data.frame(
        id = c(1, 1, 2, 2, 2),
        arg = c(0, 1, 0, .5, 1),
        value = c(1, 2, 3, NA, 4)
      ),
      arg = c(0, 1),
      evals = list(c(1, 2), c(3, 4))
    ),
    dup_single = list(
      data.frame(id = 1, arg = c(0, 0, 1), value = c(NA, 1, 2)),
      arg = c(0, 1),
      evals = list(c(1, 2))
    ),
    dup_later_id = list(
      data.frame(
        id = c("a", "a", "b", "b", "b"),
        arg = c(0, 1, 0, 0, 1),
        value = c(1, 2, NA, 3, 4)
      ),
      arg = c(0, 1),
      evals = list(c(1, 2), c(3, 4))
    ),
    # NA at an arg shared by all functions: reduced grid, same domain
    shared_na = list(
      data.frame(
        id = rep(1:2, each = 3),
        arg = rep(c(0, .5, 1), 2),
        value = c(1, NA, 2, 3, NA, 4)
      ),
      arg = c(0, 1),
      evals = list(c(1, 2), c(3, 4))
    )
  )
  for (case in cases) {
    f <- suppressWarnings(tfd(case[[1]]))
    expect_s3_class(f, "tfd_reg")
    expect_no_error(validate_tf(f))
    expect_equal(tf_arg(f), case$arg)
    expect_equal(tf_domain(f), range(case[[1]]$arg))
    expect_equal(unname(unclass(f)), case$evals, ignore_attr = TRUE)
    # round trip on the observed values
    back <- suppressWarnings(tfd(
      as.data.frame(f, unnest = TRUE),
      domain = tf_domain(f)
    ))
    expect_equal(tf_evaluations(back), tf_evaluations(f))
    expect_equal(tf_arg(back), tf_arg(f))
  }
  expect_warning(tfd(cases$leading_all_na[[1]]), "1 `NA` entry")

  # NA at the end of the grid: reduced grid, domain kept
  f <- tfd(data.frame(id = 1, arg = 0:2, value = c(1, 2, NA)))
  expect_equal(tf_arg(f), 0:1)
  expect_equal(tf_domain(f), c(0, 2))
  f <- tfd(data.frame(id = 1, arg = c(0, 0, 1, 2), value = c(NA, 1, 2, NA)))
  expect_equal(tf_arg(f), c(0, 1))
  expect_equal(tf_domain(f), c(0, 2))

  # order of functions doesn't change when leading NA rows are dropped
  d <- data.frame(
    id = factor(c("b", "a", "a", "a", "b", "b"), levels = c("a", "b", "x")),
    arg = c(.5, 0, .5, 1, 0, 1),
    value = c(NA, 1, NA, 2, 3, 4)
  )
  f <- tfd(d)
  expect_equal(names(f), c("b", "a"))
  expect_equal(unname(tf_evaluations(f)), list(c(3, 4), c(1, 2)))

  # two observed values at one (id, arg) still error, also next to an NA row
  expect_error(
    tfd(data.frame(id = 1, arg = c(0, 0, 0, 1), value = c(1, 2, NA, 3))),
    "duplicated \\(id, arg\\) pairs"
  )

  # all-NA data with duplicated (id, arg) pairs: valid NA function
  expect_warning(
    f <- tfd(data.frame(id = 1, arg = c(1, 0, 0, 1), value = NA_real_)),
    "1 `NA` entry"
  )
  expect_equal(tf_arg(f), c(0, 1))
  expect_no_error(validate_tf(f))
  # a duplicated matrix grid aborts, also for all-NA matrices (D1, #319; was:
  # a valid NA function on the grid c(0, 1))
  expect_error(
    tfd(matrix(NA_real_, 2, 3), arg = c(0, 0, 1)),
    class = "tf_error_duplicated_arg"
  )
})

test_that("tfd constructors handle missing values consistently (#314)", {
  # missing evaluations are dropped; functions observed on the same grid are
  # regular, also for unsorted input
  expect_reg <- function(f, arg, domain = range(arg)) {
    expect_s3_class(f, "tfd_reg")
    expect_no_error(validate_tf(f))
    expect_equal(tf_arg(f), arg)
    expect_equal(tf_domain(f), domain)
  }
  expect_reg(
    tfd(list(cbind(c(0, .5, 1), c(1, NA, 2)), cbind(c(1, 0), c(4, 3)))),
    c(0, 1)
  )
  expect_reg(
    tfd(data.frame(id = c(1, 1, 2, 2), arg = c(0, 1, 1, 0), value = 1:4)),
    c(0, 1)
  )
  # the same rule for all input formats: an arg that is NA in every function
  # drops out of the shared grid ...
  mat <- rbind(c(0, NA, 4), c(2, NA, 6))
  df <- data.frame(id = rep(1:2, each = 3), arg = 0:2, value = c(t(mat)))
  for (f in list(
    tfd(mat, arg = 0:2),
    tfd(df),
    tfd(list(mat[1, ], mat[2, ]), arg = 0:2)
  )) {
    expect_reg(f, c(0, 2))
  }
  expect_reg(tfd(c(1, NA, 3)), c(1, 3))
  # ... while missing values at different args give irregular data
  f <- tfd(rbind(c(1, NA, 2), c(3, 4, NA)), arg = c(0, .5, 1))
  expect_s3_class(f, "tfd_irreg")
  expect_equal(tf_domain(f), c(0, 1))

  # leading all-NA entries without arg, incl. logical NA vectors
  for (data in list(list(c(NA, NA), 1:2), list(NA_real_, c(3, 4)))) {
    f <- suppressWarnings(tfd(data))
    expect_reg(f, 1:2)
    expect_true(is.na(f[1]))
  }

  # all-NA functions don't constrain an explicit domain ...
  d <- data.frame(
    id = c(1, 1, 2, 2, 2),
    arg = c(-5, 10, 0, .7, 1),
    value = c(NA, NA, 1, 2, 3)
  )
  expect_reg(suppressWarnings(tfd(d, domain = c(0, 1))), c(0, .7, 1))
  # ... but count for the default domain
  expect_equal(tf_domain(suppressWarnings(tfd(d))), c(-5, 10))
  # observed values outside an explicit domain still error
  expect_error(
    suppressWarnings(tfd(d, domain = c(0, .5))),
    "inside the domain"
  )

  # all-NA input: valid vectors of NA functions on the supplied grid
  all_na <- list(
    tfd(data.frame(id = c(1, 1, 2, 2), arg = c(0, .5, 0, 2), value = NA)),
    tfd(data.frame(id = 1, arg = c(0, 5), value = NA_real_), domain = c(0, 1)),
    tfd(data.frame(id = 1, arg = c(0, Inf), value = NA_real_)),
    tfd(NA_real_)
  ) |>
    suppressWarnings()
  for (f in all_na) {
    expect_true(all(is.na(f)))
    expect_no_error(validate_tf(f))
  }
  expect_equal(tf_arg(all_na[[1]]), c(0, .5, 2))
  expect_equal(tf_arg(all_na[[2]]), 0)

  # no usable id or arg: length-0 prototype
  f <- tfd(data.frame(id = c(NA, NA), arg = c(0, 1), value = c(1, 2)))
  expect_length(f, 0)
  expect_no_error(validate_tf(f))
  # non-finite args with missing values are dropped
  expect_reg(
    tfd(data.frame(id = 1, arg = c(0, 1, Inf), value = c(1, 2, NA))),
    c(0, 1)
  )
})

test_that("tfd.list handles missing values like tfd.matrix (#314)", {
  # NAs are not moved to other args (previously: values at arg 3 put at 2)
  for (data in list(
    list(c(1, NA, 3), c(4, NA, 6)),
    list(c(1, NA, 3), c(4, 5, 6))
  )) {
    f <- suppressWarnings(tfd(data))
    m <- suppressWarnings(tfd(do.call(rbind, data)))
    expect_identical(class(f), class(m))
    expect_equal(tf_arg(f), tf_arg(m), ignore_attr = TRUE)
    expect_equal(tf_evaluations(f), tf_evaluations(m), ignore_attr = TRUE)
  }
  f <- tfd(
    list(c(1, NA, 3), c(2, NA, 4)),
    arg = list(c(0, .5, 1), c(0, .5, 1))
  )
  expect_equal(tf_arg(f), c(0, 1))
  # default domain includes args of missing values
  f <- tfd(list(c(1, 2, NA), c(1, NA, NA)), arg = 0:2)
  expect_equal(tf_domain(f), c(0, 2))
  f <- suppressWarnings(tfd(list(c(NA, 1), c(NA, NA)), arg = list(0:1, 2:3)))
  expect_equal(tf_domain(f), c(0, 3))
  expect_no_error(validate_tf(f))

  # NA entries next to 2-column entries
  for (data in list(
    list(NA, data.frame(a = 0:1, v = 1:2)),
    list(c(NA, NA), cbind(0:1, 3:4))
  )) {
    f <- suppressWarnings(tfd(data))
    expect_equal(tf_arg(f), 0:1)
    expect_true(is.na(f[1]))
  }
  expect_error(tfd(list(1:2, cbind(1:2, 3:4))), "dimension 2")
  expect_error(tfd(list(1:2, 1:3)), "different lengths")

  # arg names are dropped
  f <- tfd(list(1:3, 4:6), arg = list(c(a = 0, b = .5, c = 1), c(0, .6, 1)))
  expect_null(names(tf_arg(f)[[1]]))
})

test_that("tfd constructors give clear errors for unusable arg/domain (#314)", {
  expect_error(
    tfd(data.frame(id = 1, arg = c(0, 1, Inf), value = 1:3)),
    "must be finite"
  )
  expect_error(
    tfd(data.frame(id = 1:2, arg = 0, value = 1:2)),
    "single `arg` value"
  )
  # explicit domains are checked, also for all-NA input
  for (domain in list(c(1, 0), c(0, NA), c(0, 0))) {
    expect_error(
      suppressWarnings(tfd(
        data.frame(id = 1, arg = 0:1, value = NA_real_),
        domain = domain
      )),
      "domain"
    )
  }
  # names are repaired for all-NA input, too
  f <- suppressWarnings(suppressMessages(
    tfd(list(a = c(NA, NA), a = c(NA, NA)), arg = 1:2)
  ))
  expect_equal(anyDuplicated(names(f)), 0)
  # all-NA irregular input (as from new_tfd(regular = FALSE))
  f <- suppressWarnings(new_tfd(
    list(1:2),
    list(c(NA_real_, NA_real_)),
    regular = FALSE,
    evaluator = default_evaluator()
  ))
  expect_s3_class(f, "tfd_irreg")
  expect_no_error(validate_tf(f))
})

test_that("validate_tf accepts the NA domain only for all-NA vectors (#314)", {
  f <- suppressWarnings(tfd(NA_real_))
  expect_no_error(validate_tf(f))
  g <- tfd(1:3)
  attr(g, "domain") <- c(NA_real_, NA_real_)
  expect_error(validate_tf(g), "domain")
  attr(f, "domain") <- c(0, NA_real_)
  expect_error(validate_tf(f), "domain")
})

test_that("missing values from re-evaluation are handled centrally (#314)", {
  # all evaluations NA: NA function, not a length-0 vector
  f <- tfd(1:2, arg = 0:1, domain = c(0, 3))
  g <- suppressWarnings(tfd(f, arg = 2:3))
  expect_length(g, 1)
  expect_true(is.na(g))
  expect_no_error(validate_tf(g))
  # warning matches result: all-NA functions don't make the rest irregular
  x <- c(tfd(rbind(1:3, 4:6), arg = 0:2, domain = c(0, 3)), NA)
  # (the NA function of `x` stays NA silently, D2, #319; was: also a
  # "1 `NA` entry" warning)
  expect_warning(g <- tfd(x, arg = c(1, 2.5)), "reduced grid")
  expect_s3_class(g, "tfd_reg")
  expect_equal(tf_arg(g), 1)
  # grids are compared by value, not storage mode
  f <- tfd(list(cbind(0:1, 2:3), cbind(c(1, 0), c(5, 4))))
  expect_s3_class(f, "tfd_reg")
  expect_equal(tf_evaluations(f), list(c(2, 3), c(4, 5)), ignore_attr = TRUE)
  # all-missing 2-column entries are NA functions
  f <- suppressWarnings(
    tfd(list(data.frame(arg = c(0, .5, 1), value = NA_real_)))
  )
  expect_true(is.na(f))
  expect_equal(tf_arg(f), c(0, .5, 1))
  # zooming into a window without data for some functions
  x <- suppressWarnings(tfd(rbind(1:3, rep(NA_real_, 3))))
  z <- suppressWarnings(tf_zoom(x, 1, 3))
  expect_length(z, 2)
  expect_true(is.na(z[2]))
  x <- tfd(list(cbind(c(0, .2, 1), 1:3), cbind(c(0, .5, 1), 1:3)))
  z <- suppressWarnings(tf_zoom(x, .3, .8))
  expect_true(is.na(z[1]))
  expect_no_error(validate_tf(z))
})

test_that("NA handling: regressions from review of #314", {
  # concatenation must not merge different single-point grids
  x <- tfd(data.frame(id = "a", arg = 0:1, value = c(2, NA)))
  y <- tfd(data.frame(id = "b", arg = 0:1, value = c(NA, 3)))
  for (xy in list(c(x, y), vctrs::vec_c(x, y))) {
    m <- as.matrix(xy)
    expect_equal(attr(m, "arg"), c(0, 1))
    expect_equal(unname(m), rbind(c(2, NA), c(NA, 3)), ignore_attr = TRUE)
  }

  # tfd.tf: vectors of NA functions (unknown domain) and explicit domains
  na_f <- suppressWarnings(tfd(NA_real_))
  expect_no_error(validate_tf(suppressWarnings(tfd(na_f))))
  expect_error(tfd(tfd(1:3), domain = c(3, 2, 1)), "domain")
  expect_equal(tf_domain(tfd(tfd(1:3), domain = c(0, 4))), c(0, 4))
  # warning must match the returned class
  f <- tfd(rbind(1:3, 4:6), arg = 0:2, domain = c(0, 4))
  expect_warning(
    g <- tfd(f, arg = list(c(0, 1, 3), c(0, 2, 3))),
    "irregular"
  )
  expect_s3_class(g, "tfd_irreg")

  # objects from older versions storing NA evaluations in a tfd_reg
  legacy <- tfd(rbind(1:3, 4:6, 7:9), arg = 0:2)
  attr_bak <- attributes(legacy)
  legacy <- unclass(legacy)
  legacy[[1]] <- c(NA, 10, 20)
  legacy[[2]] <- c(NA_real_, NA, NA)
  attributes(legacy) <- attr_bak
  expect_identical(is.na(legacy), c(FALSE, TRUE, FALSE))
  g <- suppressWarnings(tfd(legacy, arg = c(0, 2)))
  expect_equal(tf_evaluations(g)[[1]], 20)
  expect_null(tf_evaluations(g)[[2]])
  expect_no_error(validate_tf(suppressWarnings(tfd(legacy))))

  # invalid inputs error in the constructor, not later
  expect_error(tfd(list(NA_real_), arg = c(FALSE, TRUE)), "numeric")
  expect_error(
    tfd(data.frame(id = 1, arg = 0, value = 1)[0, ], domain = "bad"),
    "domain"
  )
  p <- matrix(numeric(), 0, 2)
  expect_no_error(validate_tf(tfd(list(p, p))))

  # logical NA input gives NA functions
  expect_length(suppressWarnings(tfd(NA)), 1)
  f <- suppressWarnings(
    tfd(list(
      data.frame(arg = 0:1, value = NA),
      data.frame(arg = 0:1, value = 1:2)
    ))
  )
  expect_true(is.na(f[1]))
  expect_equal(tf_arg(f), 0:1)

  # plotting only NA functions errors informatively
  expect_error(plot(na_f), "all functions")
})

test_that("NA handling: regressions from 2nd review of #314", {
  # distinct single-point grids are never merged, also far from 0
  for (offset in c(1e9, 1e15)) {
    a <- tfd(c(2, NA), arg = offset + 0:1)
    b <- tfd(c(NA, 3), arg = offset + 0:1)
    expect_equal(attr(as.matrix(c(a, b)), "arg"), offset + 0:1)
  }
  # ... while identical ones are
  expect_s3_class(c(a, a), "tfd_reg")
  # explicit unknown domain is invalid for observed data, fine for NA input
  expect_error(tfd(1:3, domain = c(NA_real_, NA_real_)), "domain")
  expect_no_error(validate_tf(
    suppressWarnings(tfd(NA_real_, domain = c(NA_real_, NA_real_)))
  ))
  # empty input keeps the domain of a supplied grid
  expect_equal(tf_domain(tfd(tfd(), arg = 2:4)), c(2, 4))
  # zero-row (arg, value)-pairs give the length-0 prototype
  p <- matrix(numeric(), 0, 2)
  expect_length(tfd(list(p, p)), 0)
  expect_length(tfd(list(p)), 0)
  # cleaning up legacy NAs uses the replacement evaluator
  legacy <- tfd(matrix(c(4, 5, 6, 7), 1), arg = 0:3)
  attr_bak <- attributes(legacy)
  legacy <- unclass(legacy)
  legacy[[1]] <- c(4, NA, 6, 7)
  attributes(legacy) <- attr_bak
  attr(legacy, "evaluator_name") <- "not_a_function_anywhere"
  expect_equal(
    tf_evaluations(tfd(
      legacy,
      arg = c(0, 2, 3),
      evaluator = "tf_approx_linear"
    ))[[1]],
    c(4, 6, 7)
  )
  # all-NA plots: empty panel with explicit ylim, informative error otherwise
  na3 <- suppressWarnings(tfd(rep(NA_real_, 3)))
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(na3, ylim = 0:1))
  # unknown domain: needs xlim, too
  na1 <- suppressWarnings(tfd(NA_real_))
  expect_error(plot(na1, ylim = 0:1), "xlim")
  expect_no_error(plot(na1, ylim = 0:1, xlim = 0:1))
  expect_no_error(plot(as.tfd_irreg(na3), ylim = 0:1))
  expect_error(plot(na3), "ylim")
  expect_error(plot(na3, type = "lasagna", ylim = 0:1), "spaghetti")
})

test_that("long-format round trips keep NA functions in place (#314)", {
  reg <- suppressWarnings(tfd(rbind(a = 1:3, z = NA, b = 4:6)))
  irreg <- suppressWarnings(tfd(rbind(a = c(1, NA, 3), z = NA_real_, b = 4:6)))
  for (x in list(reg, irreg)) {
    d <- as.data.frame(x, unnest = TRUE)
    y <- suppressWarnings(tfd(d, domain = tf_domain(x)))
    expect_equal(y, x)
  }
  d <- as.data.frame(irreg, unnest = TRUE)
  expect_identical(levels(d$id), c("a", "z", "b"))
  expect_true(is.na(d$arg[d$id == "z"]) && is.na(d$value[d$id == "z"]))
  # explicit arg: NA functions are NA there
  d <- tf_2_df(irreg, arg = c(1, 2.5))
  expect_identical(nrow(d), 6L)
  expect_true(all(is.na(d$value[d$id == "z"])))
  # no placeholder rows for observed functions on an empty grid
  expect_identical(nrow(tf_2_df(tfd(1:3), arg = numeric())), 0L)
  d <- tf_2_df(
    irreg[c("a", "z")],
    arg = list(numeric(), numeric()),
    na_rows = TRUE
  )
  expect_identical(nrow(d), 1L)
  expect_identical(as.character(d$id), "z")

  # ids whose rows all have NA arg (or value) become NA functions, in order
  f <- suppressWarnings(tfd(data.frame(
    id = c("z", "a", "a", "b"),
    arg = c(NA, 0, 1, 1),
    value = c(1, 1, 2, NA)
  )))
  expect_identical(names(f), c("z", "a", "b"))
  expect_identical(is.na(f), c(z = TRUE, a = FALSE, b = TRUE))
  expect_equal(tf_domain(f), c(0, 1))
  # logical all-NA arg column
  f <- suppressWarnings(tfd(data.frame(id = "a", arg = NA, value = 1)))
  expect_length(f, 1)
  expect_true(is.na(f))
  # rows without id are still dropped
  expect_length(
    tfd(data.frame(id = c(1, 1, NA), arg = c(0, 1, 0), value = 1:3)),
    1
  )
})

test_that("internal consumers of unnested data ignore NA functions (#317)", {
  set.seed(2)
  g <- tf_jiggle(tf_sparsify(tf_rgp(4), dropout = .3))
  g[2] <- NA
  set.seed(3)
  bs <- tfb(tf_rgp(3), verbose = FALSE)
  expect_no_error(suppressWarnings(tf_rebase(g, bs)))
  set.seed(4)
  fp <- tfb_fpc(tf_rgp(6))
  expect_no_error(suppressWarnings(tf_rebase(g, fp)))
  set.seed(5)
  h <- tf_jiggle(tf_sparsify(tf_rgp(4), dropout = .3))
  h[2] <- NA
  expect_no_warning(gh <- tf_combine(g, h))
  expect_length(gh, 4)
  expect_identical(unname(which(is.na(gh))), 2L)
  # placeholder rows only in user-facing unnested data frames
  expect_true(anyNA(as.data.frame(g, unnest = TRUE)$arg))
  expect_false(anyNA(tf_2_df(g)$arg))
  mv <- suppressWarnings(tfd_mv(list(x = g, y = g)))
  expect_identical(
    nrow(as.data.frame(mv, unnest = TRUE)),
    nrow(as.data.frame(mv, unnest = TRUE, grids = "component"))
  )
})

test_that("multi-point grids far from 0 are compared on the scale of arg", {
  a <- tfd(1:3, arg = 1e9 + c(0, 1, 2))
  b <- tfd(4:6, arg = 1e9 + c(0, 1, 3))
  expect_warning(ab <- c(a, b), "incompatible")
  expect_s3_class(ab, "tfd_irreg")
  expect_equal(tf_arg(ab)[[2]], 1e9 + c(0, 1, 3))
  expect_s3_class(c(a, a), "tfd_reg")
})

test_that("NA handling: fixes from council review of #317", {
  # tfd.tf() leaves the unknown-domain sentinel to new_tfd()
  na1 <- suppressWarnings(tfd(NA_real_))
  expect_no_error(validate_tf(
    suppressWarnings(tfd(na1, domain = c(NA_real_, NA_real_)))
  ))
  expect_error(tfd(tfd(1:3), domain = c(NA_real_, NA_real_)), "domain")

  # only numeric/logical NA vectors are NA functions
  expect_error(tfd(list(NA_character_)))
  expect_error(
    tfd(list(data.frame(arg = 0:1, v = NA_character_))),
    "numeric"
  )
  expect_no_warning(e <- tfd(list(numeric(0), numeric(0))))
  expect_length(e, 0)
  expect_no_error(validate_tf(e))

  # empty input with a supplied grid gives valid prototypes
  for (e in list(
    suppressWarnings(tfd(NULL, arg = 2:4)),
    tfd(matrix(numeric(), 0, 3), arg = c(2, 1, 1)),
    tfd(matrix(numeric(), 0, 2), arg = 0:1, domain = 2:3),
    tfd(tfd(), arg = c(0, 1, Inf))
  )) {
    expect_length(e, 0)
    expect_no_error(validate_tf(e))
  }
  expect_equal(tf_arg(suppressWarnings(tfd(NULL, arg = 2:4))), 2:4)

  # evaluation at a single arg far from 0 is not snapped to another arg
  grid <- 1e15 + 0:1
  x <- suppressWarnings(tfd(c(7, NA), arg = grid))
  expect_true(is.na(tf_evaluate(x, arg = grid[2])[[1]]))
  expect_equal(tf_evaluate(x, arg = grid[1])[[1]], 7)
})

test_that("args equal up to float noise are the same point (#317)", {
  a <- seq(0.1, 0.7, length.out = 7)
  b <- a
  b[3] <- 0.1 + 0.2 # differs from a[3] by float noise
  for (ev in c(
    "tf_approx_linear",
    "tf_approx_none",
    "tf_approx_nocb",
    "tf_approx_fill_extend"
  )) {
    f <- tfd(matrix(sin(a), 1), arg = a, evaluator = !!ev)
    expect_identical(tf_evaluate(f, arg = b)[[1]], sin(a), info = ev)
  }
  f <- tfd(matrix(sin(a), 1), arg = a, evaluator = tf_approx_none)
  expect_identical(tf_arg(tfd(f, arg = b)), b)
  # ... but distinct args far from 0 are not
  g <- suppressWarnings(tfd(c(7, NA), arg = 1e15 + 0:1))
  expect_true(is.na(tf_evaluate(g, arg = 1e15 + 1)[[1]]))
  # single-point grids in c(): float noise merges, distinct values don't
  p <- tfd(matrix(1), arg = 0.3, domain = 0:1)
  q <- tfd(matrix(2), arg = 0.1 + 0.2, domain = 0:1)
  expect_s3_class(c(p, q), "tfd_reg")
  r <- tfd(matrix(2), arg = 0.4, domain = 0:1)
  expect_warning(pr <- c(p, r), "incompatible")
  expect_s3_class(pr, "tfd_irreg")
})

test_that("tfd.list(): empty entries next to observed ones are NA functions", {
  for (data in list(
    list(1:3, numeric(0)),
    list(cbind(1:3, 1:3), numeric(0)),
    list(logical(0), 1:2)
  )) {
    f <- suppressWarnings(tfd(data))
    expect_length(f, 2)
    expect_identical(sum(is.na(f)), 1L)
    expect_no_error(validate_tf(f))
  }
  # logical NA domain is the unknown-domain sentinel, too
  expect_error(tfd(1:3, domain = c(NA, NA)), "unknown")
})

test_that("tf_combine() keeps NA functions in place (#317)", {
  set.seed(3)
  g <- as.tfd_irreg(tf_rgp(3, arg = seq(0, 1, length.out = 11)))
  h <- as.tfd_irreg(tf_rgp(3, arg = seq(1.1, 2, length.out = 10)))
  g1 <- g
  g1[1] <- NA
  gh <- tf_combine(g1, h)
  expect_length(gh, 3)
  expect_false(any(is.na(gh)))
  expect_equal(tf_arg(gh)[[1]], tf_arg(h)[[1]])
  expect_equal(
    tf_evaluations(gh)[[2]],
    c(tf_evaluations(g)[[2]], tf_evaluations(h)[[2]])
  )
  h1 <- h
  h1[1] <- NA
  gh <- tf_combine(g1, h1, strict = TRUE)
  expect_length(gh, 3)
  expect_identical(unname(which(is.na(gh))), 1L)
  # regular input
  r <- tf_combine(
    tfd(rbind(NA, 1:3), arg = 1:3),
    tfd(rbind(NA, 4:6), arg = 4:6)
  )
  expect_length(r, 2)
  expect_identical(unname(which(is.na(r))), 1L)
})

test_that("component export of tf_mv with an all-NA component works (#317)", {
  empty <- as.tfd_irreg(suppressWarnings(tfd(
    matrix(NA_real_, 2, 2),
    arg = 0:1
  )))
  x <- tfd_mv(list(x = tfd(rbind(2:3, 4:5), arg = 0:1), y = empty))
  long <- as.data.frame(x, unnest = TRUE, grids = "component")
  expect_identical(nrow(long), 4L)
  expect_true(all(long$component == "x"))
  wide <- as.data.frame(x, unnest = TRUE, grids = "component", long = FALSE)
  expect_true(all(is.na(wide$y)))
})

test_that("evaluation tolerance scales with the domain (#317)", {
  s <- tfd(
    matrix(2),
    arg = 0.3,
    domain = 0:1,
    evaluator = tf_approx_fill_extend
  )
  expect_identical(tf_evaluate(s, arg = 0.1 + 0.2)[[1]], 2)
  f <- tfd(1:4, arg = 0:3, domain = c(-1, 4))
  expect_identical(tf_evaluate(f, arg = c(-1e-16, 3 + 4e-16))[[1]], c(1, 4))
  f <- tfd(1:11, arg = seq(0, 1, length.out = 11), evaluator = tf_approx_locf)
  expect_equal(tf_evaluate(f, arg = (0:10) / 10)[[1]], 1:11)
})

test_that("plot() of only NA functions: add = TRUE, xlim and y (#317)", {
  pdf(NULL)
  on.exit(dev.off())
  na3 <- suppressWarnings(tfd(matrix(NA_real_, 2, 3), arg = 1:3))
  plot(tfd(1:3), ylim = c(0, 5))
  usr <- par("usr")
  expect_no_warning(plot(na3, add = TRUE))
  expect_identical(par("usr"), usr)
  plot(na3, ylim = 0:1, xlim = NULL)
  expect_equal(mean(par("usr")[1:2]), 2)
  plot(na3, y = c(1.5, 2), ylim = 0:1)
  expect_equal(mean(par("usr")[1:2]), 1.75)
})
