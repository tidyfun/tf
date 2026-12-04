# NA functions keep their positions in all basis representations (#321):
# the non-NA entries of a fit with NA functions must equal a reference fit on
# the data without them (evaluations and coefficients / scores).

na_arg <- seq(0, 1, length.out = 21)
na_mat <- function(n = 6) {
  t(vapply(
    seq_len(n),
    \(i) sin(2 * pi * na_arg + i) + i * na_arg + 0.1 * cos(7 * i * na_arg),
    numeric(21)
  ))
}
na_long <- function(m, ids = seq_len(nrow(m))) {
  data.frame(
    id = rep(ids, each = ncol(m)),
    arg = rep(na_arg, nrow(m)),
    value = as.vector(t(m))
  )
}
na_input <- function(type, m) {
  switch(
    type,
    matrix = m,
    data.frame = na_long(m),
    list = lapply(seq_len(nrow(m)), \(i) m[i, ]),
    tfd_reg = suppressWarnings(tfd(m, arg = na_arg)),
    tfd_irreg = as.tfd_irreg(suppressWarnings(tfd(m, arg = na_arg)))
  )
}
na_input_types <- c("matrix", "data.frame", "list", "tfd_reg", "tfd_irreg")
na_fit <- function(fitter, type, m) {
  data <- na_input(type, m)
  if (type %in% c("matrix", "list")) {
    fitter(data, arg = na_arg)
  } else {
    fitter(data)
  }
}
na_evals <- function(x) {
  unname(do.call(rbind, tf_evaluate(x, arg = na_arg)))
}
fpc_level_mean <- function(data, arg) {
  mat <- as.matrix(tfd(data))
  list(
    mu = rep(0, length(arg)),
    efunctions = matrix(1, length(arg), 1),
    scores = matrix(rowMeans(mat), ncol = 1),
    npc = 1,
    evalues = 1
  )
}
na_fitters <- list(
  spline_penalized = \(data, ...) tfb_spline(data, ..., k = 8, verbose = FALSE),
  spline_unpenalized = \(data, ...) {
    tfb_spline(data, ..., k = 8, penalized = FALSE, verbose = FALSE)
  },
  spline_global = \(data, ...) {
    tfb_spline(data, ..., k = 8, global = TRUE, verbose = FALSE)
  },
  spline_poisson = \(data, ...) {
    tfb_spline(data, ..., k = 8, family = poisson(), verbose = FALSE)
  },
  fpc_default = \(data, ...) tfb_fpc(data, ...),
  fpc_custom = \(data, ...) tfb_fpc(data, ..., method = fpc_level_mean)
)

test_that("NA functions keep their position in tfb_spline() and tfb_fpc()", {
  positions <- list(1, 3, 6, c(1, 3, 6), c(2, 5))
  for (fitter_name in names(na_fitters)) {
    fitter <- na_fitters[[fitter_name]]
    m <- na_mat(6)
    if (fitter_name == "spline_poisson") m <- round(10 * abs(m))
    for (type in na_input_types) {
      for (pos in positions) {
        info <- paste(fitter_name, type, "NA at", toString(pos))
        m_na <- m
        m_na[pos, ] <- NA
        kept <- setdiff(seq_len(6), pos)
        fit <- suppressWarnings(suppressMessages(na_fit(fitter, type, m_na)))
        ref <- suppressWarnings(suppressMessages(
          na_fit(fitter, type, m[kept, , drop = FALSE])
        ))
        expect_length(fit, 6)
        expect_identical(
          unname(which(is.na(fit))),
          as.integer(pos),
          info = info
        )
        expect_null(unclass(fit)[[pos[1]]], info = info)
        expect_equal(
          na_evals(fit)[kept, ],
          na_evals(ref),
          tolerance = 1e-6,
          info = info
        )
        expect_equal(
          unname(unclass(fit)[kept]),
          unname(unclass(ref)[seq_along(ref)]),
          tolerance = 1e-6,
          info = info
        )
        expect_true(all(is.na(na_evals(fit)[pos, ])), info = info)
        if (type == "data.frame") {
          expect_identical(names(fit), as.character(1:6), info = info)
        } else {
          expect_null(names(fit), info = info)
        }
      }
    }
  }
})

test_that("NA functions: warnings for raw input only (D2)", {
  m <- na_mat(4)
  m[2, ] <- NA
  for (family in c("tfb_spline", "tfb_fpc")) {
    fitter <- if (family == "tfb_spline") na_fitters$spline_penalized else
      tfb_fpc
    expect_warning(
      fitter(m, arg = na_arg),
      class = "tf_na_entries_created"
    )
    x <- suppressWarnings(tfd(m, arg = na_arg))
    expect_no_warning(fitter(x))
    expect_identical(unname(which(is.na(fitter(x)))), 2L)
  }
})

test_that("all-NA input (D4)", {
  m <- na_mat(3) * NA
  # tfb_spline: NA functions in a basis set up from the grid
  for (type in na_input_types) {
    info <- type
    if (type == "tfd_irreg") {
      # (an all-NA tfd_irreg has no grid left to set up a basis)
      expect_error(
        suppressWarnings(na_fit(na_fitters$spline_penalized, type, m)),
        class = "tf_error_no_observed_values"
      )
      next
    }
    x <- suppressWarnings(na_fit(na_fitters$spline_penalized, type, m))
    expect_s3_class(x, "tfb_spline")
    expect_length(x, 3)
    expect_true(all(is.na(x)), info = info)
    expect_identical(tf_domain(x), c(0, 1), info = info)
  }
  # ... and an informative error if no basis can be set up
  expect_error(
    suppressWarnings(tfb_spline(list(NULL), verbose = FALSE)),
    class = "tf_error_no_observed_values"
  )
  # tfb_fpc: needs at least 2 non-NA functions
  expect_error(
    suppressWarnings(tfb_fpc(m, arg = na_arg)),
    class = "tf_error_no_observed_values"
  )
  m1 <- na_mat(3)
  m1[2:3, ] <- NA
  expect_error(
    suppressWarnings(tfb_fpc(m1, arg = na_arg)),
    class = "tf_error_fpc_too_few"
  )
  # summaries of all-NA tfb are NA, not errors
  xs <- tfb_spline(na_mat(4), arg = na_arg, k = 8, verbose = FALSE)
  xs[1:4] <- NA
  mx <- mean(xs)
  expect_s3_class(mx, "tfb_spline")
  expect_true(is.na(mx))
})

test_that("failed spline fits become NA functions with a classed warning (D7)", {
  m <- na_mat(4)
  m[3, 5] <- 1000
  # a genuine failure of the fit of function 3 only
  magic <- magic_smooth_coef
  local_mocked_bindings(
    magic_smooth_coef = function(evaluations, ...) {
      if (any(evaluations > 999)) stop("mocked failure")
      magic(evaluations, ...)
    }
  )
  expect_warning(
    x <- tfb_spline(m, arg = na_arg, k = 8, verbose = FALSE),
    class = "tf_warning_fit_failed"
  )
  expect_identical(unname(which(is.na(x))), 3L)
  expect_null(unclass(x)[[3]])
  expect_silent(
    suppressWarnings(tfb_spline(m, arg = na_arg, k = 8, verbose = FALSE))
  )
})

test_that("tf_rebase keeps NA positions for both bases", {
  m <- na_mat(6)
  x <- tfd(m, arg = na_arg)
  sp <- tfb_spline(x, k = 8, verbose = FALSE)
  fp <- tfb_fpc(x)
  for (pos in list(1, 3, 6, c(1, 3, 6))) {
    x_na <- x
    x_na[pos] <- NA
    kept <- setdiff(seq_len(6), pos)
    for (input in list(x_na, as.tfd_irreg(x_na))) {
      for (basis in list(sp, fp)) {
        info <- paste(class(basis)[1], class(input)[1], toString(pos))
        rb <- tf_rebase(input, basis)
        ref <- tf_rebase(input[kept], basis)
        expect_length(rb, 6)
        expect_identical(unname(which(is.na(rb))), as.integer(pos), info = info)
        expect_equal(
          unname(unclass(rb)[kept]),
          unname(unclass(ref)[seq_along(ref)]),
          tolerance = 1e-8,
          info = info
        )
        expect_true(same_basis(rb, basis) || is_tfb_fpc(basis), info = info)
      }
    }
    # tfb input
    sp_na <- sp
    sp_na[pos] <- NA
    rb <- tf_rebase(sp_na, fp)
    expect_identical(unname(which(is.na(rb))), as.integer(pos))
  }
  # all-NA: NA functions with the target basis, no fit
  all_na <- x[1:2]
  all_na[1:2] <- NA
  for (basis in list(sp, fp)) {
    rb <- expect_silent(tf_rebase(all_na, basis))
    expect_s3_class(rb, class(basis)[1])
    expect_length(rb, 2)
    expect_true(all(is.na(rb)))
    expect_identical(attr(rb, "basis_matrix"), attr(basis, "basis_matrix"))
  }
})

test_that("vctrs paths keep NA functions of tfb", {
  m <- na_mat(4)
  x <- tfd(m, arg = na_arg)
  x_na <- x
  x_na[2] <- NA
  for (fitter in list(na_fitters$spline_penalized, tfb_fpc)) {
    b <- fitter(x)
    # vec_cast(<tfd>, <tfb>) is lossy: allow it
    cast <- vctrs::allow_lossy_cast(vctrs::vec_cast(x_na, b))
    expect_length(cast, 4)
    expect_identical(unname(which(is.na(cast))), 2L)
    b_na <- b
    b_na[3] <- NA
    expect_null(unclass(b_na)[[3]])
    expect_identical(unname(which(is.na(vctrs::vec_c(b_na, b)))), 3L)
    expect_identical(unname(which(is.na(c(b, b_na)))), 7L)
    expect_identical(unname(which(is.na(b_na[2:4]))), 2L)
    expect_identical(unname(which(is.na(b_na * 2))), 3L)
  }
})

test_that("tf_mv: component-specific NA masks for tfb_mv, joint mask for tfb_mfpc (D8)", {
  m <- na_mat(6)
  a <- array(
    c(m, m^2),
    c(6, 21, 2),
    dimnames = list(NULL, NULL, c("x", "y"))
  )
  a[2, , 1] <- NA
  a[4, , 2] <- NA
  mv <- suppressWarnings(tfd_mv(a, arg = na_arg))
  # tfb_mv: each component keeps its own NA functions
  for (basis in c("spline", "fpc")) {
    b <- if (basis == "spline") {
      tfb_mv(mv, k = 8, verbose = FALSE)
    } else {
      tfb_mv(mv, basis = "fpc")
    }
    expect_length(b, 6)
    expect_identical(
      lapply(tf_components(b), \(comp) unname(which(is.na(comp)))),
      list(x = 2L, y = 4L)
    )
    expect_identical(unname(which(is.na(b))), c(2L, 4L))
  }
  # tfb_mfpc: fit on the curves complete in all components; NA in all
  # components of the result
  mf <- tfb_mfpc(mv)
  ref <- tfb_mfpc(mv[-c(2, 4)])
  expect_true(is_tfb_mfpc(mf))
  expect_length(mf, 6)
  expect_identical(
    lapply(tf_components(mf), \(comp) unname(which(is.na(comp)))),
    list(x = c(2L, 4L), y = c(2L, 4L))
  )
  expect_equal(
    unname(tf_mfpc_scores(mf)[-c(2, 4), ]),
    unname(tf_mfpc_scores(ref)),
    tolerance = 1e-8
  )
  expect_true(all(is.na(tf_mfpc_scores(mf)[c(2, 4), ])))
  # demotion keeps the NA functions
  m2 <- suppressWarnings(mf * 2)
  expect_false(is_tfb_mfpc(m2))
  expect_identical(unname(which(is.na(m2))), c(2L, 4L))
  m3 <- mf
  suppressWarnings(m3$x <- mf$x)
  expect_identical(unname(which(is.na(m3))), c(2L, 4L))
  m4 <- suppressWarnings(c(mf, mf))
  expect_identical(unname(which(is.na(m4))), c(2L, 4L, 8L, 10L))
  # re-scoring: NA curves stay NA, also for an all-NA batch
  rb <- tf_rebase(mv, mf)
  expect_identical(unname(which(is.na(rb))), c(2L, 4L))
  all_na <- suppressWarnings(tfd_mv(a[1:2, , ] * NA, arg = na_arg))
  rb <- tf_rebase(all_na, mf)
  expect_true(is_tfb_mfpc(rb))
  expect_true(all(is.na(rb)))
  # fewer than 2 complete curves
  a[3:6, , 1] <- NA
  expect_error(
    tfb_mfpc(suppressWarnings(tfd_mv(a, arg = na_arg))),
    class = "tf_error_fpc_too_few"
  )
})
