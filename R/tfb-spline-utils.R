# `breaks`: only for antiderivatives (deriv = -1), see antiderivative_basis()
smooth_spec_wrapper <- function(spec, deriv = 0, eps = 1e-6, breaks = NULL) {
  assert_int(deriv, lower = -1, upper = 2)
  if (deriv > 0) assert_true(eps > 0)

  if (deriv == 0) {
    function(arg) {
      Predict.matrix(
        object = spec,
        data = data_frame0(arg = arg)
      )
    }
  } else if (deriv == 1) {
    function(arg) {
      X <- Predict.matrix(
        object = spec,
        data = data_frame0(arg = c(arg + eps, arg - eps))
      )
      (X[seq_along(arg), , drop = FALSE] - X[-seq_along(arg), , drop = FALSE]) /
        (2 * eps)
    }
  } else if (deriv == 2) {
    function(arg) {
      g <- length(arg)
      X <- Predict.matrix(
        object = spec,
        data = data_frame0(arg = c(arg + eps, arg, arg - eps))
      )
      i <- seq_len(g)
      (X[i, , drop = FALSE] -
        2 * X[g + i, , drop = FALSE] +
        X[2 * g + i, , drop = FALSE]) /
        eps^2
    }
  } else {
    antiderivative_basis(spec, breaks)
  }
}

# Integrals of the basis functions from min(breaks) to `arg`. The value at a
# point must not depend on the other points in `arg` (#328), so integrate over a
# fixed partition once and only add the integral from the closest break to the
# left of each point. 3-point Gauss-Legendre quadrature is exact for polynomials
# up to degree 5, i.e. for piecewise cubics with knots in `breaks`.
antiderivative_basis <- function(spec, breaks) {
  breaks <- sort_unique(breaks)
  nodes <- c(-1, 0, 1) * sqrt(3 / 5)
  weights <- c(5, 8, 5) / 9
  integrate_basis <- function(from, to) {
    half <- (to - from) / 2
    mid <- (to + from) / 2
    X <- Predict.matrix(
      object = spec,
      data = data_frame0(arg = c(outer(half, nodes) + mid))
    )
    index <- seq_along(from)
    n <- length(from)
    half *
      (weights[1] *
        X[index, , drop = FALSE] +
        weights[2] * X[n + index, , drop = FALSE] +
        weights[3] * X[2 * n + index, , drop = FALSE])
  }
  increments <- integrate_basis(head(breaks, -1), breaks[-1])
  at_breaks <- rbind(0, apply(increments, 2, cumsum))
  function(arg) {
    left <- findInterval(arg, breaks, all.inside = TRUE)
    unname(at_breaks[left, , drop = FALSE] + integrate_basis(breaks[left], arg))
  }
}

# Partition of the range of `arg` for antiderivative_basis(): contains the knots
# of the basis (as far as `spec` has them) and the data grid, which are the knots
# of thin plate splines, and is never coarse, for bases that aren't piecewise
# polynomials.
quadrature_breaks <- function(spec, arg, arg_data) {
  limits <- range(arg)
  knots <- unlist(spec[c("xp", "knots")], use.names = FALSE)
  if (!is.null(spec$Xu)) {
    # mgcv centers the knots of thin plate splines
    knots <- c(knots, spec$Xu + c(spec$shift))
  }
  breaks <- c(arg, arg_data, knots, seq(limits[1], limits[2], length.out = 101))
  breaks[breaks >= limits[1] & breaks <= limits[2]]
}

# utility functions for unpenalized spline representation: least squares & GLM:

#----------------- Unpenalized LS fits -----------------------------------------

fit_unpenalized <- function(
  data,
  spec_object,
  gam_args,
  arg_u,
  regular,
  ls_fit
) {
  if (ls_fit) {
    return(fit_unpenalized_ls(data, spec_object, arg_u, regular))
  }
  fit_ml(data, spec_object, gam_args, arg_u, penalized = FALSE)
}

fit_unpenalized_ls <- function(data, spec_object, arg_u, regular) {
  eval_list <- split(data$value, data$id)
  if (regular) {
    eval_matrix <- bind_list(eval_list, "cbind")
    qr_basis <- qr(spec_object$X)
    coef_list <- qr.coef(qr = qr_basis, y = eval_matrix)
    coef_list <- split(coef_list, col(coef_list))
    # TODO: set PVE to 1 if var = 0
    pve <- 1 -
      apply(
        qr.resid(
          qr = qr_basis,
          y = eval_matrix
        ),
        2,
        var
      ) /
        apply(eval_matrix, 2, var)
  } else {
    index_list <- split(attr(arg_u, "index"), data$id)
    coef_list <- map2(
      index_list,
      eval_list,
      \(x, y) qr.coef(qr = qr(spec_object$X[x, ]), y = y)
    )
    # TODO: set PVE to 1 where var = 0
    pve <- map2_dbl(
      index_list,
      eval_list,
      \(x, y) 1 - var(qr.resid(qr = qr(spec_object$X[x, ]), y = y)) / var(y)
      # -> -Inf if var(y)=0 and var(resid)<1e-<large no> ...
    )
  }
  names(coef_list) <- levels(data$id)
  list(coef = coef_list, pve = pve)
}

# fit of a single function: on failure, NULL coefficients (an NA function,
# see `failed_fits()`) and the error message
try_fit <- function(expr) {
  tryCatch(expr, error = function(e) {
    list(
      coef = NULL,
      pve = NA_real_,
      sp = NA_real_,
      error = conditionMessage(e)
    )
  })
}

# Spline fits that failed (errors in the fitter or non-finite coefficients)
# become NA functions, with one classed warning for all of them.
failed_fits <- function(fit) {
  failed <- map_lgl(fit$coef, \(co) is.null(co) || any(!is.finite(co)))
  if (!any(failed)) {
    return(fit)
  }
  fit$coef[failed] <- list(NULL)
  fit$pve[failed] <- NA_real_
  ids <- names(fit$coef)[failed]
  cli::cli_warn(
    c(
      "Spline fit failed for {sum(failed)} function{?s}: returning {.code NA} for {?it/them}.",
      i = "Affected entr{?y/ies}: {.val {ids}}.",
      i = "Check for too few evaluations or convergence problems."
    ),
    class = "tf_warning_fit_failed"
  )
  fit
}

#---Penalized LS fits          -------------------------------------------------

# utility functions for penalized spline representation:
# global fit, curve-specific LS, curve-specific GLM
fit_penalized <- function(
  data,
  spec_object,
  gam_args,
  arg_u,
  regular,
  global,
  ls_fit
) {
  if (global && gam_args$sp == -1) {
    # find a suitable global level of smoothing based on a pilot estimate
    # uses 10% of curves, at most 100, at least 5
    # uses median of the smoothing parameters on this pilot sample.
    pilot_id <- round(seq(
      from = 1,
      to = nlevels(data$id),
      length.out = max(
        1,
        min(max(5, 0.1 * nlevels(data$id)), 100)
      )
    )) |>
      unique()
    pilot_id <- levels(data$id)[pilot_id]
    arg_u_pilot <- arg_u
    attr(arg_u_pilot, "index") <-
      attr(arg_u_pilot, "index")[data$id %in% pilot_id]
    data_pilot <- data[data$id %in% pilot_id, ] |> droplevels()
    if (!ls_fit) {
      pilot_sp <-
        fit_ml(
          data_pilot,
          spec_object,
          gam_args,
          arg_u_pilot,
          penalized = TRUE
        )$sp
    } else {
      pilot_sp <-
        fit_penalized_ls(
          data_pilot,
          spec_object,
          arg_u_pilot,
          gam_args,
          regular
        )$sp
    }
    pilot_sp <- pilot_sp[is.finite(pilot_sp)]
    if (!length(pilot_sp)) {
      # (no smoothing parameter to use for the final fit and store in the
      # basis)
      cli::cli_abort(
        c(
          "Can't estimate a global smoothing parameter: all pilot fits failed.",
          i = "Use {.code global = FALSE} or supply {.arg sp}."
        ),
        class = "tf_error_fit_failed"
      )
    }
    gam_args$sp <- exp(mean(log(pilot_sp))) # median?
  }
  if (!ls_fit) {
    return(
      fit_ml(
        data,
        spec_object,
        gam_args,
        arg_u,
        penalized = TRUE,
        sp = gam_args$sp
      )
    )
  }
  fit_penalized_ls(data, spec_object, arg_u, gam_args, regular)
}

fit_penalized_ls <- function(data, spec_object, arg_u, gam_args, regular) {
  eval_list <- split(data$value, data$id)
  index_list <- split(attr(arg_u, "index"), data$id)
  gam_args <- gam_args[names(gam_args) %in% formalArgs(magic)]
  ret <- map2(
    index_list,
    eval_list,
    function(x, y) {
      try_fit(magic_smooth_coef(y, x, spec_object, gam_args))
    }
  )
  sp <- map_dbl(ret, "sp")
  pve <- map_dbl(ret, "pve")
  coef_list <- map(ret, "coef")
  names(coef_list) <- levels(data$id)
  list(coef = coef_list, pve = pve, sp = sp)
}

magic_smooth_coef <- function(evaluations, index, spec_object, gam_args) {
  fixed_sp <- gam_args$sp != -1
  magic_args <- c(
    list(
      y = evaluations,
      X = spec_object$X[index, ],
      S = if (fixed_sp) list() else spec_object$S,
      H = if (fixed_sp) gam_args$sp * spec_object$S[[1]] else NULL
    ),
    list_flatten(list(off = 1, gam_args))
  )
  m <- do.call(magic, magic_args)
  # TODO: set PVE to 1 where var = 0
  list(coef = m$b, pve = 1 - m$scale / var(evaluations), sp = m$sp)
}

#------ General Likelihood Fits ------------------------------------------------

# fit gam for one curve, with estimated (default, sp=-1) or fixed penalization
#  or unpenalized
fit_ml <- function(data, spec_object, gam_args, arg_u, penalized, sp = -1) {
  eval_list <- split(data$value, data$id)
  index_list <- split(attr(arg_u, "index"), data$id)
  arg_u$X <- spec_object$X
  gam_args$sp <- NULL # weirdness ensues otherwise, restored below
  if (penalized) {
    gam_args$paraPen <- quote(list(X = spec_object$S))
  }
  gam_prep <- do.call(
    gam,
    c(list(formula = x ~ 0 + X, data = arg_u), fit = FALSE, gam_args)
  )
  gam_prep$sig2 <- -1 # GCV switch --
  # needs to be set explicitly so magic does not get NA
  # as 11th argument when called from gam.fit
  if (!penalized) {
    fixed_sp <- TRUE
    gam_prep$sp <- NULL # gam expects this to be nameable otherwise
    sp <- NULL
  } else {
    fixed_sp <- sp != -1
    if (fixed_sp) {
      gam_prep$S <- list()
      gam_prep$H <- sp * spec_object$S[[1]]
    }
    gam_prep$sp <- sp
    gam_prep$pP$sp[1] <- sp
  }
  ret <- map2(
    index_list,
    eval_list,
    function(x, y) {
      try_fit(fit_ml_once(x, y, gam_prep = gam_prep, sp = sp))
    }
  )
  names(ret) <- levels(data$id)
  coef <- map(ret, "coef")
  sp_out <- NULL
  if (penalized) {
    if (fixed_sp) {
      sp_out <- rep(as.numeric(sp)[1], length(ret))
    } else {
      sp_out <- map_dbl(ret, "sp")
    }
  }
  list(
    coef = coef,
    pve = map_dbl(ret, "pve"),
    sp = sp_out
  )
}

fit_ml_once <- function(index, evaluations, gam_prep, sp) {
  G_tmp <- gam_prep
  G_tmp$X <- G_tmp$X[index, ]
  G_tmp$y <- evaluations
  G_tmp$n <- length(evaluations)
  G_tmp$w <- rep(1, G_tmp$n)
  mf <- data_frame0(x = G_tmp$y)
  mf$X <- G_tmp$X
  attributes(mf) <- attributes(G_tmp$mf)
  G_tmp$mf <- mf
  G_tmp$offset <- rep(0, G_tmp$n)
  m <- gam(G = G_tmp, family = G_tmp$family)
  list(
    coef = unname(m$coefficients),
    pve = (m$null.deviance - m$deviance) / m$null.deviance,
    # FIXME: null deviance not always defined..? (Gamma(link = inverse))
    # TODO: set PVE to 1 if undef or m$null.deviance is weird
    sp = m$sp
  )
}
