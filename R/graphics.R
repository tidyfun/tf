#' Preprocess evaluation grid for plotting
#'
#' (internal function exported for re-use in upstream packages)
#' @param f a `tf`-object.
#' @param n_grid length of evaluation grid.
#' @returns a semi-regular grid rounded down to appropriate resolution.
#' @examples
#' f <- tfd(sin(seq(0, 2 * pi, length.out = 21)), arg = seq(0, 1, length.out = 21))
#' prep_plotting_arg(f, n_grid = 50)
#' @export
#' @family tidyfun developer tools
prep_plotting_arg <- function(f, n_grid) {
  arg <- tf_arg(f)
  if (!isTRUE(n_grid > 1)) {
    return(arg)
  }
  if (anyNA(tf_domain(f))) {
    # unknown domain (only NA functions): nothing to fill in
    return(arg)
  }
  resolution <- get_resolution(arg)
  arg <- unlist(arg, use.names = FALSE)
  seq(tf_domain(f)[1], tf_domain(f)[2], length.out = n_grid) |>
    round_resolution(resolution) |>
    setdiff(round_resolution(arg, resolution)) |>
    union(arg) |>
    sort()
}

# single evaluation grid for plotting: irregular (per-curve) grids are
# collapsed to their sorted union, as needed by as.matrix() below
plotting_grid <- function(x, n_grid) {
  arg <- prep_plotting_arg(x, n_grid)
  if (is_irreg(x)) sort_unique(arg, simplify = TRUE) else arg
}

#' `base` plots for `tf`s
#'
#' Some `base` functions for displaying functional data in
#' spaghetti- (i.e., line plots) and lasagna- (i.e., heat map) flavors.
#'
#' If no second argument `y` is given, evaluation points (`arg`) for the functions
#' are given by the union of the `tf`'s `arg` and an equidistant grid
#' over its domain with `n_grid` points. If you want to only see the original
#' data for `tfd`-objects without inter-/extrapolation, use `n_grid < 1` or
#' `n_grid = NA`.
#'
#' @param x a `tf` object.
#' @param y (optional) numeric vector of evaluation points to use as `arg`
#'   for plotting (passed as the function's input grid, not the y-axis
#'   values).
#' @param n_grid minimal size of equidistant grid used for plotting,
#'   defaults to `50`. See details.
#' @param points should the original evaluation points be marked by points?
#'   Defaults to `TRUE` for irregular `tfd` and `FALSE` for all others.
#' @param type `"spaghetti"`: line plots, `"lasagna"`: heat maps.
#' @param alpha alpha-value (see [grDevices::rgb()]) for noodle transparency.
#'   Defaults to 2/(no. of observations). Lower is more transparent.
#' @param ... additional arguments for [graphics::matplot()] ("spaghetti") or
#'   [image()] ("lasagna").
#' @returns the plotted `tf`-object, invisibly.
#' @importFrom graphics matplot image axis
#' @importFrom grDevices heat.colors rgb
#' @examples
#' f <- tfd(sin(seq(0, 2 * pi, length.out = 51)), arg = seq(0, 1, length.out = 51))
#' plot(f)
#' plot(c(f, 2 * f), type = "lasagna")
#' @rdname tfviz
#' @family tidyfun visualization
#' @export
#' @references `r format_bib("swihart2010lasagna")`
plot.tf <- function(
  x,
  y,
  n_grid = 50,
  points = is_irreg(x),
  type = c("spaghetti", "lasagna"),
  alpha = min(1, max(0.05, 2 / length(x))),
  ...
) {
  type <- match.arg(type)
  assert_logical(points)
  assert_number(n_grid, na.ok = TRUE)
  if (length(x) && all(is.na(x))) {
    # nothing to draw: an empty panel if its limits are known
    dots <- list(...)
    if (isTRUE(dots[["add"]])) {
      # nothing to add to an existing plot
      return(invisible(x))
    }
    xlim <- dots[["xlim"]] %||%
      (if (missing(y)) tf_domain(x) else range(y, finite = TRUE))
    if (type == "lasagna" || is.null(dots[["ylim"]]) || anyNA(xlim)) {
      cli::cli_abort(c(
        "Nothing to plot: all functions in {.arg x} are {.code NA}.",
        i = paste(
          "For an empty panel, use {.code type = \"spaghetti\"} and supply",
          "{.arg ylim} (and {.arg xlim} if the domain is unknown)."
        )
      ))
    }
    args <- modifyList(
      list(
        x = NA,
        type = "n",
        xlim = xlim,
        xlab = "",
        ylab = deparse1(substitute(x))
      ),
      dots
    )
    args$xlim <- xlim # (modifyList() drops an explicit xlim = NULL)
    do.call(graphics::plot.default, args)
    return(invisible(x))
  }
  arg <- if (missing(y)) plotting_grid(x, n_grid) else y
  m <- if (is_tfd(x)) {
    as.matrix(x, arg = arg, interpolate = TRUE)
  } else {
    as.matrix(x, arg = arg)
  }
  if (type == "spaghetti") {
    args <- modifyList(
      list(
        x = drop(attr(m, "arg")),
        y = t(m),
        type = "l",
        ylab = deparse1(substitute(x)),
        xlab = "",
        lty = 1,
        col = rgb(0, 0, 0, alpha)
      ),
      list(...)
    )
    do.call(matplot, args)
    if (points) {
      pointsargs <- modifyList(
        list(
          x = x,
          n_grid = NA,
          points = TRUE,
          interpolate = FALSE,
          pch = 19,
          col = rgb(0, 0, 0, alpha)
        ),
        list(...)
      )
      do.call(linespoints_tf, pointsargs)
    }
  }
  if (type == "lasagna") {
    args <- modifyList(
      list(
        x = drop(attr(m, "arg")),
        y = seq_len(nrow(m)),
        z = t(m),
        col = heat.colors(25),
        ylab = "id",
        xlab = "",
        yaxt = "n"
      ),
      list(...)
    )
    m <- m[rev(seq_len(nrow(m))), ] # so first obs is on top
    do.call(image, args)
    axis(2, at = seq_len(nrow(m)), labels = rev(names(x) %||% seq_len(nrow(m))))
  }
  invisible(x)
}

#' @importFrom graphics matlines
linespoints_tf <- function(
  x,
  arg,
  n_grid = 50,
  points = TRUE,
  alpha = min(1, max(0.05, 2 / length(x))),
  interpolate = TRUE,
  ...
) {
  assert_number(n_grid, na.ok = TRUE)
  if (!missing(arg)) {
    # (as in as.matrix() below: invalid `arg` is an error also without data)
    assert_arg_vector(arg, x, check_unique = FALSE)
  }
  if (!length(x) || all(is.na(x))) {
    # nothing to draw: a silent no-op (#323)
    return(invisible(NULL))
  }
  if (missing(arg)) {
    arg <- plotting_grid(x, n_grid)
  }
  m <- if (is_tfd(x)) {
    suppressWarnings(
      as.matrix(x, arg = arg, interpolate = interpolate)
    )
  } else {
    as.matrix(x, arg = arg)
  }
  args <- modifyList(
    list(
      x = drop(attr(m, "arg")),
      y = t(m),
      type = ifelse(points, "p", "l"),
      lty = 1,
      col = rgb(0, 0, 0, alpha),
      pch = 19
    ),
    list(...)
  )
  do.call(matlines, args)
}

#' @export
#' @rdname tfviz
#' @family tidyfun visualization
lines.tf <- function(
  x,
  arg,
  n_grid = 50,
  alpha = min(1, max(0.05, 2 / length(x))),
  ...
) {
  args <- c(
    modifyList(
      head(formals(lines.tf), -1),
      as.list(match.call())[-1]
    ),
    points = FALSE
  )
  # eval here so pipe finds it later
  args$x <- x
  do.call(linespoints_tf, args)
  invisible(x)
}

#' @export
#' @rdname tfviz
#' @family tidyfun visualization
#' @param arg evaluation grid (vector).
#' @param interpolate should functions be evaluated (i.e., inter-/extrapolated)
#'   for arg for which no original data is available? Only relevant for
#'   tfd, defaults to `FALSE`.
points.tf <- function(
  x,
  arg,
  n_grid = NA,
  alpha = min(1, max(0.05, 2 / length(x))),
  interpolate = FALSE,
  ...
) {
  args <- c(
    modifyList(
      head(formals(points.tf), -1),
      as.list(match.call())[-1]
    ),
    points = TRUE
  )
  # eval here so pipe finds it later
  args$x <- x
  do.call(linespoints_tf, args)
  invisible(x)
}
