# Summarize each `tf` in a vector (function-wise)

These functions extract (user-specified) **function-wise** summary
statistics from every entry in a `tf`-vector. To summarize a vector of
functions at each argument value, see
[`?tfsummaries`](https://tidyfun.github.io/tf/reference/tfsummaries.md).
Note that most of these will tend to yield lots of `NA`s for irregular
`tfd` unless you set a
[`tf_evaluator()`](https://tidyfun.github.io/tf/reference/tfmethods.md)-function
that does inter- and extrapolation for them beforehand.

## Usage

``` r
tf_fwise(x, .f, arg = tf_arg(x), ...)

tf_fmax(x, arg = tf_arg(x), na.rm = FALSE)

# S3 method for class 'tf_mv'
tf_fmax(x, arg = tf_arg(x), na.rm = FALSE)

tf_fmin(x, arg = tf_arg(x), na.rm = FALSE)

# S3 method for class 'tf_mv'
tf_fmin(x, arg = tf_arg(x), na.rm = FALSE)

tf_fmedian(x, arg = tf_arg(x), na.rm = FALSE)

# S3 method for class 'tf_mv'
tf_fmedian(x, arg = tf_arg(x), na.rm = FALSE)

tf_frange(x, arg = tf_arg(x), na.rm = FALSE, finite = FALSE)

tf_fmean(x, arg = tf_arg(x))

# S3 method for class 'tf_mv'
tf_fmean(x, arg = tf_arg(x))

tf_fvar(x, arg = tf_arg(x))

# S3 method for class 'tf_mv'
tf_fvar(x, arg = tf_arg(x))

tf_fsd(x, arg = tf_arg(x))

# S3 method for class 'tf_mv'
tf_fsd(x, arg = tf_arg(x))

tf_crosscov(x, y, arg = tf_arg(x))

tf_crosscor(x, y, arg = tf_arg(x))

# S3 method for class 'tf_mv'
tf_crosscov(x, y = x, arg = tf_arg(x))

# S3 method for class 'tf_mv'
tf_crosscor(x, y = x, arg = tf_arg(x))
```

## Arguments

- x:

  a `tf` object.

- .f:

  a function or formula that is applied to each entry of `x`, see
  [`purrr::as_mapper()`](https://purrr.tidyverse.org/reference/as_mapper.html)
  and details.

- arg:

  defaults to standard argument values of `x`: a numeric vector used for
  all functions, or a list with one vector per function of `x`. For
  vector-valued `x` (`tf_mv`), by default each component uses its own
  argument values; a list named by the component names of `x` gives
  separate `arg` for each component. A list whose names are the
  component names is always read as per-component, so use an unnamed
  list for per-function `arg`s if the names of the functions are the
  component names.

- ...:

  additional arguments for
  [`purrr::as_mapper()`](https://purrr.tidyverse.org/reference/as_mapper.html).

- na.rm:

  a logical (`TRUE` or `FALSE`) indicating whether missing values should
  be removed.

- finite:

  logical, indicating if all non-finite elements should be omitted.

- y:

  a `tf` object. Defaults to `x` for vector-valued `x` (`tf_mv`).

## Value

a list (or vector) of the same length as `x` with the respective
summaries. For vector-valued functions (`tf_mv`), a matrix with one row
per function and one column per component. `tf_crosscov` and
`tf_crosscor` for `tf_mv` return an array with one matrix of
cross-covariances/-correlations between components for each function:
its dimensions are (functions, components of `x`, components of `y`).

## Details

`tf_fwise` turns `x` into a list of data.frames with columns `arg` and
`values` internally, so the function/formula in `.f` gets a data.frame
`.x` with these columns, see examples below or source code for
`tf_fmin()`, `tf_fmax()`, etc.

## Functions

- `tf_fwise()`: User-specified function-wise summary statistics

- `tf_fmax()`: maximal value of each function

- `tf_fmax(tf_mv)`: component-wise maxima of each vector-valued function

- `tf_fmin()`: minimal value of each function

- `tf_fmin(tf_mv)`: component-wise minima of each vector-valued function

- `tf_fmedian()`: median value of each function

- `tf_fmedian(tf_mv)`: component-wise medians of each vector-valued
  function

- `tf_frange()`: range of values of each function

- `tf_fmean()`: mean of each function: \\\tfrac{1}{\|T\|}\int_T x_i(t)
  dt\\

- `tf_fmean(tf_mv)`: component-wise means of each vector-valued function

- `tf_fvar()`: variance of each function: \\\tfrac{1}{\|T\|}\int_T
  (x_i(t) - \bar x_i)^2 dt\\, where \\\bar x_i = \tfrac{1}{\|T\|}\int_T
  x_i(t) dt\\ is the mean of function \\i\\

- `tf_fvar(tf_mv)`: component-wise variances of each vector-valued
  function

- `tf_fsd()`: standard deviation of each function:
  \\\sqrt{\tfrac{1}{\|T\|}\int_T (x_i(t) - \bar x_i)^2 dt}\\

- `tf_fsd(tf_mv)`: component-wise standard deviations of each
  vector-valued function

- `tf_crosscov()`: cross-covariances between two functional vectors:
  \\\tfrac{1}{\|T\|}\int_T (x_i(t) - \bar x_i) (y_i(t)-\bar y_i) dt\\.
  These are computed *within* each pair of functions \\x_i, y_i\\, on
  the `arg` of `x`, not across the functions in `x` and `y`. An `x` or
  `y` of length 1 is recycled. For vector-valued functions (`tf_mv`),
  `tf_crosscov(x)` returns the cross-covariances between all pairs of
  components of each function, and `tf_crosscov(x, y)` those between the
  components of `x` and the components of `y`, see Value. Either of `x`
  and `y` can also be a univariate `tf`, which counts as a single
  component. Each pair of components is evaluated on the `arg` of the
  component of `x`, so entries `[, j, k]` and `[, k, j]` can differ if
  the two components have different `arg`s.

- `tf_crosscor()`: cross-correlation between two functional vectors:
  `tf_crosscov(x, y) / (tf_fsd(x) * tf_fsd(y))` for univariate `x` and
  `y`, with all three terms computed on the `arg` of `x`. Same interface
  as `tf_crosscov()`; not meaningful for (numerically) constant
  functions.

## See also

Other tidyfun summary functions:
[`fivenum()`](https://tidyfun.github.io/tf/reference/fivenum.md),
[`median.tf_mv()`](https://tidyfun.github.io/tf/reference/median.tf_mv.md),
[`tfsummaries`](https://tidyfun.github.io/tf/reference/tfsummaries.md)

## Examples

``` r
x <- tf_rgp(3)
layout(t(1:3))
plot(x, col = 1:3)
#  each function's values to [0,1]:
x_clamp <- (x - tf_fmin(x)) / (tf_fmax(x) - tf_fmin(x))
plot(x_clamp, col = 1:3)
# standardize each function to have mean / integral 0 and sd 1:
x_std <- (x - tf_fmean(x)) / tf_fsd(x)
tf_fvar(x_std) == c(1, 1, 1)
#> [1] FALSE FALSE FALSE
plot(x_std, col = 1:3)

# Custom functions:
# 80%tiles of each function's values:
tf_fwise(x, \(.x) quantile(.x$value, 0.8)) |> unlist()
#>       1.80%       2.80%       3.80% 
#>  0.54956138 -0.06731273  1.15582713 
# minimal value of each function for t > 0.5
tf_fwise(x, \(.x) min(.x$value[.x$arg > 0.5])) |> unlist()
#>           1           2           3 
#> -0.04494065 -2.82525685 -0.17442921 

tf_crosscor(x, -x)
#> [1] -1 -1 -1
tf_crosscov(x, x) == tf_fvar(x)
#> [1] TRUE TRUE TRUE
# vector-valued functions: (co)variances between components, per function
xy <- tfd_mv(list(x = x, y = x^2))
tf_crosscov(xy)[1, , ]
#>            x          y
#> x  0.5970898 -0.4878208
#> y -0.4878208  0.6292328
tf_crosscor(xy)[1, , ]
#>            x          y
#> x  1.0000000 -0.7958565
#> y -0.7958565  1.0000000
tf_crosscor(xy, exp(x))[, , 1]
#>           x          y
#> 1 0.9572431 -0.5904598
#> 2 0.8957888 -0.6191542
#> 3 0.9622835  0.9953835
```
