# Constructors for vectors of "raw" functional data

Various constructor methods for `tfd`-objects.  
`tfd` objects contain vectors of function evaluations at observed
`arg`-values, either all at the same `arg`-values (`tfd_reg`) or at
different `arg`-values (`tfd_irreg`). `NA`-functions are represented by
`NULL`-entries in that list.

`tfd.matrix` accepts a numeric matrix with one function per *row* (!).
If `arg` is not provided, it tries to guess `arg` from the column names
and falls back on `1:ncol(data)` if that fails.

`tfd.data.frame` uses the first 3 columns of `data` for `id` (function
ID), `arg` (argument value) and `value` (function value) by default.

`tfd.list` accepts a list of vectors of evaluations, of 2-column
matrices/data frames with `arg` in the first and evaluations in the
second column, or of matrices with functions in rows (see **Lists** in
the details).

`tfd.default` returns class prototype when argument to tfd() is `NULL`
or not a recognised class.

`as.tfd_irreg` converts regular `tfd` or `tfb` objects into irregular
ones. Mainly used internally for `tf_rebase` operations etc.

## Usage

``` r
tfd(data, ...)

# S3 method for class 'matrix'
tfd(data, arg = NULL, domain = NULL, evaluator = tf_approx_linear, ...)

# S3 method for class 'numeric'
tfd(data, arg = NULL, domain = NULL, evaluator = tf_approx_linear, ...)

# S3 method for class 'data.frame'
tfd(
  data,
  id = 1,
  arg = 2,
  value = 3,
  domain = NULL,
  evaluator = tf_approx_linear,
  ...
)

# S3 method for class 'list'
tfd(data, arg = NULL, domain = NULL, evaluator = tf_approx_linear, ...)

# S3 method for class 'tf'
tfd(data, arg = NULL, domain = NULL, evaluator = NULL, ...)

# Default S3 method
tfd(data, arg = NULL, domain = NULL, evaluator = tf_approx_linear, ...)

as.tfd(data, ...)

as.tfd_irreg(data, ...)
```

## Arguments

- data:

  a `matrix`, `data.frame` or `list` of suitable shape, or another
  `tf`-object. when this argument is `NULL` (i.e. when calling `tfd()`)
  this returns a prototype of class `tfd`.

- ...:

  not used in `tfd`, except for `tfd.tf` – specify `arg` and
  `interpolate = TRUE` to turn an irregular `tfd` into a regular one,
  see examples.

- arg:

  For the `list`- and `matrix`-methods: `numeric`, or list of
  `numeric`s. The evaluation grid. For the `data.frame`-method: the
  name/number of the column defining the evaluation grid. The `matrix`
  method will try to guess suitable `arg`-values from the column names
  of `data` if `arg` is not supplied. Other methods fall back on integer
  sequences (`1:<length of data>`) as the default if not provided.

- domain:

  range of the `arg`.

- evaluator:

  a function accepting arguments `x, arg, evaluations`. See details for
  `tfd()`.

- id:

  The name or number of the column defining which data belong to which
  function.

- value:

  The name or number of the column containing the function evaluations.

## Value

a `tfd`-object (or a `data.frame`/`matrix` for the conversion functions,
obviously).

## Details

`tfd`-objects are list-`vctrs` of numeric vectors containing function
evaluations.

**Missing values**: `NA` evaluations are not stored, they are dropped
together with their `arg` values. Functions without any observed value
become `NA` functions. For data frames, matrices, vectors and lists, the
result is regular (`tfd_reg`) if all non-`NA` functions are observed on
the same grid (`tfd.tf` with a list of `arg` vectors gives irregular
data). So an `arg` where *all* functions are `NA` drops out of the grid
and evaluating the functions there interpolates, as everywhere between
grid points. The default `domain` is the range of all supplied `arg`
values, including those of missing evaluations. When re-evaluating a
`tf` on new `arg` values (`tfd(x, arg = ...)`), functions that were `NA`
in `x` stay `NA` silently, new `NA` functions (without values on the new
`arg`) give a `tf_na_entries_created` warning, as for raw input.

**Input shapes** are canonicalized the same way by `tfd()`,
[`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
and [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md):
functions (and their names) are in the order of first appearance of
their `id` in long data (unused factor levels are ignored), names come
from `data` (row names, ids or list names, never from `arg`) and are
repaired with `vctrs::vec_as_names(repair = "unique")`, unnamed input
stays unnamed. Duplicated values in a shared `arg` grid and duplicated
(`id`, `arg`) pairs in long data are an error. Empty input gives a
length-0 prototype on the sorted, unique, finite `arg` values, if any
are supplied.

**Lists** are read the same way by `tfd()`,
[`tfb_spline()`](https://tidyfun.github.io/tf/reference/tfb_spline.md)
and [`tfb_fpc()`](https://tidyfun.github.io/tf/reference/tfb_fpc.md):
2-column matrices or data frames are (`arg`, value) pairs, one per
function. Vectors are evaluations on `arg` or, without `arg`, on index
positions (`tfd()`, with a warning) or, for the `tfb` constructors, on
the grid given by their names if all observed vectors have the same
names (numbers or names ending in numbers, like the column names of a
matrix), else on index positions. Without `arg`, observed vectors of
different lengths (or, for the `tfb` constructors, with different names)
are an error. Equally sized matrices with the same column names
(functions in rows) are stacked like
[`rbind()`](https://rdrr.io/r/base/cbind.html), on `arg` (a vector or a
list of one vector) or the grid given by their column names. `NULL`,
`NA` and all-`NA` entries are `NA` functions and don't change the grid
of the other functions.

**`evaluator`**: must be the (quoted or bare) name of a function with
signature `function(x, arg, evaluations)` that returns the functions'
(approximated/interpolated) values at locations `x` based on the
function `evaluations` available at locations `arg`.  
Available `evaluator`-functions:

- `tf_approx_linear` for linear interpolation without extrapolation
  (i.e.,
  [`zoo::na.approx()`](https://rdrr.io/pkg/zoo/man/na.approx.html) with
  `na.rm = FALSE`) – this is the default,

- `tf_approx_spline` for cubic spline interpolation, (i.e.,
  [`zoo::na.spline()`](https://rdrr.io/pkg/zoo/man/na.approx.html) with
  `na.rm = FALSE`),

- `tf_approx_fill_extend` for linear interpolation and constant
  extrapolation (i.e.,
  [`zoo::na.fill()`](https://rdrr.io/pkg/zoo/man/na.fill.html) with
  `fill = "extend"`)

- `tf_approx_locf` for "last observation carried forward" (i.e.,
  [`zoo::na.locf()`](https://rdrr.io/pkg/zoo/man/na.locf.html) with
  `na.rm = FALSE`)

- `tf_approx_nocb` for "next observation carried backward" (i.e.,
  [`zoo::na.locf()`](https://rdrr.io/pkg/zoo/man/na.locf.html) with
  `na.rm = FALSE, fromLast = TRUE`). See `tf:::zoo_wrapper` and
  `tf:::tf_approx_linear`, which is simply
  `zoo_wrapper(zoo::na.approx, na.rm = FALSE)`, for examples of
  implementations of this.

## Examples

``` r
# turn irregular to regular tfd by evaluating on a common grid:

f <- c(
  tf_rgp(1, arg = seq(0, 1, length.out = 11)),
  tf_rgp(1, arg = seq(0, 1, length.out = 21))
)
#> Warning: Combining incompatible <tfd_reg> with <tfd_reg> by casting to <tfd_irreg>.
tfd(f, arg = seq(0, 1, length.out = 21))
#> New names:
#> • `1` -> `1...1`
#> • `1` -> `1...2`
#> tfd[2]: [0,1] -> [-2.806302,2.428152] based on 21 evaluations each
#> interpolation by tf_approx_linear 
#> 1...1: ▁▁▁▁▂▂▃▄▅▆▇▇█████▇▇▇▆
#> 1...2: ▅▆▆▇▆▆▆▆▅▆▆▆▆▆▆▅▄▃▂▂▁

set.seed(1213)
f <- tf_rgp(3, arg = seq(0, 1, length.out = 51)) |> tf_sparsify(0.9)
# does not yield regular data because linear extrapolation yields NAs
#   outside observed range:
tfd(f, arg = seq(0, 1, length.out = 101))
#> Warning: ℹ 86 evaluations were `NA`
#> ✖ Returning irregular <tfd>.
#> irregular tfd[3]: [0,1] -> [-0.7846883,1.067128] based on 59 to 87 (mean: 72) evaluations each
#> interpolation by tf_approx_linear 
#> 1: (0.20, 0.50);(0.21, 0.48);(0.22, 0.46); ...
#> 2: (0.12,-0.34);(0.13,-0.30);(0.14,-0.26); ...
#> 3: (0.04,-0.43);(0.05,-0.43);(0.06,-0.42); ...
# this "works" (but may not yield sensible values..!!) for
#   e.g. constant extrapolation:
tfd(f, evaluator = tf_approx_fill_extend, arg = seq(0, 1, length.out = 101))
#> tfd[3]: [0,1] -> [-0.7846883,1.067128] based on 101 evaluations each
#> interpolation by tf_approx_fill_extend 
#> 1: ▆▆▆▆▆▆▆▅▅▄▄▄▃▃▂▂▂▁▁▁▁▁▁▁▁▁
#> 2: ▂▂▂▃▄▄▅▆▇███████████▇▇▆▅▄▃
#> 3: ▂▂▂▂▂▂▂▂▂▂▂▂▂▂▂▃▃▃▃▃▃▃▃▃▃▃
plot(f, col = 2)
tfd(f,
  arg = seq(0, 1, length.out = 151), evaluator = tf_approx_fill_extend
) |> lines()
```
