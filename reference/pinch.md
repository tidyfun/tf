# Pinch force data

Measurements of pinch force during 20 replications, with 151
observations recorded every 2 milliseconds over 300 milliseconds. The
data captures the dynamics of finger pinch force applied during
controlled motor tasks.

## Usage

``` r
pinch
```

## Format

A `tfd` vector of length 20 containing the pinch-force curves.

## Details

Data is also included in the
[fda](https://CRAN.R-project.org/package=fda) package in another format.

## References

Ramsay JO, Hooker G, Graves S (2009). *Functional Data Analysis with R
and MATLAB*, series Use R!, 1 edition. Springer New York, New York. ISBN
978-0-387-98184-0.
[doi:10.1007/978-0-387-98185-7](https://doi.org/10.1007/978-0-387-98185-7)
.

Ramsay JO, Silverman BW (2005). *Functional Data Analysis*, series
Springer Series in Statistics, 2nd edition. Springer, New York. ISBN
978-0-387-40080-8. [doi:10.1007/b98888](https://doi.org/10.1007/b98888)
.

Ramsay JO, Silverman BW (2002). *Applied Functional Data Analysis*.
Springer. [doi:10.1007/b98886](https://doi.org/10.1007/b98886) .

## Examples

``` r
pinch
#> tfd[20]: [0,0.3] -> [1.165771,12.28027] based on 151 evaluations each
#> interpolation by tf_approx_linear 
#> [1]: ▁▁▁▂▃▆▇▇▆▅▄▃▂▂▁▁▁▁▁▁▁▁▁▁▁▁
#> [2]: ▁▁▁▁▁▁▁▁▁▃▅▆▆▆▅▃▂▂▂▁▁▁▁▁▁▁
#> [3]: ▁▁▁▁▃▅▇▇▇▆▄▃▂▂▁▁▁▁▁▁▁▁▁▁▁▁
#> [4]: ▁▁▁▁▁▁▁▁▁▂▄▇██▆▅▄▃▂▂▁▁▁▁▁▁
#> [5]: ▁▁▁▁▁▃▅▇▇▆▅▃▂▂▁▁▁▁▁▁▁▁▁▁▁▁
#> [6]: ▁▁▁▁▃▆██▇▅▄▃▂▂▁▁▁▁▁▁▁▁▁▁▁▁
#>     [....]   (14 not shown)
```
