# tarp: flag and repair data errors in indicator panels

[![R-CMD-check](https://github.com/getnetbogale27/tarp/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/getnetbogale27/tarp/actions/workflows/R-CMD-check.yaml)

International indicator tables (one row for each country and year) contain mistakes: a slipped
decimal point, a value copied into the wrong column. They also contain real extreme values:
a war, a drought, an epidemic. **TARP**, the trend-aware robust procedure, tells the two apart.

* It **flags** unusual values and sorts them into data errors, values to check at the
  source, and real values to keep.
* It **proposes a repair** for each data error. Nothing changes until you accept it.
* It **explains** every flag in plain language.

![One series with a data error and its proposed repair](man/figures/README-series.png)

## Installation

The package is not on CRAN yet. Install it from GitHub:

```r
install.packages("remotes")
remotes::install_github("getnetbogale27/tarp", build_vignettes = TRUE)
```

It needs R 4.1 or later.

## Use

```r
library(tarp)

# a small simulated table with known errors; use your own data frame here
sim <- tarp_simulate(seed = 1, n_region = 2, n_errors = 8, n_shocks = 2)
mydata <- cbind(sim$df, sim$X)

x <- tarp(mydata)
x
#> TARP: 10 countries, 25 years (2000-2024), 20 indicators
#> Each country was compared with the countries of its region.
#>
#>       8 data errors, 8 with a proposed repair
#>      52 values to check at the source
#>     297 unusual values kept as real

summary(x)                                         # by indicator and by country
plot(x, "Country 05", "infant_mortality")          # the picture above
tarp_explain(x, "Country 05", "infant_mortality", 2013)$sentence

out <- tarp_clean(x)                               # accept the proposed repairs
out$cleaned                                        # the repaired table
out$log                                            # what was changed
```

Your table needs a country column, a year column with at least 8 different years, and one numeric
column for each indicator. A region column helps: a country is then compared with its region.
For African countries, TARP compares each with its geographic neighbours.

The tutorial goes through every step: `vignette("tarp")`.

## How it decides

1. Each series is compared with its own robust trend.
2. Each value is compared with the same year in neighbouring countries, or in the region.
3. Related indicators are looked at. If many moved in that country and year, a real
   event is more likely than an error.
4. The evidence gives a score, and the score a verdict: data error, check at the source, or keep.

A verdict is a judgement from the numbers alone. Where it matters, check the original source.

## Authors and citation

Getnet B. Begashaw (maintainer), Temesgen Zewotir and Solomon W. Harrar (method and supervision).
To cite the package, see `citation("tarp")`. There is also a [web application](https://getnet-begashaw.shinyapps.io/TARP/)
that needs no R. Questions and problems: [open an issue](https://github.com/getnetbogale27/tarp/issues).

## Licence

MIT
