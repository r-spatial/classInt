# Changelog

## Version 0.4-12

- \#51 update init.c etc. to forceSymbols = TRUE.

## Version 0.4-11

CRAN release: 2025-01-08

- \#49 explicitly forbid use of `"quantile"` style `probs=` argument;
  should really use `n=`, as `probs` is set internally to
  `seq(0, 1, 1/n)`. Similarly, forbid `centers=` argument in `"kmeans"`
  and `"bclust"` styles as it is set internally to `n`.

## Version 0.4-10

CRAN release: 2023-09-05

- [\#46](https://github.com/r-spatial/classInt/issues/46) limiting use
  of `nsamp=`.

- [\#44](https://github.com/r-spatial/classInt/issues/44) correcting
  logic in `largeN=` handling.

## Version 0.4-9

CRAN release: 2023-02-28

- \#41 issues. The maximum and minimum breaks are set to and to avoid
  errors induced in the earlier version where breaks could cease to be
  strictly ascending. The argument with value may be used to revert to
  the previous behaviour.

## Version 0.4-8

CRAN release: 2022-09-29

- \#18 and [\#38](https://github.com/r-spatial/classInt/issues/38):
  [`classIntervals()`](https://r-spatial.github.io/classInt/reference/classIntervals.md)
  has a new style `"box"`, where a box map is an augmented quartile map,
  with an additional lower and upper category. When there are lower
  outliers, then the starting point for the breaks is the minimum value,
  and the second break is the lower fence. When there are no lower
  outliers, then the starting point for the breaks will be the lower
  fence, and the second break is the minimum value (there will be no
  observations that fall in the interval between the lower fence and the
  minimum value) ([@angela-li](https://github.com/angela-li),
  [@dieghernan](https://github.com/dieghernan)).

## Version 0.4-7

CRAN release: 2022-06-10

- A new helper function
  [`classify_intervals()`](https://r-spatial.github.io/classInt/reference/classify_intervals.md)
  is introduced to return a vector of class intervals of same length as
  input ([@JosiahParry](https://github.com/JosiahParry))
- [`classIntervals()`](https://r-spatial.github.io/classInt/reference/classIntervals.md)
  has a new style `"maximum"` which returns maximum breaks
  classification based on the pysal library
  [mapclassify](https://pysal.org/mapclassify/index.html)
  ([@JosiahParry](https://github.com/JosiahParry))
- [`findCols()`](https://r-spatial.github.io/classInt/reference/findCols.md)
  now takes new argument `factor` which, when `TRUE` returns class
  membership as a factor with intervals as labels
  ([@JosiahParry](https://github.com/JosiahParry))

## Version 0.4-3

CRAN release: 2020-04-07

- clarify `dataPrecision=` argument in help page

- Add `"headtails"` vignette
  ([@dieghernan](https://github.com/dieghernan))

- Add `"headtails"` style ([@dieghernan](https://github.com/dieghernan))
