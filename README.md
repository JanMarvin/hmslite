
<!-- README.md is generated from README.Rmd. Please edit that file -->

# hmslite <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/JanMarvin/hmslite/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JanMarvin/hmslite/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/JanMarvin/hmslite/graph/badge.svg)](https://app.codecov.io/gh/JanMarvin/hmslite)
[![hmslite status
badge](https://janmarvin.r-universe.dev/hmslite/badges/version)](https://janmarvin.r-universe.dev/hmslite)
[![hms-compat](https://github.com/JanMarvin/hmslite/actions/workflows/hms-compat.yaml/badge.svg)](https://github.com/JanMarvin/hmslite/actions/workflows/hms-compat.yaml)
<!-- badges: end -->

hmslite is a slim drop-in replacement for
[hms](https://hms.tidyverse.org/). It provides the same time-of-day
class, built on `difftime`, using only what ships with R: nothing to
install besides the package itself.

## Goal

hms is a convenient class for time-of-day values, but it pulls in cli,
lifecycle, pkgconfig, rlang and vctrs. hmslite keeps the interface and
drops the dependencies, so packages and scripts that only need `hms()`,
`as_hms()` or `parse_hms()` do not have to carry them.

## Installation

``` r
# install.packages("pak")
pak::pak("JanMarvin/hmslite")
```

## Usage

``` r
library(hmslite)

hms(56, 34, 12)
#> 12:34:56
as_hms(3661)
#> 01:01:01
parse_hms("12:34:56.5")
#> 12:34:56.5
as_hms(as.POSIXct("2026-12-14 13:26:00", tz = "UTC"))
#> 13:26:00
round_hms(hms(3671.4), digits = -1)
#> 01:01:10
data.frame(hours = 1:3, hms = hms(hours = 1:3))
#>   hours      hms
#> 1     1 01:00:00
#> 2     2 02:00:00
#> 3     3 03:00:00
```

## Compatibility with hms

- Objects have class `c("hms", "difftime")` with units `"secs"`, exactly
  as in hms, so they can be exchanged freely between the two packages.
- Supported: `hms()`, `new_hms()`, `is_hms()`, `as_hms()`,
  `parse_hms()`, `parse_hm()`, `round_hms()`, `trunc_hms()`,
  `floor_hms()`, `ceiling_hms()`, plus the deprecated `as.hms()` and
  `is.hms()`, and the usual methods (`format()`, `print()`, `c()`,
  `seq()`, `unique()`, `[[`, `[<-`, `as.POSIXct()`, `as.POSIXlt()`).
- `hms` is registered as an S4 class extending `difftime`, so it can be
  used in slots and signatures.
- Methods for vctrs and pillar are registered only if these packages are
  loaded, so hms columns work with dplyr and tibble without hmslite
  depending on them.
- If hms is loaded, hmslite registers none of its methods and hms
  handles the objects. If hms is loaded after hmslite, hms takes over,
  and R prints a note about overwritten S3 methods. If hms is unloaded
  again, hmslite takes over. Unloading hmslite removes only the methods
  it registered.

## Differences

- Errors are plain base R errors, not rlang conditions. Messages match
  hms, apart from a few for malformed input.
- `round_hms()` and its relatives reject factors, and `c()` on a matrix
  of times keeps all values.

Output and errors are compared against hms with a generative
differential fuzzer (`tools/fuzz.R`, `tools/fuzz-compare.R`).

## Optional patches

`inst/patches` contains patches for behavior hms does not have (yet):
`seq()` without `to`, and arithmetic that keeps the class.

## Development

CI runs R CMD check on Linux, macOS and Windows (R devel, release and
oldrel), test coverage on Codecov, lintr, the fuzzer, random load orders
(`tools/load-order.R`), the optional patches, and the test suite of hms
itself against hmslite, alone and in both load orders with hms
(`tools/hms-compat.R`).

## Acknowledgments

hmslite follows the interface of the hms package by Kirill Müller and
the hms authors, released under the MIT license. See `inst/COPYRIGHTS`.
