# vrule

[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Build
Status](https://github.com/fdiwg/vrule/actions/workflows/r-cmd-check.yml/badge.svg?branch=main)](https://github.com/fdiwg/vrule/actions/workflows/r-cmd-check.yml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/vrule)](https://cran.r-project.org/package=vrule)
[![Github_Status_Badge](https://img.shields.io/badge/Github-0.1.20261119-blue.svg)](https://github.com/fdiwg/vrule)

`vrule` is an R package for validating tabular data against business
validation rules. It can check a data frame’s structure and values, and
returns a report for any validation issues. A list of business
validation rules is embedded in the package and is expected to be
extended.

## Installation

Install the development version from GitHub:

``` r

install.packages("remotes")
remotes::install_github("fdiwg/vrule")
```

## Quick start

To use `vrule`, you should start by defining a *format specification*
with the `format_spec` class. The `vrule` package is developed with an
object-oriented approach using
[R6](https://cran.r-project.org/package=R6) R package. To create the
*format specification* object, the `$new(...)` method should be used.

The code below shows the overall business logic how a tabular data set
can be validated against a series of business validation rules, by
defining a list of column specifications that describe the structure of
the tabular data set you want to analyze.

``` r

TBD
```

## Package reference

See the [package reference](https://fdiwg.github.io/vrule/) for the full
list of rules and options.
