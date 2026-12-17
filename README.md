# vrule

`vrule` is an R package for validating data against business rules. It can check a data frame's structure and values, and returns a report for any validation issues.

## Installation

Install the development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("fdiwg/vrule")
```

## Quick start

Define a format specification, attach rules to its columns, and validate a data frame:

```r
library(vrule)

spec <- format_spec$new(obj = list(
  name = "People",
  column_specs = list(
    list(
      name = "id",
      required = TRUE,
      rules = list(list(vrule = "integer"))
    ),
    list(
      name = "age",
      required = TRUE,
      rules = list(
        list(vrule = "integer"),
        list(vrule = "range", args = list(minValue = 0, maxValue = 120))
      )
    )
  )
))

data <- data.frame(id = c(1, 2), age = c(25, -1))
report <- spec$validate(data)

if (nrow(report) == 0) {
  message("Data is valid")
} else {
  print(report)
}
```

The report identifies the row, column, rule, severity (`ERROR` or `WARNING`), and message for each issue. `format_spec` can also read a specification from a JSON or YAML file with `format_spec$new(file = "format.yml")`.

## Features

- Check required columns and report unrecognized columns.
- Validate values with type, threshold, range, date, and codelist rules.
- Apply conditional and cross-column rules, combine rules with logical operators, and validate series for duplicate dimension values.
- Validate large data in column or row/column-pair mode, with optional parallel execution.
- Create an interactive Handsontable view with `spec$validate_and_display_as_handsontable(data)`.

See the [package reference](https://fdiwg.github.io/vrule/) for the full list of rules and options.
