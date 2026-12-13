# Validate an ISO 8601 UTC datetime to minute precision

Validates UTC datetimes written as `YYYY-MM-DDTHH:MMZ`. A valid datetime
containing seconds (`YYYY-MM-DDTHH:MM:SSZ`) is accepted with a warning
because it exceeds the requested minute precision.

## Details

vrule_iso8601_minute

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_abstract_simple`](https://fdiwg.github.io/vrule/reference/vrule_abstract_simple.md)
-\>
[`vrule_datatype`](https://fdiwg.github.io/vrule/reference/vrule_datatype.md)
-\>
[`vrule_character`](https://fdiwg.github.io/vrule/reference/vrule_character.md)
-\> `vrule_iso8601_minute`

## Methods

### Public methods

- [`vrule_iso8601_minute$new()`](#method-vrule_iso8601_minute-initialize)

- [`vrule_iso8601_minute$validate()`](#method-vrule_iso8601_minute-validate)

- [`vrule_iso8601_minute$clone()`](#method-vrule_iso8601_minute-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_iso8601_minute$new()`

Initializes an ISO 8601 minute validation rule

#### Usage

    vrule_iso8601_minute$new(na_allowed = FALSE, ...)

#### Arguments

- `na_allowed`:

  `TRUE` if NA values are allowed, `FALSE` otherwise

- `...`:

  any other arguments

------------------------------------------------------------------------

### `vrule_iso8601_minute$validate()`

Validates an ISO 8601 UTC datetime to minute precision

#### Usage

    vrule_iso8601_minute$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other arguments

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_iso8601_minute$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_iso8601_minute$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
