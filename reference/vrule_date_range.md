# vrule_date_range

vrule_date_range

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_abstract_simple`](https://fdiwg.github.io/vrule/reference/vrule_abstract_simple.md)
-\> `vrule_date_range`

## Public fields

- `minValue`:

  min value

- `maxValue`:

  max value

## Methods

### Public methods

- [`vrule_date_range$new()`](#method-vrule_date_range-initialize)

- [`vrule_date_range$validate()`](#method-vrule_date_range-validate)

- [`vrule_date_range$clone()`](#method-vrule_date_range-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_date_range$new()`

Initializes a range validation rule

#### Usage

    vrule_date_range$new(minValue, maxValue, ...)

#### Arguments

- `minValue`:

  min value

- `maxValue`:

  max value

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_date_range$validate()`

Validates data based on a date range

#### Usage

    vrule_date_range$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other args

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_date_range$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_date_range$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
