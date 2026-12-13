# vrule_range

vrule_range

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_abstract_simple`](https://fdiwg.github.io/vrule/reference/vrule_abstract_simple.md)
-\> `vrule_range`

## Public fields

- `minValue`:

  min value

- `maxValue`:

  max value

## Methods

### Public methods

- [`vrule_range$new()`](#method-vrule_range-initialize)

- [`vrule_range$validate()`](#method-vrule_range-validate)

- [`vrule_range$clone()`](#method-vrule_range-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_range$new()`

Initializes a range validation rule

#### Usage

    vrule_range$new(minValue, maxValue, ...)

#### Arguments

- `minValue`:

  min value

- `maxValue`:

  max value

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_range$validate()`

Validates data based on a range

#### Usage

    vrule_range$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other args

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_range$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_range$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
