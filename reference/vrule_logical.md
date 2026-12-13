# vrule_logical

vrule_logical

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_abstract_simple`](https://fdiwg.github.io/vrule/reference/vrule_abstract_simple.md)
-\>
[`vrule_datatype`](https://fdiwg.github.io/vrule/reference/vrule_datatype.md)
-\> `vrule_logical`

## Methods

### Public methods

- [`vrule_logical$new()`](#method-vrule_logical-initialize)

- [`vrule_logical$validate()`](#method-vrule_logical-validate)

- [`vrule_logical$clone()`](#method-vrule_logical-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_logical$new()`

Initializes a logical data validation rule

#### Usage

    vrule_logical$new(na_allowed = FALSE, ...)

#### Arguments

- `na_allowed`:

  is NA allowed?

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_logical$validate()`

Method to validate data

#### Usage

    vrule_logical$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other args

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_logical$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_logical$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
