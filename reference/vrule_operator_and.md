# vrule_operator_and

vrule_operator_and

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_operator_binary`](https://fdiwg.github.io/vrule/reference/vrule_operator_binary.md)
-\>
[`vrule_operator_logical`](https://fdiwg.github.io/vrule/reference/vrule_operator_logical.md)
-\> `vrule_operator_and`

## Methods

### Public methods

- [`vrule_operator_and$new()`](#method-vrule_operator_and-initialize)

- [`vrule_operator_and$validate()`](#method-vrule_operator_and-validate)

- [`vrule_operator_and$clone()`](#method-vrule_operator_and-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_operator_and$new()`

Initializes a logical AND operator validation rule

#### Usage

    vrule_operator_and$new(...)

#### Arguments

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_operator_and$validate()`

Method to validate data

#### Usage

    vrule_operator_and$validate(value, row)

#### Arguments

- `value`:

  value

- `row`:

  row

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_operator_and$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_operator_and$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
