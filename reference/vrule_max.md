# vrule_max

vrule_max

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_operator_binary`](https://fdiwg.github.io/vrule/reference/vrule_operator_binary.md)
-\>
[`vrule_operator_relational`](https://fdiwg.github.io/vrule/reference/vrule_operator_relational.md)
-\> `vrule_max`

## Methods

### Public methods

- [`vrule_max$new()`](#method-vrule_max-initialize)

- [`vrule_max$validate()`](#method-vrule_max-validate)

- [`vrule_max$clone()`](#method-vrule_max-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_max$new()`

Initializes a max threshold validation rule

#### Usage

    vrule_max$new(maxValue, ...)

#### Arguments

- `maxValue`:

  max value

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_max$validate()`

Validates data based on a max threshold

#### Usage

    vrule_max$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other args

#### Returns

a validation report, object of class
[vrule_report](https://fdiwg.github.io/vrule/reference/vrule_report.md)

------------------------------------------------------------------------

### `vrule_max$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_max$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
