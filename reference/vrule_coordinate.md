# vrule_coordinates

vrule_coordinates

## Super classes

[`vrule_abstract`](https://fdiwg.github.io/vrule/reference/vrule_abstract.md)
-\>
[`vrule_abstract_simple`](https://fdiwg.github.io/vrule/reference/vrule_abstract_simple.md)
-\>
[`vrule_datatype`](https://fdiwg.github.io/vrule/reference/vrule_datatype.md)
-\>
[`vrule_numeric`](https://fdiwg.github.io/vrule/reference/vrule_numeric.md)
-\> `vrule_coordinates`

## Methods

### Public methods

- [`vrule_coordinates$new()`](#method-vrule_coordinates-initialize)

- [`vrule_coordinates$validate()`](#method-vrule_coordinates-validate)

- [`vrule_coordinates$clone()`](#method-vrule_coordinates-clone)

Inherited methods

- [`vrule_abstract$getCategory()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getCategory)
- [`vrule_abstract$getName()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getName)
- [`vrule_abstract$getType()`](https://fdiwg.github.io/vrule/reference/vrule_abstract.html#method-getType)

------------------------------------------------------------------------

### `vrule_coordinates$new()`

#### Usage

    vrule_coordinates$new(
      coordinate_type = c("latitude", "longitude"),
      na_allowed = FALSE,
      ...
    )

#### Arguments

- `na_allowed`:

  is NA allowed?

- `...`:

  any other arg

------------------------------------------------------------------------

### `vrule_coordinates$validate()`

#### Usage

    vrule_coordinates$validate(value, ...)

#### Arguments

- `value`:

  value

- `...`:

  any other args

------------------------------------------------------------------------

### `vrule_coordinates$clone()`

The objects of this class are cloneable with this method.

#### Usage

    vrule_coordinates$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
