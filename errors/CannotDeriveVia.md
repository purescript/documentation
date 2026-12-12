# `CannotDeriveVia` Error

## Example

```purescript
module ShortFailingExample where

import Data.Generic.Rep (class Generic)

newtype Celsius = Celsius Int
  derive (Generic) via Int
```

## Cause

Some instances cannot be reused from another type:

- `Generic` and `Newtype` instances describe the structure of the type itself, so another type's instance would be wrong.
- A type class without type arguments has no type to derive the instance via.
- Instances of compiler-solved classes from `Prim`, such as `Coercible`, are not stored as dictionaries, so there is nothing to reuse.

## Fix

- Derive `Generic` and `Newtype` with the built-in mechanism instead: `derive (Generic)` or `derive instance Generic Celsius _`.
- Write the instance of a nullary type class by hand.
- Compiler-solved classes need no instances.
