# `InvalidViaType` Error

## Example

```purescript
module ShortFailingExample where

import Prelude

newtype Flag = Flag Boolean

derive via (forall a. Array a) instance Eq Flag
```

## Cause

A via type names the type whose instance should be reused, so it cannot be quantified with `forall` or constrained with `=>`. This also applies when the `forall` comes from a type synonym.

## Fix

- Use a monomorphic type, and bind any type variables in the instance head instead.
