# `FloatingViaTypeVariables` Error

## Example

```purescript
module ShortFailingExample where

import Prelude
import Data.Maybe (Maybe)

newtype Flag = Flag Boolean

derive via (Maybe a) instance Eq Flag
```

## Cause

The via type mentions a type variable, `a`, which is not bound by the instance head. The compiler cannot know which type `a` should stand for.

## Fix

- Use a type variable that appears in the instance head, adding it to the instance type if needed:

```purescript
newtype Wrapped a = Wrapped (Maybe a)

derive via (Maybe a) instance Eq a => Eq (Wrapped a)
```

- Or replace the variable with a concrete type.
