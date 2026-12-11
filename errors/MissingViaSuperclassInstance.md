# `MissingViaSuperclassInstance` Error

## Example

```purescript
module ShortFailingExample where

import Prelude
import Data.Ord.Down (Down(..))

newtype Rank = Rank Int

derive via (Down Int) instance Ord Rank
```

## Cause

An instance derived via another type takes only the class members from the via type. Its superclass instances are those of the instance type itself, so that all instances for the type agree with each other. Here `Rank` has no `Eq` instance, which `Ord` requires.

## Fix

- Define or derive the superclass instance for the same type:

```purescript
derive instance Eq Rank
derive via (Down Int) instance Ord Rank
```
