module Types.Either where

-- | Run an applicative action on the 'Left' side of an 'Either' to unify the types.
leftA ::
  Applicative m =>
  (a -> m b) ->
  Either a b ->
  m b
leftA f = either f pure
{-# inline leftA #-}
