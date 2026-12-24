{- | This module exposes the `Ref` type that is used to talk about references in the
frontend EDSL -}
module SSM.Frontend.Ref where

import           SSM.Frontend.Box
import           SSM.Frontend.Syntax

-- | References of a particular type
newtype Ref a = Ptr Reference
  deriving Show

-- | We can use `Reference`s as arguments to our SSM procedures
instance Arg (Ref a) where
    arg _    []       _       = error "No more parameter names"
    arg name (x : xs) (Ptr r) = do
        emit $ Argument (Ident name Nothing) (Ident x Nothing) $ Right r

        {- from this point and onwards, the reference exists in the context of a
        procedure, so we need to convert it to a dynamic reference, regardless
        of what it was before. -}
        let newref = makeDynamicRef (Ident x Nothing) $ refType r
        return (Ptr newref, xs)
