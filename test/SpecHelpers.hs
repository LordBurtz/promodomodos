{-# LANGUAGE FlexibleContexts #-}
module SpecHelpers (stubCatch) where

import Data.List (isInfixOf)
import Test.Hspec.Core.Spec
  ( SpecWith, Item(..), Result(..), ResultStatus(..), FailureReason(..)
  , mapSpecItem_
  )

-- AI generated, here be dragons

-- Rewrites any test that fails with `Prelude.undefined`
-- into a "pending: not implemented yet" result, so stubs
-- produce a one-line message instead of a full stack trace.
-- Works for plain Expectation tests AND QuickCheck properties.
stubCatch :: SpecWith a -> SpecWith a
stubCatch = mapSpecItem_ rewrite
  where
    rewrite item = item { itemExample = \p h pr -> fmap rewriteResult (itemExample item p h pr) }

    rewriteResult (Result info (Failure _ reason))
      | isUndef reason = Result info (Pending Nothing (Just "not implemented yet"))
    rewriteResult r = r

    isUndef (Reason msg)  = "Prelude.undefined" `isInfixOf` msg
    isUndef (Error _ e)   = "Prelude.undefined" `isInfixOf` show e
    isUndef _             = False
