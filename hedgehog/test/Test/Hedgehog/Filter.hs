{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts #-}
module Test.Hedgehog.Filter where

import           Control.Monad.IO.Class (MonadIO(..))

import           Data.Char (isUpper)
import           Data.Foldable (toList)
import qualified Data.Set as Set

import           Hedgehog
import qualified Hedgehog.Range as Range

import qualified Hedgehog.Internal.Gen as Gen
import           Hedgehog.Internal.Report (Report(..), Result)
import qualified Hedgehog.Internal.Shrink as Shrink
import           Hedgehog.Internal.Tree (NodeT(..))
import qualified Hedgehog.Internal.Tree as Tree

import           System.Timeout (timeout)

import           Test.Hedgehog.Skip (checkProp)

-- | Prevent this bug from returning:
--
--   https://stackoverflow.com/questions/54412108/why-the-does-this-shrink-tree-looks-the-way-it-does-when-using-filter
--
--   I'm trying to understand what is the effect that filter has in the shrink
--   tree of a generator when using _integrated shrinking_.
--
--   Consider the following function:
--
-- @
--   {-# LANGUAGE OverloadedStrings #-}
--
--   import Hedgehog
--   import qualified Hedgehog.Gen as Gen
--
--   genChar:: Gen Char
--   genChar =
--     Gen.filter (`elem` ("x" :: String)) (Gen.element "yx")
--
-- @
--
--   When a print the shrink tree:
--
-- @
--   >>>  Gen.printTree genChar
-- @
--
--   I'd get shrink trees that look as follow:
--
-- @
--   'x'
--    └╼'x'
--       └╼'x'
--          └╼'x'
--                  ...
--
--                      └╼<discard>
-- @
--
--   This is, a very deep tree containing only @x@'s, and a @discard@ at the
--   end.
--
prop_filter_repetition :: Property
prop_filter_repetition =
  property $ do
    let
      genChar:: Gen Char
      genChar =
        Gen.filter (`elem` ("x" :: String)) (Gen.element "yx")

    tree <- forAllWith (Tree.render . fmap show . Tree.prune 10) (Gen.toTree genChar)
    Tree.depth tree === 1

prop_filter_even :: Property
prop_filter_even =
  property $ do
    let
      genEven :: Gen Int
      genEven =
        Gen.filter even (Gen.int (Range.constant 0 8))

    tree <- forAllWith (Tree.render . fmap show . Tree.prune 5) (Gen.toTree genEven)

    let
      NodeT x _ =
        Tree.runTree tree

      required =
        Set.fromList (filter even [0..x])

      actual =
        Set.fromList (toList tree)

      missing =
        required `Set.difference` actual

    annotateShow missing
    required === actual

-- | Shrinks as far as possible, with a property that always fails. Returns
--   'Nothing' if that doesn't end within the given number of microseconds.
--
shrinkWithin :: (MonadIO m, Show a) => Int -> Gen a -> m (Maybe Result)
shrinkWithin micros gen =
  liftIO . timeout micros . fmap reportStatus . checkProp . property $ do
    _ <- forAll gen
    failure

-- | Pin the current behaviour of this issue:
--
--   https://github.com/hedgehogqa/haskell-hedgehog/issues/452
--
--   When a shrink fails the predicate, 'Gen.filter' searches the whole tree
--   below it for shrinks that pass. Here that tree is infinite and has none, so
--   the search never ends. 'Gen.filterT' drops the tree, so it does end.
--
--   This is not the behaviour we want. A fix for 'Gen.filter' should change
--   this test.
--
prop_filter_search_infinite :: Property
prop_filter_search_infinite =
  withTests 1 . property $ do
    let
      gen :: Gen Int
      gen =
        Gen.shrink (const [1]) (pure 0)

    filtered <- shrinkWithin 100000 $ Gen.filter (/= 1) gen
    filtered === Nothing

    filteredT <- shrinkWithin 10000000 $ Gen.filterT (/= 1) gen
    filteredT /== Nothing

-- | The same as 'prop_filter_search_infinite', but with a finite tree. When a
--   shrink loses the upper case letter, 'Gen.filter' tries every way to remove
--   the other letters. That takes tens of seconds, not milliseconds.
--
prop_filter_search_finite :: Property
prop_filter_search_finite =
  withTests 1 . property $ do
    let
      gen :: Gen String
      gen =
        Gen.shrink Shrink.list (pure $ 'A' : replicate 20 'a')

    filtered <- shrinkWithin 100000 $ Gen.filter (any isUpper) gen
    filtered === Nothing

    filteredT <- shrinkWithin 10000000 $ Gen.filterT (any isUpper) gen
    filteredT /== Nothing

tests :: IO Bool
tests =
  checkParallel $$(discover)
