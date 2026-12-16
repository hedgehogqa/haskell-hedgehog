{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Test.Hedgehog.Tree where

import           Control.Monad.Trans.Writer (tell, Writer, runWriterT)
import           Control.Monad.Writer.Class (censor)

import           Hedgehog

import           Hedgehog.Internal.Tree (TreeT (..))
import qualified Hedgehog.Internal.Tree as Tree

exampleTree0 :: TreeT (Writer String) Int
exampleTree0 =
  TreeT $ do
    tell "a"
    pure $ Tree.NodeT 1 []

exampleTree1 :: TreeT (Writer String) Int
exampleTree1 =
  TreeT $ do
    tell "b"
    pure $ Tree.NodeT 2 []

exampleTree2 :: TreeT (Writer String) Int
exampleTree2 =
  TreeT $ do
    tell "c"
    pure $ Tree.NodeT 3 [exampleTree0, exampleTree1]

prop_censor_affects_nodes :: Property
prop_censor_affects_nodes =
  withTests 1 . property $ do
    let
      retained =
        runWriterT . distributeT $ exampleTree2
      elided =
        runWriterT . distributeT $ censor (const []) exampleTree2
      mk i s cs =
        Tree.Tree (Tree.Node (i, s) cs)

    retained === mk 3 "c" [mk 1 "ca" [], mk 2 "cb" []]
    elided === mk 3 "" [mk 1 "" [], mk 2 "" []]

tests :: IO Bool
tests =
  checkParallel $$(discover)
