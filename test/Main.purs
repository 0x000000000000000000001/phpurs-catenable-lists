module Test.Main where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.CatList (CatList)
import Data.CatList as CL
import Data.CatQueue (CatQueue)
import Data.CatQueue as CQ
import Data.Foldable (foldMap, foldl, foldr, length, sum)
import Data.List as List
import Data.Maybe (Maybe(..), isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assert, assertEqual)

main :: Effect Unit
main = do
  log "Data.CatList: constructors and basic queries"
  assert $ CL.null (CL.empty :: CatList Int)
  assert $ not (CL.null (CL.singleton 1))
  assert $ isNothing (CL.uncons (CL.empty :: CatList Int))
  case CL.uncons (CL.singleton 1) of
    Just (Tuple h rest) -> do
      assertEqual { expected: 1, actual: h }
      assert $ CL.null rest
    Nothing -> assert false

  log "Data.CatList: cons, snoc, append, fromFoldable, Show"
  let xs = CL.cons 1 (CL.snoc (CL.singleton 2) 3)
  assertEqual { expected: [ 1, 2, 3 ], actual: Array.fromFoldable xs }
  assertEqual { expected: [ 1, 2, 3, 4, 5 ], actual: Array.fromFoldable (xs <> CL.fromFoldable [ 4, 5 ]) }
  assertEqual { expected: [ 1, 2, 3 ], actual: Array.fromFoldable (CL.empty <> xs) }
  assertEqual { expected: [ 1, 2, 3 ], actual: Array.fromFoldable (xs <> CL.empty) }
  assertEqual { expected: 3, actual: CL.length xs }
  assertEqual { expected: "(CatList 3 items)", actual: show xs }

  log "Data.CatList: Functor, Apply, Monad, Alt, Foldable"
  assertEqual { expected: [ 2, 4, 6 ], actual: Array.fromFoldable (map (_ * 2) xs) }
  assertEqual
    { expected: [ 10, 20, 30, 100, 200, 300 ]
    , actual: Array.fromFoldable (CL.fromFoldable [ (_ * 10), (_ * 100) ] <*> xs)
    }
  assertEqual
    { expected: [ 1, 10, 2, 20, 3, 30 ]
    , actual: Array.fromFoldable (xs >>= \n -> CL.fromFoldable [ n, n * 10 ])
    }
  assertEqual
    { expected: [ 1, 2, 3, 4 ]
    , actual: Array.fromFoldable (CL.fromFoldable [ 1, 2 ] <|> CL.fromFoldable [ 3, 4 ])
    }
  assertEqual { expected: 6, actual: foldl (+) 0 xs }
  assertEqual { expected: 6, actual: foldr (+) 0 xs }
  assertEqual { expected: "123", actual: foldMap show xs }
  assertEqual { expected: 3, actual: length xs }

  log "Data.CatList: stack-safe large snoc and append (2000 elements)"
  let
    big = foldl CL.snoc CL.empty (Array.range 1 2000)
    bigAppend = foldl (\acc n -> acc <> CL.singleton n) CL.empty (Array.range 1 2000)
  assertEqual { expected: 2000, actual: CL.length big }
  assertEqual { expected: 2001000, actual: sum big }
  assertEqual { expected: 2001000, actual: sum bigAppend }
  assertEqual { expected: Array.fromFoldable big, actual: Array.fromFoldable bigAppend }

  log "Data.CatQueue: basic operations and roundtrip"
  assert $ CQ.null (CQ.empty :: CatQueue Int)
  assertEqual { expected: 0, actual: CQ.length (CQ.empty :: CatQueue Int) }
  let q = CQ.snoc (CQ.snoc (CQ.cons 1 (CQ.singleton 2)) 3) 4
  assertEqual { expected: 4, actual: CQ.length q }
  assertEqual { expected: [ 1, 2, 3, 4 ], actual: Array.fromFoldable q }
  case CQ.uncons q of
    Just (Tuple h rest) -> do
      assertEqual { expected: 1, actual: h }
      assertEqual { expected: [ 2, 3, 4 ], actual: Array.fromFoldable rest }
    Nothing -> assert false
  case CQ.unsnoc q of
    Just (Tuple l init) -> do
      assertEqual { expected: 4, actual: l }
      assertEqual { expected: [ 1, 2, 3 ], actual: Array.fromFoldable init }
    Nothing -> assert false
  assertEqual { expected: List.fromFoldable [ 1, 2, 3, 4 ], actual: List.fromFoldable q }

  log "All Data.CatList and Data.CatQueue tests passed."
