module Main where

import Control.Monad (forM_, unless)
import Data.Matrix (fromLists)
import Rooks

main :: IO ()
main = do
    forM_ [1..5] $ \n -> check n (replicate n (replicate n Empty))
    check 0 (replicate 4 (replicate 4 Pawn))
    check 4 [[Empty, Pawn, Empty],
             [Pawn,  Pawn, Pawn],
             [Empty, Pawn, Empty]]
    check 2 [[Empty, Empty], [Empty, Rook]]
  where
    check expected rows =
        let actual = highestRooks (fromLists rows)
        in unless (actual == expected) $
            error $ show rows ++ ": expected " ++ show expected ++ ", got " ++ show actual
