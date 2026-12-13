module ExportClashA where

tall :: Int
tall = 1

foreign export skit "tall" tall :: Int
