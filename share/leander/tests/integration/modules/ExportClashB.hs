module ExportClashB where

tall :: Int
tall = 2

foreign export skit "tall" tall :: Int
