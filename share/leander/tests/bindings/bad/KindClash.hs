-- The synonym Layout and the export "layout" would both be the kind
-- Layout.
module KindClash where

type Layout = Int -> Int

layout :: Layout
layout n = n

foreign export skit "layout" layout :: Layout
