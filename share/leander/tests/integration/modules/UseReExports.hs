module UseReExports where
-- Names that reach this module only by being re-exported (#162, #168).
import ReNone
import ReNamed
import qualified ReModule
import qualified ReModule as RM
import ReAliased (reHidden)
import ReSelf (reSelfOwn)
import ReOnly ()

reArea :: ReShape -> Int
reArea (ReSquare n) = n
reArea ReDot = 0

useReNone :: Int
useReNone = reNoneOwn

useReNamed :: Int
useReNamed = reBaseValue + reNamedOwn + reArea (ReSquare 3) + reSize ReDot

useReNamedQualified :: Int
useReNamedQualified = ReNamed.reBaseValue

useReModule :: Int
useReModule = ReModule.reBaseValue + ReModule.reModuleOwn
              + RM.reHidden + RM.reSize (RM.ReSquare 4)

useReAliased :: Int
useReAliased = reHidden

useReSelf :: Int
useReSelf = reSelfOwn
