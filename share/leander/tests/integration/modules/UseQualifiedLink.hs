module UseQualifiedLink where
-- One import further: this module names none of Linked's entities, but
-- what it calls is compiled against them (#208).
import QualifiedLink (qlArea, qlMake, qlSized)

uqlArea :: Int
uqlArea = qlArea (qlMake 5)

uqlSize :: Int
uqlSize = qlSized (qlMake 2)
