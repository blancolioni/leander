module QualifiedClassContext where
-- Classes named by qualified names in a signature's context (#209): one
-- alone, and several in parentheses beside a Prelude class.
import qualified Classy as C

qccOne :: C.Labelled a => a -> Int
qccOne x = C.label x + 1

qccMany :: (Show a, C.Labelled a, C.Sized a) => a -> Int
qccMany x = C.mark x + C.width x + length (show x)

qccBool :: Int
qccBool = qccOne True + qccMany True

-- An instance's context, without and with parentheses.
data QccBox a = QccBox a
data QccPair a = QccPair a a

instance C.Labelled a => Show (QccBox a) where
  show (QccBox a) = show (C.label a)

instance (Show a, C.Sized a) => Show (QccPair a) where
  show (QccPair a b) = show (C.width a + C.width b)

qccInstances :: Bool
qccInstances = show (QccBox True) == "3" && show (QccPair True False) == "10"
