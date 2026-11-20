module MicroPE.Heap.Ptr (Ptr(..)) where

-- | Ptr type to be used when operating a heap
newtype Ptr = Ptr Int deriving (Eq, Ord)

instance Show Ptr where
    show (Ptr i) = "ptr<" <> show i <> ">"