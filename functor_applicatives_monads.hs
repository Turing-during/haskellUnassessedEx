maybeMap :: (a -> b) -> Maybe a -> Maybe b
maybeMap f (Just x) = Just (f x)
maybeMap _ Nothing = Nothing
--Obvious proof

oddMap :: (a -> b) -> Maybe a -> Maybe b
oddMap _ _ = Nothing
--Obvious counterexample

{-
map :: (a -> b) -> [a] -> [b]
map _ [] = []
map f (x:xs) = f x : map f xs
-}

{-
Prove composition law for map
Show map f . map g = map (f . g)
map f . map g [] = map f (map g []) = map f [] = []
map (f . g) [] = []

Assume map f . map g xs = map (f . g) xs

map f . map g (x:xs) = map f (map g (x:xs)) =
map f (g x : map g xs) = f (g x) : map f (map g xs) =
(f . g) x : map f . map g xs = (f . g) x : map (f . g) xs =
map (f . g) (x:xs)
-}

data Treee a = Leaf a | Sprout a a | Fork (Treee a) a (Treee a)
    deriving (Show)

instance Functor Treee where
    fmap :: (a -> b) -> Treee a -> Treee b
    fmap f (Leaf x) = Leaf (f x)
    fmap f (Sprout x y) = Sprout (f x) (f y)
    fmap f (Fork lt m rt) = Fork (fmap f lt) (f m) (fmap f rt)
--Obvious proof
