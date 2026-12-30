import Data.Bool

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

{-
instance Applicative [] where
    pure :: a -> [a]
    pure x = [x]
    (<*>) :: [a -> b] -> [a] -> [b]
    [] <*> _ = []
    (f:fs) <*> xs = map f xs ++ (fs <*> xs)
    
    Another way of thinking about it
    fs <*> xs = [f x | f <- fs, x <- xs]
-}

{-
Prove that pure f <*> xs = map f xs for lists

pure f <*> xs = [f] <*> xs =
(f:[]) <*> xs = map f xs ++ ([] <*> xs) =
map f xs ++ [] = map f xs
 -}

{-
instance Applicative Maybe where
    pure :: a -> Maybe a
    pure = Just
    (<*>) :: Maybe (a -> b) -> Maybe a -> Maybe b
    Nothing <*> _ = Nothing
    Just f <*> mx = fmap f mx
    
Prove mf <*> pure x = pure (\f -> f x) <*> mf using applicative for maybes

Nothing <*> pure x = Nothing
pure (\f -> f x) <*> Nothing = (Just (\f -> f x)) <*> Nothing =
fmap (\f -> f x) Nothing = Nothing

(Just f) <*> (pure x) = (Just f) <*> (Just x) =
fmap f (Just x) = Just (f x)
pure (\f -> f x) <*> (Just f) = (Just (\f -> f x)) <*> (Just f) =
fmap (\f -> f x) (Just f) = Just (f x)
-}

--Prove the same for lists but cba
{-
instance Monoid m => Applicative ((,) m) where
    pure :: a -> (m, a)
    pure x = (mempty, x)
    (<*>) :: (m, a -> b) -> (m, a) -> (m, b)
    (m1, f) <*> (m2, a) = (m1 <> m2, f a)
-}

sequencey :: Applicative f => [f a] -> f [a]
sequencey [] = pure []
sequencey (mx:mxs) = (:) <$> mx <*> sequencey mxs

traversey :: Applicative f => [a] -> (a -> f b) -> f [b]
traversey xs f = sequencey $ map f xs

replicateEM :: Applicative f => Int -> f a -> f [a]
replicateEM n mx = sequencey (replicate n mx)

{-
filterEM :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterEM _ [] = return []
filterEM f (x:xs) = do
    flag <- f x
    ys <- filterEM f xs
    return (if flag then x:ys else ys)
-}

filterEM :: Applicative f => (a -> f Bool) -> [a] -> f [a]
filterEM _ [] = pure []
filterEM f (x:xs) = bool id (x:) <$> f x <*> filterEM f xs

filterIO :: Show a => [a] -> IO [a]
filterIO = filterEM $ \x -> do
    putStr ("Do you want to keep " ++ show x ++ "? ")
    read <$> getLine

(<**) :: Applicative f => f a -> f b -> f a
mx <** my = const <$> mx <*> my

(**>) :: Applicative f => f a -> f b -> f b
mx **> my = flip const <$> mx <*> my

forever :: Applicative f => f a -> f b
forever mx = mx **> (forever mx)

{-
instance Monoid m => Monad ((,) m) where
    (>>=) :: (m, a) -> (a -> (m, b)) -> (m, b)
    (m, x) >>= f = (m <> m', y)
        where
            (m', y) = f x
-}

whenM :: Monad m => m Bool -> m () -> m ()
whenM mb action = do
    cond <- mb
    if cond
        then action
        else return ()

whileM :: Monad m => m Bool -> m ()
whileM mb = whenM mb (whileM mb)

{-
farewell :: IO ()
farewell = whileM $ do
    putStr "Miss me??? "
    res <- getLine
    if res == "yes" 
        then return False
        else return True
-}

farewell :: IO ()
farewell = whileM $ do
    putStr "Miss me??? "
    (/= "yes") <$> getLine

foldEM :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldEM _ acc [] = return acc
foldEM f acc (x:xs) = do
    res <- f acc x
    foldEM f res xs

foldrEM :: Monad m => (a -> b -> m b) -> b -> [a] -> m b
foldrEM _ k [] = return k
foldrEM f k (x:xs) = do
    res <- foldrEM f k xs
    f x res
