{-
-- EPITECH PROJECT, 2022
-- $PROJECT_NAME
-- File description:
-- $DESCRIPTION
-}

data Tree a = Empty | Node (Tree a) a (Tree a)
    deriving (Show)


addInTree :: Ord a => a -> Tree a -> Tree a
addInTree a Empty = (Node Empty a Empty)
addInTree a (Node l m r)
    | a < m = (Node (addInTree a l) m r)
    | otherwise = (Node l m (addInTree a r))

instance Functor Tree where
    fmap _ Empty = Empty
    fmap f (Node left a right) = Node(fmap f left) (f a) (fmap f right)

listToTree :: Ord a => [a] -> Tree a
listToTree [] = Empty
listToTree (a:as) = addInTree a (listToTree as)

treeToList :: Tree a -> [a]
treeToList Empty = []
treeToList (Node left a right) = treeToList left ++ [a] ++ treeToList right

treeSort :: Ord a => [a] -> [a]
treeSort l = treeToList(listToTree l)

instance Foldable Tree where
    foldr fonct acc Empty = acc
    foldr fonct acc (Node left mid right) = foldr fonct (fonct mid (foldr fonct acc right)) left




