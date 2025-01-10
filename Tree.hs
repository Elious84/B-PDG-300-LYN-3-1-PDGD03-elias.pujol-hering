{-
-- EPITECH PROJECT, 2022
-- $PROJECT_NAME
-- File description:
-- $DESCRIPTION
-}

data Tree a = Empty | Node (Tree a) a (Tree a)
    deriving (Show)


addInTree :: Ord a => a -> Tree a -> Tree a
addInTree a Empty = Node Empty a Empty
addInTree a (Node l m r)
    | a < m = Node (addInTree m l) m r
    | otherwise = Node l m (addInTree m r)