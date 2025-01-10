{-
-- EPITECH PROJECT, 2022
-- $PROJECT_NAME
-- File description:
-- $DESCRIPTION
-}


myAppend :: [ a ] -> [ a ] -> [ a ]
myAppend [] a = a
myAppend (a:as) y = a : myAppend as y

data Item = Sword
    | Bow
    | MagicWand
    deriving (Eq)

class HasItem a where
    getItem :: a -> Maybe Item
    hasItem :: a -> Bool
    hasItem item = case getItem item of
        Just _  -> True
        Nothing -> False

instance Show Item where
    show Sword = "sword"
    show Bow = "bow"
    show MagicWand = "magic wand"

data Mob = Mummy | Skeleton Item| Witch (Maybe Item)
    deriving (Eq)

createMummy :: Mob
createMummy = Mummy
createArcher :: Mob
createArcher = Skeleton Bow
createKnight :: Mob
createKnight =  Skeleton Sword
createWitch :: Mob
createWitch = Witch Nothing
createSorceress :: Mob
createSorceress = Witch (Just MagicWand)

create :: String -> Maybe Mob
create "mummy"         = Just createMummy
create "doomed archer" = Just createArcher
create "dead knight"   = Just createKnight
create "witch"         = Just createWitch
create "sorceress"     = Just createSorceress
create _               = Nothing

equip :: Item -> Mob -> Maybe Mob
equip _ Mummy = Nothing
equip item (Skeleton _) = Just (Skeleton item)
equip item (Witch _) = Just (Witch (Just item))

instance Show Mob where
    show Mummy = "mummy"
    show (Skeleton Bow) = "doomed archer"
    show (Skeleton Sword) = "dead knight"
    show (Skeleton item) = myAppend "skeleton holding a " (show item)
    show (Witch Nothing) = "witch"
    show (Witch (Just MagicWand)) = "sorceress"
    show (Witch (Just item)) =  myAppend "witch holding a" (show item)

instance HasItem Mob where
    getItem Mummy = Nothing
    getItem (Skeleton item) = Just item
    getItem (Witch Nothing) = Nothing
    getItem (Witch (Just item)) = Just item