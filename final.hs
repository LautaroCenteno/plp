data Form = Prop String
            | And Form Form 
            | Or Form Form 
            | Neg Form 
            deriving (Show, Eq)

foldForm :: (String -> b) -> (b -> b -> b) -> (b -> b -> b) -> (b -> b) -> Form -> b
foldForm fProp fAnd fOr fNeg form = case form of
                                            Prop s -> fProp s
                                            And f1 f2 -> fAnd (rec f1) (rec f2)
                                            Or f1 f2 -> fOr (rec f1) (rec f2)
                                            Neg f -> fNeg (rec f)
    where rec = foldForm fProp fAnd fOr fNeg

sinDobleNeg :: Form -> Form
sinDobleNeg = foldForm Prop And Or (\r -> case r of
                                        Neg f -> f
                                        _ -> Neg r
                                    )

fnn :: Form -> Bool -> Form
fnn form b = if b then
                sinDobleNeg (foldForm Prop And Or (foldForm (Neg . Prop) Or And Neg) form)
                else sinDobleNeg (foldForm Prop And Or (foldForm (Neg . Prop) Or And Neg) (Neg form))

-------------------------------------------------------------------------------------------------------

data Trie a = TrieNodo (Maybe a) [(Char, Trie a)]

foldTrie :: (Maybe a -> [(Char, b)] -> b) -> Trie a -> b
foldTrie fNodo (TrieNodo v cs) = fNodo v (foldr (\(c, t) r -> (c, rec t) : r) [] cs)  
    where rec = foldTrie fNodo

palabras :: Trie a -> [[Char]]
palabras = foldTrie (\v ls -> case v of
                                Just _ -> [fst ls] ++ map fst (snd ls)
                                Nothing -> map fst (snd ls)
                    )

mapTrie :: (a -> b) -> Trie a -> Trie b
mapTrie f = foldTrie (\v ls -> case v of
                                    Just x -> TrieNodo (Just (f x)) ls
                                    Nothing -> TrieNodo Nothing ls
                    )

conLongitud :: Trie a -> Trie (a, Int)
conLongitud = mapTrie ()

-------------------------------------------------------------------------------------------------------
data AB a = Nil | Hoja a | Arb a (AB a) (AB a)
data AdjAB a = Raiz a [AB a] | Adj [AB a]

foldAB :: b -> (a -> b) -> (a -> b -> b -> b) -> AB a -> b
foldAB fNil fHoja fArb a = case a of
                                Nil -> fNil
                                Hoja h -> fHoja h
                                Arb r i d -> fArb r (rec i) (rec d)
    where rec = foldAB fNil fHoja fArb

foldAdjAB  :: (a -> [AB a] -> b) -> ([AB a] -> b) -> AdjAB a -> b
foldAdjAB fRaiz fAdj a = case a of
                            Raiz r ls -> fRaiz  r ls
                            Adj ls -> fAdj ls