
-- Compile this with `ghc Main.hs`; run with ./Main

data Count c = Plural c | Singular c | NothingAtAll deriving Show


-- Takes the singular form, plural form, and a list of values and returns the right one given the value's contents.
matchCount :: c -> c -> [a] -> Count c
matchCount s p xs =
        case xs of
                []  -> NothingAtAll
                [_] -> Singular s
                _   -> Plural p

showCount :: Count String -> String
showCount c =
        case c of
                NothingAtAll -> "nothing" 
                Singular s   -> s
                Plural c     -> c

-- giveAction cities "is" "are" yields either:
-- city is, cities are
--
-- sa = singular action; pa = pluralaction
matchWord :: Count String -> String -> String -> String
matchWord c sa pa =
        case c of
                Singular s   -> s ++ " " ++ sa
                Plural p     -> p ++ " " ++ pa
                NothingAtAll -> "nothing" ++ " " ++ sa

theseThis :: Count c -> String
theseThis c =
        case c of
                Singular _   -> "this "
                Plural _     -> "these "
                NothingAtAll -> ""

main :: IO ()
main = do
    let count   = matchCount "city" "cities" cities
    let message = matchWord count "is" "are"

    putStrLn $ theseThis count ++ message ++ " great!"

    where cities = []
