
-- Compile this with `ghc Main.hs`; run with ./Main

data Count c = Plural c | Singular c | NothingAtAll deriving Show
data Noun = Noun { singular :: String, plural :: String}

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

-- phrase cityNoun cities
-- where cities is a list of cities and cityNoun is a Noun.
phrase :: (Eq a, Num a) => Noun -> a -> [Char]
phrase noun count =
        case count of
                0 -> "no" ++ plural noun -- no cities
                1 -> singular noun       -- city
                _ -> plural noun         -- cities

-- Change the count of a sentence from singular to plural;
-- change this to these,
-- change is to are.
changeCount :: [Char] -> Count [Char] -> [Char]
changeCount original (Plural p) =
    case words original of
        ("this" : _ : "is" : rest) -> unwords ("these" : p : "are" : rest)
        _ -> original


-- Change the count of a sentence from plural to singular;
-- change these to this,
-- change change are to is.
-- Thus, `changeCount "these cities are spectacular!" (Singular "city")` yields:
-- "this city is spectacular!"
changeCount original (Singular s) =
    case words original of
        ("these" : _ : "are" : rest) -> unwords ("this" : s : "is" : rest)
        _ -> original

changeCount original _ = original

-- Append a number to a phrase:
-- withNumber cityNoun 0 => "no cities"
-- withNumber cityNoun 1 => "1 city"
-- withNumber cityNoun 2 => "2 cities"
withNumber :: Show c => Noun -> Count c -> [Char]
withNumber noun count =
        case count of
                NothingAtAll -> "no " ++ plural noun
                Singular _   -> "1 " ++ singular noun
                Plural _     -> show count ++ " " ++ plural noun

-- listNames ["Boston", "Stockholm", "Copenhagen"] yields "Boston, Stockholm and Copenhagen"
-- listNames ["Boston", "Stockholm"] yields "Boston and Stockholm"
-- listNames ["Boston"] yields "Boston"
listNames :: [String] -> String
listNames []  = ""
listNames [x] = x
listNames xs  = unwords (init xs) ++ " and " ++ last xs

-- verbFor 1 ("is", "are") yields "is"
-- verbFor 2 ("is", "are") yields "are"
verbFor :: Int -> (String, String) -> String
verbFor count verbs =
        case count of
                1 -> singularVerb
                _ -> pluralVerb
        where (singularVerb, pluralVerb) = verbs

main :: IO ()
main = do
    let count   = matchCount "city" "cities" cities
    let message = matchWord count "is" "are"
    putStrLn $ theseThis count ++ message ++ " great!"

    where cities = [] -- change this to play with the counts; in practice this would be more dynamic.
