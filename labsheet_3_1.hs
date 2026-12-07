import Data.Char

---Maps

-- toLowerSt :: String -> String
-- toLowerSt [] = []
-- toLowerSt (c:cs) = toLower c : toLowerSt cs

toLowerSt :: String -> String
toLowerSt st = map toLower st

toLowerCons :: Char -> Char
toLowerCons c 
      | elem c "AEIOUaeiou" = c
      | otherwise           = toLower c

toLowerConsSt :: String -> String
toLowerConsSt st = map toLower st

---Filters

onlyLetters :: String -> String
onlyLetters [] = []
onlyLetters (c:cs) | isLetter c  = c : onlyLetters cs
                   | otherwise   =     onlyLetters cs

onlyNumsOrLetters = undefined

onlyLettersToLower1 st = undefined

onlyLettersToLower2 st = undefined

---Zips

firstNames :: [String]
firstNames = ["Adam","Brigitte","Charlie","Dora"]

secondNames :: [String]
secondNames = ["Ashe","Brown","Cook","De Santis"]

wholeNames = zip firstNames secondNames

countNames = undefined

wholeNames2 = zipWith (++) firstNames secondNames
              


rollCall :: [String]
rollCall = zipWith call xs firstNames
           where call = undefined
                 xs   = undefined