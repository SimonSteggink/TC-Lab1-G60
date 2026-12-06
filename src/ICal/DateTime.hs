module ICal.DateTime where

import ParseLib.Derived

-- | "Target" datatype for the DateTime parser, i.e, the parser should produce elements of this type.
data DateTime = DateTime
  { date :: Date,
    time :: Time,
    utc :: Bool
  }
  deriving (Eq, Ord, Show)

data Date = Date
  { year :: Year,
    month :: Month,
    day :: Day
  }
  deriving (Eq, Ord, Show)

newtype Year = Year {runYear :: Int} deriving (Eq, Ord, Show)

newtype Month = Month {runMonth :: Int} deriving (Eq, Ord, Show)

newtype Day = Day {runDay :: Int} deriving (Eq, Ord, Show)

data Time = Time
  { hour :: Hour,
    minute :: Minute,
    second :: Second
  }
  deriving (Eq, Ord, Show)

newtype Hour = Hour {runHour :: Int} deriving (Eq, Ord, Show)

newtype Minute = Minute {runMinute :: Int} deriving (Eq, Ord, Show)

newtype Second = Second {runSecond :: Int} deriving (Eq, Ord, Show)

-- Exercise 1

-- DateTime is dus: YYYYMMDDTHHMMSSZ

parseDateTime :: Parser Char DateTime
parseDateTime = DateTime <$> parseDate <*> (symbol 'T' *> parseTime) <*> option (True <$ symbol 'Z') False

parseDate :: Parser Char Date
parseDate = Date <$> parseYear <*> parseMonth <*> parseDay

parseYear :: Parser Char Year
parseYear = (\a b c d -> Year (a * 1000 + b * 100 + c * 10 + d)) <$> newdigit <*> newdigit <*> newdigit <*> newdigit

parseMonth :: Parser Char Month
parseMonth = (\a b -> Month (a * 10 + b)) <$> newdigit <*> newdigit

parseDay :: Parser Char Day
parseDay = (\a b -> Day (a * 10 + b)) <$> newdigit <*> newdigit

parseTime :: Parser Char Time
parseTime = Time <$> parseHour <*> parseMinute <*> parseSecond

parseHour :: Parser Char Hour
parseHour = (\a b -> Hour (a * 10 + b)) <$> newdigit <*> newdigit

parseMinute :: Parser Char Minute
parseMinute = (\a b -> Minute (a * 10 + b)) <$> newdigit <*> newdigit

parseSecond :: Parser Char Second
parseSecond = (\a b -> Second (a * 10 + b)) <$> newdigit <*> newdigit

-- Exercise 2
run :: Parser a b -> [a] -> Maybe b
run parser string = fst <$> find (\(_, rest) -> null rest) (parse parser string)
  where find _ [] = Nothing
        find f (x:xs) = if f x then Just x else find f xs

-- Exercise 3
printDateTime :: DateTime -> String
printDateTime (DateTime (Date (Year year) (Month month) (Day day)) (Time (Hour hour) (Minute minute) (Second second)) utc) = pad 4 year ++ pad 2 month ++ pad 2 day ++ "T" ++ pad 2 hour ++ pad 2 minute ++ pad 2 second ++ if utc then "Z" else ""
  where pad n x = replicate (n - length (show x)) '0' ++ show x

-- Exercise 4
parsePrint :: [Char] -> Maybe String
parsePrint s = fmap printDateTime (run parseDateTime s)

-- Exercise 5
checkDateTime :: DateTime -> Bool
checkDateTime (DateTime (Date (Year y) (Month m) (Day d)) (Time (Hour h) (Minute mi) (Second s)) _) =
  y > 0 && m >= 1 && m <= 12 && d >= 1 && d <= daysIn m && h < 24 && mi < 60 && s < 60
  where
    leap = (y `mod` 4 == 0 && y `mod` 100 /= 0) || y `mod` 400 == 0
    daysIn 2 = if leap then 29 else 28
    daysIn n = if n `elem` [4, 6, 9, 11] then 30 else 31
