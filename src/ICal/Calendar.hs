module ICal.Calendar where

import ICal.DateTime
import ParseLib.Derived

-- Exercise 6
type ProdId = String
type Version = String
type UID    = String

data Calendar = Calendar
  { prodId  :: ProdId
  , version :: Version
  , events  :: [Event]
  } deriving (Eq, Ord, Show)

data Event = Event
  { uid         :: UID
  , dtStamp     :: DateTime
  , dtStart     :: DateTime
  , dtEnd       :: DateTime
  , summary     :: Maybe String
  , description :: Maybe String
  , location    :: Maybe String
  } deriving (Eq, Ord, Show)

data TempEvent = TempEvent
  { tempUid         :: Maybe String
  , tempDtStamp     :: Maybe String
  , tempDtStart     :: Maybe String
  , tempDtEnd       :: Maybe String
  , tempSummary     :: Maybe String
  , tempDescription :: Maybe String
  , tempLocation    :: Maybe String
  , duplicate       :: Bool
  , lastChanged     :: String
  } deriving (Eq, Ord, Show)

-- Exercise 7
data Token
  = TokBeginCalendar
  | TokEndCalendar
  | TokBeginEvent 
  | TokEndEvent 
  | TokProdid String  
  | TokVersion String   
  | TokDtstamp String  
  | TokUid String      
  | TokDtstart String  
  | TokDtend String    
  | TokDescription String 
  | TokSummary String      
  | TokLocation String
  | TokContinuation String
  deriving (Eq, Ord, Show)

emptyEvent :: TempEvent
emptyEvent = TempEvent
  { tempUid         = Nothing
  , tempDtStamp     = Nothing
  , tempDtStart     = Nothing
  , tempDtEnd       = Nothing
  , tempSummary     = Nothing
  , tempDescription = Nothing
  , tempLocation    = Nothing
  , duplicate       = False
  , lastChanged     = ""
  }

lexCalendar :: Parser Char [Token]
lexCalendar = many $ do
  t <- propertyName
  pure t

propertyName :: Parser Char Token
propertyName = do
  first <- satisfy (\c -> c /= '\r' && c /= '\n')
  if first == ' ' || first == '\t'
    then do
      continuation <- many (satisfy (\c -> c /= '\r' && c /= '\n'))
      _ <- many (satisfy (\c -> c == '\r' || c == '\n'))
      pure (TokContinuation continuation)
    else do
      rest <- many (satisfy (\c -> c /= ':' && c /= '\r' && c /= '\n'))
      _ <- satisfy (== ':')
      payload <- many (satisfy (\c -> c /= '\r' && c /= '\n'))
      _ <- many (satisfy (\c -> c == '\r' || c == '\n'))
      pure (toToken (first : rest) payload)

toToken :: String -> String -> Token
toToken "BEGIN" "VCALENDAR" = TokBeginCalendar
toToken "END"   "VCALENDAR" = TokEndCalendar
toToken "BEGIN" "VEVENT" = TokBeginEvent
toToken "END"   "VEVENT" = TokEndEvent
toToken "PRODID" payload = TokProdid payload
toToken "VERSION" payload = TokVersion payload
toToken "DTSTAMP" payload = TokDtstamp payload
toToken "UID" payload = TokUid payload
toToken "DTSTART" payload = TokDtstart payload
toToken "DTEND" payload = TokDtend payload
toToken "DESCRIPTION" payload = TokDescription payload
toToken "SUMMARY" payload = TokSummary payload
toToken "LOCATION" payload = TokLocation payload
toToken " " payload = TokContinuation payload 

isVersion :: Token -> Bool
isVersion (TokVersion _) = True
isVersion _              = False

isProdId :: Token -> Bool
isProdId (TokProdid _)  = True
isProdId _              = False

isCalendarHeader :: Token -> Bool
isCalendarHeader (TokProdid _)  = True
isCalendarHeader (TokVersion _) = True
isCalendarHeader _              = False

parseCalendar :: Parser Token Calendar
parseCalendar = do
  _ <- satisfy (== TokBeginCalendar)
  firstHeader  <- satisfy isCalendarHeader
  secondHeader <- satisfy isCalendarHeader

  header <- case (firstHeader, secondHeader) of
    (TokProdid p, TokVersion v) -> pure (p, v)
    (TokVersion v, TokProdid p) -> pure (p, v)
    _                           -> empty

  let (calendarProdId, calendarVersion) = header
  parsedEvents <- many parseEvent
  _ <- satisfy (== TokEndCalendar)

  pure (Calendar calendarProdId calendarVersion parsedEvents)
  
parseEvent :: Parser Token Event
parseEvent = do
  _       <- satisfy (== TokBeginEvent)
  updates <- many parseEventField
  _       <- satisfy (== TokEndEvent)

  let tempEvent = foldl (\current update -> update current) emptyEvent updates

  case makeEvent tempEvent of
    Just event -> pure event
    Nothing    -> empty

makeEvent :: TempEvent -> Maybe Event
makeEvent tempEvent = do
  if tempUid tempEvent == Nothing ||
     tempDtStart tempEvent == Nothing ||
     tempDtEnd tempEvent == Nothing ||
     tempDtStamp tempEvent == Nothing ||
     duplicate tempEvent
  then Nothing
  else do uidValue      <- tempUid tempEvent
          dtStampValue  <- tempDtStamp tempEvent
          dtStartValue  <- tempDtStart tempEvent
          dtEndValue    <- tempDtEnd tempEvent

          dtStampDate  <- run parseDateTime dtStampValue
          dtStartDate  <- run parseDateTime dtStartValue
          dtEndDate    <- run parseDateTime dtEndValue

          pure Event
            { uid         = uidValue
            , dtStamp     = dtStampDate
            , dtStart     = dtStartDate
            , dtEnd       = dtEndDate
            , summary     = tempSummary tempEvent
            , description = tempDescription tempEvent
            , location    = tempLocation tempEvent
            }

parseEventField :: Parser Token (TempEvent -> TempEvent)
parseEventField = do
  token <- satisfy isEventField
  case token of

    TokUid value         -> pure (\event -> if tempUid event == Nothing then event { tempUid = Just value, lastChanged = "UID" } else event { duplicate = True })

    TokDtstamp value     -> pure (\event -> if tempDtStamp event == Nothing then event { tempDtStamp = Just value, lastChanged = "DTSTAMP" } else event { duplicate = True })

    TokDtstart value     -> pure (\event -> if tempDtStart event == Nothing then event { tempDtStart = Just value, lastChanged = "DTSTART" } else event { duplicate = True })

    TokDtend value       -> pure (\event -> if tempDtEnd event == Nothing then event { tempDtEnd = Just value, lastChanged = "DTEND" } else event { duplicate = True })

    TokSummary value     -> pure (\event -> if tempSummary event == Nothing then event { tempSummary = Just value, lastChanged = "SUMMARY" } else event { duplicate = True })

    TokDescription value -> pure (\event -> if tempDescription event == Nothing then event { tempDescription = Just value, lastChanged = "DESCRIPTION" } else event { duplicate = True })

    TokLocation value    -> pure (\event -> if tempLocation event == Nothing then event { tempLocation = Just value, lastChanged = "LOCATION" } else event { duplicate = True })

    TokContinuation value -> pure (\event -> appendContinuation value event)

    _ -> empty

appendContinuation :: String -> TempEvent -> TempEvent
appendContinuation value event =
  case lastChanged event of

    "UID"         -> event { tempUid = fmap (++ value) (tempUid event) }

    "DTSTAMP"     -> event { tempDtStamp = fmap (++ value) (tempDtStamp event) }

    "DTSTART"     -> event { tempDtStart = fmap (++ value) (tempDtStart event) }

    "DTEND"       -> event { tempDtEnd = fmap (++ value) (tempDtEnd event) }

    "SUMMARY"     -> event { tempSummary = fmap (++ value) (tempSummary event) }

    "DESCRIPTION" -> event { tempDescription = fmap (++ value) (tempDescription event) }

    "LOCATION"    -> event { tempLocation = fmap (++ value) (tempLocation event) }

    _                  -> event { duplicate = True }

isEventField :: Token -> Bool
isEventField token =
  case token of
    TokUid _          -> True
    TokDtstamp _      -> True
    TokDtstart _      -> True
    TokDtend _        -> True
    TokSummary _      -> True
    TokDescription _  -> True
    TokLocation _     -> True
    TokContinuation _ -> True
    _                 -> False

parseCalendar' :: String -> Maybe Calendar
parseCalendar' s = run lexCalendar s >>= run parseCalendar

-- Exercise 8
printCalendar :: Calendar -> String
printCalendar (Calendar calProdId calVersion calEvents) =
  stringSplitter "BEGIN:VCALENDAR"
    ++ stringSplitter ("PRODID:" ++ calProdId)
    ++ stringSplitter ("VERSION:" ++ calVersion)
    ++ printEvents calEvents
    ++ stringSplitter "END:VCALENDAR"

printEvents :: [Event] -> String
printEvents [] = []
printEvents ((Event evUid evDtStamp evDtStart evDtEnd evSummary evDescription evLocation):rest) =
  stringSplitter "BEGIN:VEVENT"
    ++ stringSplitter ("UID:" ++ evUid)
    ++ stringSplitter ("DTSTAMP:" ++ printDateTime evDtStamp)
    ++ stringSplitter ("DTSTART:" ++ printDateTime evDtStart)
    ++ stringSplitter ("DTEND:" ++ printDateTime evDtEnd)
    ++ maybe "" (\s -> stringSplitter ("SUMMARY:" ++ s)) evSummary
    ++ maybe "" (\d -> stringSplitter ("DESCRIPTION:" ++ d)) evDescription
    ++ maybe "" (\l -> stringSplitter ("LOCATION:" ++ l)) evLocation
    ++ stringSplitter "END:VEVENT"
    ++ printEvents rest

stringSplitter :: String -> String
stringSplitter s = take 42 s ++ "\n" ++ continuation (drop 42 s)
  where
    continuation [] = []
    continuation r  = " " ++ take 41 r ++ "\n" ++ continuation (drop 41 r)
