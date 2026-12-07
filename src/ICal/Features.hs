module ICal.Features where

import ICal.DateTime
import ICal.Calendar


-- Exercise 9
countEvents :: Calendar -> Int
countEvents (Calendar _ _ events) = length events

findEvents :: DateTime -> Calendar -> [Event]
findEvents dt (Calendar _ _ events) =
  filter (\e -> (dtStart e) { utc = False } <= dt { utc = False } && dt { utc = False } < (dtEnd e) { utc = False }) events

inDateTime :: Event -> Event -> Bool
inDateTime event1 event2 = dtStart event1 < dtEnd event2 && dtStart event2 < dtEnd event1

checkOverlapping :: Calendar -> Bool
checkOverlapping cal = checkOverlappingHelper calEvents
  where calEvents = events cal

checkOverlappingHelper :: [Event] -> Bool
checkOverlappingHelper [] = False
checkOverlappingHelper (x:xs) = or (map (checkEvents x) xs) || checkOverlappingHelper xs

checkEvents :: Event -> Event -> Bool
checkEvents event1 event2 = inDateTime event1 event2  

timeSpent :: String -> Calendar -> Int
timeSpent str cal = timeSpentHelper str calEvents
  where calEvents = events cal

timeSpentHelper :: String -> [Event] -> Int
timeSpentHelper _ [] = 0
timeSpentHelper str (x:xs) 
  | summary x == Just str = totalMinutes (dtEnd x) - totalMinutes (dtStart x) + timeSpentHelper str xs
  | otherwise = timeSpentHelper str xs

totalMinutes :: DateTime -> Int
totalMinutes (DateTime date time _) = seconds `div` 60
  where seconds = runSecond (second time) + 60 * minutes
        minutes = runMinute (minute time) + 60 * hours
        hours = runHour (hour time) + 24 * days
        days = runDay (day date) + 30 * months
        months = runMonth (month date) + 12 * years
        years = runYear (year date)
  

