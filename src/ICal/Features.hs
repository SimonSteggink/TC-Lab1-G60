module ICal.Features where

import ICal.DateTime
import ICal.Calendar


-- Exercise 9
countEvents :: Calendar -> Int
countEvents (Calendar _ _ events) = length events

findEvents :: DateTime -> Calendar -> [Event]
findEvents dt (Calendar _ _ events) =
  filter (\e -> (dtStart e) { utc = False } <= dt { utc = False } && dt { utc = False } < (dtEnd e) { utc = False }) events

checkOverlapping :: Calendar -> Bool
checkOverlapping = undefined

timeSpent :: String -> Calendar -> Int
timeSpent = undefined
