module Calendar
(emptyCalendar, getEventName, getEventPlace, getEventDate, validDate, eventExists,
 addEvent, searchByName, searchByPlace, searchByDate) where

import qualified Data.Map as Map
import Data.Time.Calendar
import Data.Time.Format

data Event = Event {name :: String, place :: String, date :: Day} deriving (Show, Read)
type Name = String
type Calendar = Map.Map Name Event
emptyCalendar = Map.empty

-- getters for clarity
getEventName event = name event
getEventPlace event = place event
getEventDate event = date event

maybeDay :: String -> Maybe Day
maybeDay string = parseTimeM True defaultTimeLocale "%Y-%-m-%-d" string

validDate dateString = just (maybeDay dateString)
 where
  just (Just date) = True
  just Nothing = False
  
stringToDate string = extractDate (maybeDay string)
 where
  extractDate (Just date) = date

eventExists name calendar = Map.member name calendar

addEvent name place dateString calendar = Map.insert name event calendar
 where
  event = Event {name = name, place = place, date = date}
  date = stringToDate dateString
  
-- return Maybe Event
searchByName name calendar = Map.lookup name calendar

-- return list of Events
searchByPlace place calendar = Map.elems filteredCalendar
 where
  filteredCalendar = Map.filter rightPlace calendar
  rightPlace event = getEventPlace event == place
  
--return list of Events that are within one week of date
searchByDate dateString calendar = Map.elems filteredCalendar
 where
  filteredCalendar = Map.filter inDateRange calendar
  inDateRange event = getEventDate event >= firstDate && getEventDate event <= lastDate
  firstDate = addDays (-7) searchedDate
  lastDate = addDays 7 searchedDate
  searchedDate = stringToDate dateString
