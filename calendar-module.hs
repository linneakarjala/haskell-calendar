import qualified Data.Map as Map
import Data.Time.Calendar
import Data.Time.Format

data Event = Event {name :: String, place :: String, date :: Day} deriving (Show, Read)
type Name = String
type Calendar = Map.Map Name Event
emptyCalendar = Map.empty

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
  
searchByName name calendar = Map.lookup name calendar
