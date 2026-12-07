import qualified Data.Map as Map
import Data.Time.Calendar
import Data.Time.Format

stringToDate :: String -> Maybe Day
stringToDate string = parseTimeM True defaultTimeLocale "%Y-%-m-%-d" string

data Event = Event {name :: String, place :: String, date :: Day} deriving (Show, Read)
