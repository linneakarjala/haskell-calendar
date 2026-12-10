import qualified Data.Map as Map
import Data.Time.Calendar
import Data.Time.Format

data Event = Event {name :: String, place :: String, date :: Day} deriving (Show, Read)

maybeDay :: String -> Maybe Day
maybeDay string = parseTimeM True defaultTimeLocale "%Y-%-m-%-d" string

validDate dateString = just (maybeDay dateString)
 where
  just (Just date) = True
  just Nothing = False
