import Calendar
import Data.List

data InputCommand =
 AddEvent {name :: String, place :: String, date :: String} |
 AboutEvent {name :: String} |
 AboutDate {date :: String} |
 AboutPlace {place :: String} |
 Invalid |
 Quit deriving (Show, Eq)

-- gets a list beginning after left bracket
-- returns elements before right bracket
bracketContents list = takeWhile (/= "]") list

-- first 2 words were checked in getCommand
parseAddEvent input
 | eventLength < 1 = Invalid
 | length (drop (2 + eventLength) input) < 8 = Invalid -- required words after event name
 | take 4 (drop (2 + eventLength) input) /= ["]", "happens", "at", "["] = Invalid
 | placeLength < 1 = Invalid
 | length (drop (2 + eventLength + 4 + placeLength) input) /= 3 = Invalid -- required words after place
 | take 2 (drop (2 + eventLength + 4 + placeLength) input) /= ["]", "on"] = Invalid
 | otherwise = AddEvent {name = eventString, place = placeString, date = last input}
 where
  eventLength = length eventName
  eventName = bracketContents (drop 2 input)
  eventString = intercalate " " eventName
  placeLength = length placeName
  placeName = bracketContents (drop (2 + eventLength + 4) input)
  placeString = intercalate " " placeName

-- first 4 words where checked in getCommand
parseAboutEvent input
 | eventLength >= 1 &&
   length input == 4 + (eventLength) + 1 &&
   last input == "]" = AboutEvent {name = eventString}
 | otherwise = Invalid
 where
  eventLength = length eventName
  eventName = bracketContents (drop 4 input)
  eventString = intercalate " " eventName
  
-- first 3 words where checked in getCommand
parseAboutDate input
 | length input == 4 = AboutDate {date = last input}
 | otherwise = Invalid
  
-- first 4 words were checked in getCommand
parseAboutPlace input
 | placeLength >= 1 &&
   length input == 4 + (placeLength) + 1 &&
   last input == "]" = AboutPlace {place = placeString}
 | otherwise = Invalid
 where
  placeLength = length placeName
  placeName = bracketContents (drop 4 input)
  placeString = intercalate " " placeName

inputCommand input = command
 where
  command = getCommand (words input)
  getCommand [] = Invalid
  getCommand ["Quit"] = Quit
  getCommand input
   | length input < 4 = Invalid
   | take 2 input == ["Event", "["] = parseAddEvent input
   | take 4 input == ["Tell", "me", "about", "["] = parseAboutEvent input
   | take 3 input == ["What", "happens", "near"] = parseAboutDate input
   | take 4 input == ["What", "happens", "at", "["] = parseAboutPlace input
   | otherwise = Invalid

-- returns the response string and the updated calendar
handleAddEvent name place date calendar =
 if eventExists name calendar
  then ("Event already exists", calendar)
 else if not (validDate date)
  then ("Bad date", calendar)
 else ("Ok", newCalendar)
  where newCalendar = addEvent name place date calendar
  
-- returns the response string
handleAboutEvent name calendar =
 case searchByName name calendar of
  Nothing -> "I do not know of such event"
  Just event -> eventString
   where
    eventString = "Event [ " ++ name ++ " ] happens at [ " ++ place ++ " ] on " ++ show (date)
    place = getEventPlace event
    date = getEventDate event    

--returns a response string containing line breaks
handleAboutDate date calendar =
 if not (validDate date)
  then "Bad date\n"
 else
  case searchByDate date calendar of
   [] -> "Nothing that i know of\n"
   events -> eventStrings events
    where
     eventStrings events = unlines $ map formulateString events
     formulateString event = "Event [ " ++ name ++ " ] happens on " ++ show (date)
      where
       name = getEventName event
       date = getEventDate event
       
-- returns a response string containing line breaks
handleAboutPlace place calendar =
 case searchByPlace place calendar of
   [] -> "Nothing that i know of\n"
   events -> eventStrings events
    where
     eventStrings events = unlines $ map formulateString events
     formulateString event = "Event [ " ++ name ++ " ] happens at [ " ++ place ++ " ]"
      where
       name = getEventName event
       place = getEventPlace event 
 
eventLoop calendar = do
  input <- getLine
  putStrLn ("> " ++ input)
  let command = inputCommand input
  case command of
   AddEvent name place date -> do
    let (string, newCalendar) = handleAddEvent name place date calendar
    putStrLn string
    eventLoop newCalendar
   AboutEvent name -> do
    let string = handleAboutEvent name calendar
    putStrLn string
    eventLoop calendar
   AboutDate date -> do
    let string = handleAboutDate date calendar
    putStr string
    eventLoop calendar
   AboutPlace place -> do
    let string = handleAboutPlace place calendar
    putStr string
    eventLoop calendar
   Invalid -> do
    putStrLn "I do not understand that"
    eventLoop calendar
   Quit -> do putStrLn "Bye"
   
main = eventLoop emptyCalendar
