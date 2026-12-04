import Data.Time.Calendar

data InputCommand =
 AddEvent | AboutEvent | AboutDate | AboutPlace | Invalid | Quit deriving (Show, Eq)

-- gets a list beginning after left bracket
-- returns elements before right bracket
bracketContents list = takeWhile (/= "]") list

-- first 4 words where checked in getCommand
parseAboutEvent input
 | eventLength >= 1 &&
   length input == 4 + (eventLength) + 1 &&
   last input == "]" = AboutEvent
 | otherwise = Invalid
 where
  eventLength = length eventName
  eventName = bracketContents (drop 4 input)
  
-- first 3 words where checked in getCommand
parseAboutDate input
 | length input == 4 = AboutDate
 | otherwise = Invalid
  
-- first 4 words were checked in getCommand
parseAboutPlace input
 | placeLength >= 1 &&
   length input == 4 + (placeLength) + 1 &&
   last input == "]" = AboutPlace
 | otherwise = Invalid
 where
  placeLength = length placeName
  placeName = bracketContents (drop 4 input)

inputCommand input = command
 where
  command = getCommand (words input)
  getCommand [] = Invalid
  getCommand ["Quit"] = Quit
  getCommand input
   | length input < 4 = Invalid
   -- | head input == "Event" = parseAddEvent input
   | take 4 input == ["Tell", "me", "about", "["] = parseAboutEvent input
   | take 3 input == ["What", "happens", "near"] = parseAboutDate input
   | take 4 input == ["What", "happens", "at", "["] = parseAboutPlace input
   | otherwise = Invalid

eventLoop =
 do
  input <- getLine
  putStrLn ("> " ++ input)
  let command = inputCommand input
  if command == Quit
   then do putStrLn "Bye"
   else do
    putStrLn (show command)
    eventLoop
   
main = eventLoop
