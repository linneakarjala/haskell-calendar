import Data.Time.Calendar

data InputCommand =
 AddEvent | AboutEvent | AboutDate | AboutPlace | Invalid | Quit deriving (Show, Eq)

-- gets a list beginning after left bracket
-- returns elements before right bracket
bracketContents list = takeWhile (/= "]") list

-- first 4 words where checked in getCommand
parseAboutEvent input
 | bracketLength >= 1 &&
   length input == 4 + (bracketLength) + 1 &&
   last input == "]" = AboutEvent
 | otherwise = Invalid
 where
  bracketLength = length brackets
  brackets = bracketContents (drop 4 input)
  
-- first 4 words were checked in getCommand
parseAboutPlace input
 | bracketLength >= 1 &&
   length input == 4 + (bracketLength) + 1 &&
   last input == "]" = AboutPlace
 | otherwise = Invalid
 where
  bracketLength = length brackets
  brackets = bracketContents (drop 4 input)
  
-- first 3 words where checked in getCommand
parseAboutDate input
 | length input == 4 = AboutDate
 | otherwise = Invalid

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
