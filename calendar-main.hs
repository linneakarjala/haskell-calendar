eventLoop =
 do
  input <- getLine
  putStrLn ("> " ++ input)
  if input == "Quit"
   then do putStrLn "Bye"
   else do eventLoop
   
main = eventLoop
