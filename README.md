# Event calendar
This is a simplified calendar, implemented for the **COMP.CS.130 Functional Programming** course at Tampere University in 2026. The program code is written entirely by me.  
  
The calendar contains events with a name, place and date. Events can be added to the calendar, and queries can be done using an event name, place or date.  
## Program inputs
### Event [ _name of event_ ] happens at [ _place of event_ ] on _date_  
Adds an event to the calendar, unless an event with the given name already exists or the date is invalid.  
The event and place names (that may contains spaces) are given inside square brackets, which are separated on both sides by spaces. The format of the date is YYYY-MM-DD:  
`Event [ Event X ] happens at [ Place Y ] on 2019-10-08`
### Tell me about [ _name of event_ ]  
Prints the information about the asked event.  
### What happens near _date_  
Prints all events happening within a week of the given date, unless the date is invalid.    
### What happens at [ _place_ ]  
Prints all events happening at the given place.  
### Quit  
Exits the program. Capital Q is required.  
## Running the program
**Prerequisites**  
- ghc, including ghci

**Build and run**  
- Clone the repository  
- In the repository folder, run
```
ghci  
:load calendar-main.hs  
main
```
and you will enter the program's event loop.
