open System
open TicTacToe.Application
open TicTacToe.Data
open TicTacToe.Data.Types

let format<'t when 't: comparison>
  (map: Map<'t, string>)
  (message: 't)
  (args: obj array)
  : string =
  String.Format(Map.find message map, args)

let print<'t when 't: comparison>
  (map: Map<'t, string>)
  (message: 't)
  (args: obj array)
  : unit =
  do Console.WriteLine(format map message args)

let prompt<'t when 't: comparison>
  (map: Map<'t, string>)
  (message: 't)
  (args: obj array)
  : string =
  do Console.Write(format map message args)
  Console.ReadLine()

let consoleConnection<'t when 't: comparison>
  (map: Map<'t, string>)
  : Messages.Connection<'t> =
  { print = print map
    prompt = prompt map }

let messages =
  Map
    [ (Messages.MSG_ChoosePlayer, "Is Player {0} a human or computer? [H/C]: ")
      (Messages.MSG_ChooseComputer, "What difficulty is Computer {0}? [E/M/H]: ")
      (Messages.MSG_Board, "{0}")
      (Messages.MSG_PlayerWon, "Player {0} won!")
      (Messages.MSG_Tied, "There was a tie!")
      (Messages.ERR_InvalidPlayer, "This is not a valid player!")
      (Messages.ERR_InvalidComputer, "This is not a valid computer!")

      (Messages.MSG_PromptMove, "Pick a move, Player {0} [1-9]: ")
      (Messages.ERR_NotANumber, "This is not a number!")
      (Messages.ERR_OutOfRange, "This number is not in the range of 0-9!")
      (Messages.ERR_Occupied, "This position on the board is occupied!") ]

let connection = consoleConnection messages

let app = Application connection

app.choosePlayers () |> app.playGame Board.empty |> app.displayWinner
