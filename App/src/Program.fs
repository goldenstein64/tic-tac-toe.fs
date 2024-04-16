open System
open TicTacToe.Application
open TicTacToe.Data
open TicTacToe.Data.Messages

type ConsoleConnection<'t when 't: comparison>(map: Map<'t, string>) =
  member this.format (message: 't) (args: obj array) : string =
    String.Format(Map.find message map, args)

  member this.print = (this :> Connection<'t>).print
  member this.prompt = (this :> Connection<'t>).prompt

  interface Connection<'t> with
    member this.print (message: 't) (args: obj array) : unit =
      do Console.WriteLine(this.format message args)

    member this.prompt (message: 't) (args: obj array) : string =
      do Console.Write(this.format message args)
      Console.ReadLine()

let messages =
  Map
    [ (MSG_ChoosePlayer, "Is Player {0} a human or computer? [H/C]: ")
      (MSG_ChooseComputer, "What difficulty is Computer {0}? [E/M/H]: ")
      (MSG_Board, "{0}")
      (MSG_PlayerWon, "Player {0} won!")
      (MSG_Tied, "There was a tie!")
      (ERR_InvalidPlayer, "This is not a valid player!")
      (ERR_InvalidComputer, "This is not a valid computer!")

      (MSG_PromptMove, "Pick a move, Player {0} [1-9]: ")
      (ERR_NotANumber, "This is not a number!")
      (ERR_OutOfRange, "This number is not in the range of 0-9!")
      (ERR_Occupied, "This position on the board is occupied!") ]

let connection = ConsoleConnection messages

let app = Application connection

app.choosePlayers () |> app.playGame Board.empty |> app.displayWinner
