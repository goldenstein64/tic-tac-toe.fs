module TicTacToeConsole.ConsoleConnection

open System
open TicTacToe.Data.Messages
open TicTacToe.Data

type ConsoleConnection() =
  let format (message: Message) : string =
    match message with
    | MSG_PromptPlayer mark -> $"Is Player {mark} a human or computer? [H/C]: "
    | MSG_PromptComputer mark ->
      $"What difficulty is Computer {mark}? [E/M/H]: "
    | MSG_Board board -> $"{Board.toString board}"
    | MSG_PlayerWon mark -> $"Player {mark} won!"
    | MSG_Tied -> $"There was a tie!"
    | ERR_InvalidPlayer input -> $"'{input}' is not a valid player!"
    | ERR_InvalidComputer input -> $"'{input}' is not a valid computer!"
    | MSG_PromptMove mark -> $"Pick a move, Player {mark} [1-9]: "
    | ERR_NotANumber input -> $"'{input}' is not a number!"
    | ERR_OutOfRange input -> $"'{input}' is not in the range of 0-9!"
    | ERR_Occupied choice -> $"Slot {choice} is occupied!"

  member this.print = (this :> Connection).print
  member this.prompt = (this :> Connection).prompt

  interface Connection with
    member this.print(message: Message) : unit =
      do Console.WriteLine(format message)

    member this.prompt(message: Message) : string =
      do Console.Write(format message)
      Console.ReadLine()
