module TicTacToe.Player.EasyComputer

open System
open TicTacToe.Data.Types
open TicTacToe.Data

let getMove (moveRNG: Random) (_mark: Mark) (board: Board): int =
  let validPositions =
    { 0 .. 9 }
    |> Seq.map (Board.get board)
    |> Seq.indexed
    |> Seq.filter (fun (i, b) -> b = None)
    |> Seq.map fst
    |> Seq.toArray

  validPositions[moveRNG.Next validPositions.Length]
