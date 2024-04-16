module TicTacToe.Player.EasyComputer

open System
open TicTacToe.Data.Types
open TicTacToe.Data

let getMove (moveRNG: Random) (_mark: Mark) (board: Board) : int =
  let validPositions =
    { 0 .. Board.size } |> Seq.filter (Board.canMark board) |> Seq.toArray

  validPositions[moveRNG.Next validPositions.Length]
