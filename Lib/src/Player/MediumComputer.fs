module TicTacToe.Player.MediumComputer

open System
open TicTacToe.Data
open TicTacToe.Data.Types

let patternWon (mark: Mark) (board: Board) (pattern: int list): int option =
  let mapBoard = Board.get board

  let markCount: int =
    pattern
    |> List.map mapBoard
    |> List.filter ((=) (Some mark))
    |> List.length

  if markCount = 2 then
    pattern
    |> List.map mapBoard
    |> List.findIndex ((=) None)
    |> Some
  else
    None

let getWinningMoves (mark: Mark) (board: Board): int list =
  Board.winPatterns
  |> Array.toList
  |> List.choose (patternWon mark board)

let getBlockingMoves (mark: Mark): Board -> int list =
  mark |> Mark.other |> getWinningMoves

let trappingMovesMap: int list array =
  let patternsWith (pos: int): int list =
    Board.winPatterns
    |> Array.toList
    |> List.indexed
    |> List.filter (fun (_, pattern) -> List.contains pos pattern)
    |> List.map fst

  { 0 .. 9 }
  |> Seq.map patternsWith
  |> Seq.toArray

let getTrappingMoves (mark: Mark) (board: Board): int list =
  let meetsAll preds x = Seq.forall (fun p -> p x) preds

  let isTrappingPattern (checkPos: int) (pattern: int list): bool =
    pattern
    |> Seq.filter (fun pos -> pos <> checkPos)
    |> Seq.map (Array.get board)
    |> meetsAll [Seq.contains (Some mark); Seq.contains None]

  let getTrapCount (pos: int): int =
    trappingMovesMap[pos]
    |> List.map (Array.get Board.winPatterns)
    |> List.filter (isTrappingPattern pos)
    |> List.length

  { 0 .. 9 }
  |> Seq.filter (Board.canMark board)
  |> Seq.filter (getTrapCount >> (<) 1)
  |> Seq.toList

let private getAvailableMoves (list: int list) (_mark: Mark) (board: Board): int list =
  List.filter (Board.canMark board) list

let getCenterMoves = getAvailableMoves [4]
let getCornerMoves = getAvailableMoves [0; 2; 6; 8]
let getSideMoves = getAvailableMoves [1; 3; 5; 7]

type MoveGetter = Mark -> Board -> int list

let moveGetters: MoveGetter seq = [
    getWinningMoves
    getBlockingMoves
    getTrappingMoves
    getCenterMoves
    getCornerMoves
    getSideMoves
  ]

let getMoves (mark: Mark) (board: Board): int list =
  moveGetters
  |> Seq.map (fun getter -> getter mark board)
  |> Seq.find (fun moves -> moves.Length > 0)


let getMove (moveRNG: Random) (mark: Mark) (board: Board): int =
  let moves = getMoves mark board

  moves[moveRNG.Next moves.Length]
