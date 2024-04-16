module TicTacToe.Player.HardComputer

open TicTacToe.Data
open TicTacToe.Data.Types
open System

let controls (mark: Mark) : int =
  match mark with
  | Mark.X -> -1
  | Mark.O -> 1

let reconcilers (mark: Mark) : (int -> int -> int) =
  match mark with
  | Mark.X -> max
  | Mark.O -> min

type Symmetry = { equalities: int seq; image: int seq }

let item (ls: 'a list) (i: int) : 'a = ls[i]

let symmetricActions (board: Board) : int seq option =
  let equalities: (int * int) list =
    [ (0, 2)
      (3, 5)
      (6, 8)
      (0, 6)
      (1, 7)
      (2, 8)
      (1, 3)
      (2, 6)
      (5, 7)
      (3, 7)
      (0, 8)
      (1, 5) ]

  let symmetries: Symmetry seq =
    [ { equalities = [ 0; 1; 2; 6; 7; 8 ]
        image = [ 0; 1; 4 ] }
      { equalities = [ 1; 4; 7; 10 ]
        image = [ 0; 1; 2; 3; 4 ] }
      { equalities = [ 0; 1; 2 ]
        image = [ 0; 1; 3; 4; 6; 7 ] }
      { equalities = [ 3; 4; 5 ]
        image = [ 0; 1; 2; 3; 4; 5 ] }
      { equalities = [ 6; 7; 8 ]
        image = [ 0; 1; 2; 3; 4; 6 ] }
      { equalities = [ 9; 10; 11 ]
        image = [ 0; 1; 2; 4; 5; 8 ] } ]

  let symmetryMatches (equalSet: (int * int) Set) (symmetry: int seq) : bool =
    symmetry |> Seq.map (item equalities) |> Seq.forall equalSet.Contains

  let filterImage (board: Board) (image: int seq) : int seq =
    Seq.filter (Board.canMark board) image

  let getEqualitySet (board: Board) : (int * int) list =
    List.filter (fun (a, b) -> board[a] = board[b]) equalities

  let equalitySet = board |> getEqualitySet |> Set.ofList

  symmetries
  |> Seq.filter (fun sym -> symmetryMatches equalitySet sym.equalities)
  |> Seq.map (fun sym -> filterImage board sym.image)
  |> Seq.tryHead

let simpleActions (board: Board) : int seq =
  Seq.filter (Board.canMark board) { 0 .. Board.size }

let actions (board: Board) : int seq =
  Seq.pick ((|>) board) [ symmetricActions; Some << simpleActions ]

let resultOf (board: Board) (mark: Mark) (action: int) : Board =
  let newBoard: Board = Array.copy board
  newBoard[action] <- Some mark
  newBoard

let terminal (board: Board) : int option =
  if Board.won board Mark.X then Some 1
  elif Board.won board Mark.O then Some -1
  elif Board.isFull board then Some 0
  else None

let rec judgeNonTerminal (mark: Mark) (board: Board) : int =
  let control = controls mark
  let reconcile = reconcilers mark
  let otherMark = Mark.other mark

  let reconcileFolder (value: int) (newBoard: Board) : int =
    reconcile value (judge otherMark newBoard)

  board
  |> actions
  |> Seq.map (resultOf board mark)
  |> Seq.fold reconcileFolder control

and judge (mark: Mark) (board: Board) : int =
  match terminal board with
  | Some value -> value
  | None -> judgeNonTerminal mark board

let getMoves (mark: Mark) (board: Board) : int list =
  let control = controls mark
  let reconcile = reconcilers mark
  let otherMark = Mark.other mark

  let allActions = simpleActions board

  let scores = allActions |> Seq.map (resultOf board mark >> judge otherMark)

  let bestScore = Seq.fold reconcile control scores

  scores
  |> Seq.zip allActions
  |> Seq.filter (snd >> (=) bestScore)
  |> Seq.map fst
  |> Seq.toList

let getMove (moveRNG: Random) (mark: Mark) (board: Board) : int =
  if Board.isEmpty board then
    moveRNG.Next Board.size
  else
    let moves = getMoves mark board

    moves[moveRNG.Next moves.Length]
