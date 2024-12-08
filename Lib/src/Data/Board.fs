module TicTacToe.Data.Board

open TicTacToe.Data.Types

let empty () : Board =
  [| None; None; None; None; None; None; None; None; None |]

let size = 9

let winPatterns: int list array =
  [| [ 0; 1; 2 ]
     [ 3; 4; 5 ]
     [ 6; 7; 8 ]
     [ 0; 3; 6 ]
     [ 1; 4; 7 ]
     [ 2; 5; 8 ]
     [ 0; 4; 8 ]
     [ 2; 4; 6 ] |]

let ofString (pattern: string) : Board =
  let charToMark (c: char) : Mark option =
    match c with
    | 'X' -> Some Mark.X
    | 'O' -> Some Mark.O
    | _ -> None

  pattern |> Seq.take size |> Seq.map charToMark |> Array.ofSeq

let rec isFull (board: Board) = Array.forall (Option.isSome) board

let rec isEmpty (board: Board) = Array.forall (Option.isNone) board

let copy: Board -> Board = Array.copy

let isMarkedWith (board: Board) (mark: Mark option) (pos: int) : bool =
  pos >= 0 && pos < size && board[pos] = mark

let canMark (board: Board) : int -> bool = isMarkedWith board None

let won (board: Board) (mark: Mark) : bool =
  let patternWon pattern =
    pattern
    |> List.map (Array.get board)
    |> List.forall (fun e -> e.IsSome && e.Value = mark)

  Array.exists patternWon winPatterns

let ended (board: Board) (mark: Mark) : EndedResult option =
  if won board mark then Some { winner = Some mark }
  else if isFull board then Some { winner = None }
  else None

let get (board: Board) (i: int) : Mark option = board[i]

let toString (board: Board) : string =
  let intersperse (sep: 't) (values: 't seq) : 't seq =
    seq {
      yield Seq.head values

      for v in Seq.skip 1 values do
        yield sep
        yield v
    }

  let strMaybeMark (index: int, maybeMark: Mark option) : string =
    match maybeMark with
    | Some mark -> Mark.toString mark
    | None -> string (index + 1)

  let strRow (row: (int * Mark option) array) : string =
    row
    |> Seq.map strMaybeMark
    |> intersperse " | "
    |> fun value ->
        seq {
          yield " "
          yield! value
          yield " "
        }
    |> String.concat ""

  board
  |> Seq.indexed
  |> Seq.chunkBySize 3
  |> Seq.map strRow
  |> intersperse "-----------"
  |> String.concat "\n"
