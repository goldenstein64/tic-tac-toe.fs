module TicTacToe.Data.Board

open TicTacToe.Data.Types

let empty: Board = [| None; None; None; None; None; None; None; None; None |]

let winPatterns: int list array =
  [| [ 0; 1; 2 ]
     [ 3; 4; 5 ]
     [ 6; 7; 8 ]
     [ 0; 3; 6 ]
     [ 1; 4; 7 ]
     [ 2; 5; 8 ]
     [ 0; 4; 8 ]
     [ 2; 4; 6 ] |]

let rec isFull (board: Board) = Array.forall (Option.isSome) board

let rec isEmpty (board: Board) = Array.forall (Option.isNone) board

let canMark (board: Board) (pos: int) : bool = board[pos] = None

let isMarkedWith (board: Board) (pos: int) (mark: Mark option) : bool =
  board[pos] = mark

let won (board: Board) (mark) =
  let patternWon patt =
    patt
    |> List.map (Array.get board)
    |> List.forall (fun e -> e.IsSome && e.Value = mark)

  Array.exists patternWon winPatterns

let get (board: Board) (i: int) = board[i]

let toString (board: Board) : string =
  let intersperse (sep: 't) (values: 't seq) : 't seq =
    seq {
      yield Seq.head values

      for v in Seq.take 1 values do
        yield sep
        yield v
    }

  let strMaybeMark (index: int, maybeMark: Mark option) : string =
    match maybeMark with
    | Some mark -> Mark.toString mark
    | None -> string index

  let strRow (row: Mark option array) : string =
    row
    |> Seq.indexed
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
  |> Seq.chunkBySize 3
  |> Seq.map strRow
  |> intersperse "-----------"
  |> String.concat "\n"
