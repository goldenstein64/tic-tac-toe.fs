module TicTacToe.Player.Human

open TicTacToe.Data
open TicTacToe.Data.Types

let getMoveOnce
  (conn: Messages.Connection)
  (mark: Mark)
  (board: Board)
  : Result<int, Messages.IOMessages> =
  let moveStr = conn.prompt Messages.MSG_PromptMove [| mark |]

  try
    let move = int moveStr - 1

    if move < 0 || move >= Board.size then
      Error Messages.ERR_OutOfRange
    elif Option.isSome board[move] then
      Error Messages.ERR_Occupied
    else
      Ok move
  with
  | :? System.FormatException -> Error Messages.ERR_NotANumber
  | :? System.OverflowException -> Error Messages.ERR_OutOfRange

let rec getMove (conn: Messages.Connection) (mark: Mark) (board: Board) : int =
  match getMoveOnce conn mark board with
  | Ok move -> move
  | Error msg ->
    do conn.print msg Array.empty
    getMove conn mark board
