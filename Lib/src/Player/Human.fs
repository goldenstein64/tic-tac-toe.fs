module TicTacToe.Player.Human

open TicTacToe.Data
open TicTacToe.Data.Types

let getMoveOnce
  (conn: Messages.Connection)
  (mark: Mark)
  (board: Board)
  : Result<int, Messages.Message> =
  let moveStr = conn.prompt (Messages.MSG_PromptMove mark)

  try
    let move = int moveStr - 1

    if move < 0 || move >= Board.size then
      Error(Messages.ERR_OutOfRange(string (move + 1)))
    elif Option.isSome board[move] then
      Error(Messages.ERR_Occupied(move + 1))
    else
      Ok move
  with
  | :? System.FormatException -> Error(Messages.ERR_NotANumber moveStr)
  | :? System.OverflowException -> Error(Messages.ERR_OutOfRange moveStr)

let rec getMove (conn: Messages.Connection) (mark: Mark) (board: Board) : int =
  match getMoveOnce conn mark board with
  | Ok move -> move
  | Error msg ->
    do conn.print msg
    getMove conn mark board
