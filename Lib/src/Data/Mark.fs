module TicTacToe.Data.Mark

open TicTacToe.Data.Types

let other mark =
  match mark with
    | X -> O
    | O -> X

let all = [X; O]

let toString mark =
  match mark with
  | X -> "X"
  | O -> "O"
