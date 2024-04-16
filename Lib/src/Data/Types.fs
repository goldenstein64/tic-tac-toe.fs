module TicTacToe.Data.Types

type Mark =
  | X
  | O

type Board = Mark option array
