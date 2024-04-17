module TicTacToe.Data.Messages

type IOMessages =
  // Application messages
  | MSG_PromptPlayer
  | MSG_PromptComputer
  | MSG_Board
  | MSG_PlayerWon
  | MSG_Tied

  | ERR_InvalidPlayer
  | ERR_InvalidComputer

  // Human messages
  | MSG_PromptMove

  | ERR_NotANumber
  | ERR_OutOfRange
  | ERR_Occupied

type Connection<'t when 't: comparison> =
  abstract print: 't -> obj array -> unit
  abstract prompt: 't -> obj array -> string

type Connection = Connection<IOMessages>
