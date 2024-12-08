module TicTacToe.Data.Messages

open TicTacToe.Data.Types

type Message =
  // Application messages
  | MSG_PromptPlayer of Mark
  | MSG_PromptComputer of Mark
  | MSG_Board of Board
  | MSG_PlayerWon of Mark
  | MSG_Tied

  | ERR_InvalidPlayer of string
  | ERR_InvalidComputer of string

  // Human messages
  | MSG_PromptMove of Mark

  | ERR_NotANumber of string
  | ERR_OutOfRange of string
  | ERR_Occupied of int

type Connection<'t when 't: comparison> =
  abstract print: 't -> unit
  abstract prompt: 't -> string

type Connection = Connection<Message>
