module TicTacToe.App

open System
open TicTacToe.Data
open TicTacToe.Data.Types
open TicTacToe.Player

type Player = Mark -> Board -> int

type PlayerType =
  | Human
  | EasyComputer
  | MediumComputer
  | HardComputer

type App = { conn: Messages.Connection }

let createPlayer (app: App) (playerType: PlayerType) : Player =
  match playerType with
  | Human -> Human.getMove app.conn
  | EasyComputer -> EasyComputer.getMove (Random())
  | MediumComputer -> MediumComputer.getMove (Random())
  | HardComputer -> HardComputer.getMove (Random())

let chooseComputerOnce (app: App) (mark: Mark) : PlayerType option =
  match app.conn.prompt Messages.MSG_PromptComputer [| mark |] with
  | "E" -> Some EasyComputer
  | "M" -> Some MediumComputer
  | "H" -> Some HardComputer
  | _ ->
    do app.conn.print Messages.ERR_InvalidComputer Array.empty
    None

let rec playGameHelper
  (app: App)
  (board: Board)
  (players: seq<Mark * Player>)
  : Mark option =
  let mark, player = Seq.head players
  let move = player mark board
  board[move] <- Some mark
  do app.conn.print Messages.MSG_Board [| Board.toString board |]

  if Board.won board mark then Some mark
  elif Board.isFull board then None
  else playGameHelper app board (Seq.tail players)

let choosePlayerOnce (app: App) (mark: Mark) : PlayerType option =
  match app.conn.prompt Messages.MSG_PromptPlayer [| mark |] with
  | "H" -> Some Human
  | "C" -> chooseComputerOnce app mark
  | _ ->
    do app.conn.print Messages.ERR_InvalidPlayer Array.empty
    None

let rec choosePlayer (app: App) (mark: Mark) : PlayerType =
  match choosePlayerOnce app mark with
  | Some playerType -> playerType
  | None -> choosePlayer app mark

let choosePlayers (app: App) : seq<Mark * Player> =
  let players =
    Mark.all
    |> Seq.map (choosePlayer app >> createPlayer app)
    |> Seq.zip Mark.all
    |> List.ofSeq

  seq {
    while true do
      yield! players
  }

let playGame
  (app: App)
  (board: Board)
  (players: seq<Mark * Player>)
  : Mark option =
  do app.conn.print Messages.MSG_Board [| Board.toString board |]
  playGameHelper app board players

let displayWinner (app: App) (maybeMark: Mark option) : unit =
  match maybeMark with
  | None -> do app.conn.print Messages.MSG_Tied Array.empty
  | Some mark -> do app.conn.print Messages.MSG_PlayerWon [| mark |]
