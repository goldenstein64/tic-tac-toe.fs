module TicTacToe.Application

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


type Application(conn: Messages.Connection) =
  let createPlayer (playerType: PlayerType) : Player =
    match playerType with
    | Human -> Human.getMove conn
    | EasyComputer -> EasyComputer.getMove (Random())
    | MediumComputer -> MediumComputer.getMove (Random())
    | HardComputer -> HardComputer.getMove (Random())

  let chooseComputerOnce (mark: Mark) : PlayerType option =
    match conn.prompt Messages.MSG_PromptComputer [| mark |] with
    | "E" -> Some EasyComputer
    | "M" -> Some MediumComputer
    | "H" -> Some HardComputer
    | _ ->
      do conn.print Messages.ERR_InvalidComputer Array.empty
      None

  let rec playGameHelper
    (board: Board)
    (players: seq<Mark * Player>)
    : Mark option =
    let mark, player = Seq.head players
    let move = player mark board
    board[move] <- Some mark
    do conn.print Messages.MSG_Board [| Board.toString board |]

    if Board.won board mark then Some mark
    elif Board.isFull board then None
    else playGameHelper board (Seq.tail players)

  member this.choosePlayerOnce(mark: Mark) : PlayerType option =
    match conn.prompt Messages.MSG_PromptPlayer [| mark |] with
    | "H" -> Some Human
    | "C" -> chooseComputerOnce mark
    | _ ->
      do conn.print Messages.ERR_InvalidPlayer Array.empty
      None

  member this.choosePlayer(mark: Mark) : PlayerType =
    match this.choosePlayerOnce mark with
    | Some playerType -> playerType
    | None -> this.choosePlayer mark

  member this.choosePlayers() : seq<Mark * Player> =
    let players =
      Mark.all
      |> Seq.map (this.choosePlayer >> createPlayer)
      |> Seq.zip Mark.all
      |> List.ofSeq

    seq {
      while true do
        yield! players
    }

  member this.playGame
    (board: Board)
    (players: seq<Mark * Player>)
    : Mark option =
    do conn.print Messages.MSG_Board [| Board.toString board |]
    playGameHelper board players

  member this.displayWinner(maybeMark: Mark option) : unit =
    match maybeMark with
    | None -> do conn.print Messages.MSG_Tied Array.empty
    | Some mark -> do conn.print Messages.MSG_PlayerWon [| mark |]
