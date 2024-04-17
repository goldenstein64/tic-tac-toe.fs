module TicTacToe.Application

open System
open TicTacToe.Data
open TicTacToe.Data.Types
open TicTacToe.Player

type Player = Mark -> Board -> int

type Application(conn: Messages.Connection) =
  let chooseComputerOnce (mark: Mark) : Player option =
    match conn.prompt Messages.MSG_PromptComputer [| mark |] with
    | "E" -> Some <| EasyComputer.getMove (Random())
    | "M" -> Some <| MediumComputer.getMove (Random())
    | "H" -> Some <| HardComputer.getMove (Random())
    | _ ->
      do conn.print Messages.ERR_InvalidComputer Array.empty
      None

  let choosePlayerOnce (mark: Mark) : Player option =
    match conn.prompt Messages.MSG_PromptPlayer [| mark |] with
    | "H" -> Human.getMove conn |> Some
    | "C" -> chooseComputerOnce mark
    | _ ->
      do conn.print Messages.ERR_InvalidPlayer Array.empty
      None

  member this.choosePlayer(mark: Mark) : Player =
    match choosePlayerOnce mark with
    | Some player -> player
    | None -> this.choosePlayer mark

  member this.choosePlayers() : seq<Mark * Player> =
    let players = Mark.all |> Seq.map this.choosePlayer |> Seq.zip Mark.all

    seq {
      while true do
        yield! players
    }

  member this.playGame
    (board: Board)
    (players: seq<Mark * Player>)
    : Mark option =
    let mark, player = Seq.head players
    let move = player mark board
    board[move] <- Some mark
    do conn.print Messages.MSG_Board [| Board.toString board |]

    if Board.won board mark then Some mark
    elif Board.isFull board then None
    else this.playGame board (Seq.tail players)

  member this.displayWinner(maybeMark: Mark option) : unit =
    match maybeMark with
    | None -> do conn.print Messages.MSG_Tied Array.empty
    | Some mark -> do conn.print Messages.MSG_PlayerWon [| mark |]
