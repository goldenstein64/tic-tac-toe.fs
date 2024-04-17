module TicTacToe.Application

open System
open TicTacToe.Data
open TicTacToe.Data.Types
open TicTacToe.Player

type Player = Mark -> Board -> int

type GameResult =
  | Winner of Mark
  | Tie
  | Continue

type Application(conn: Messages.Connection) =
  let rec playGameHelper
    (board: Board)
    (players: list<Mark * Player>)
    : GameResult =
    match players with
    | [] -> Continue
    | (mark, player) :: rest ->
      let move = player mark board
      board[move] <- Some mark
      do conn.print Messages.MSG_Board [| Board.toString board |]

      if Board.won board mark then Winner mark
      elif Board.isFull board then Tie
      else playGameHelper board rest

  let chooseComputerOnce (mark: Mark) : Player option =
    match conn.prompt Messages.MSG_ChooseComputer [| mark |] with
    | "E" -> Some <| EasyComputer.getMove (Random())
    | "M" -> Some <| MediumComputer.getMove (Random())
    | "H" -> Some <| HardComputer.getMove (Random())
    | _ ->
      do conn.print Messages.ERR_InvalidComputer Array.empty
      None

  let choosePlayerOnce (mark: Mark) : Player option =
    match conn.prompt Messages.MSG_ChoosePlayer [| mark |] with
    | "H" -> Human.getMove conn |> Some
    | "C" -> chooseComputerOnce mark
    | _ ->
      do conn.print Messages.ERR_InvalidPlayer Array.empty
      None

  member this.choosePlayer(mark: Mark) : Player =
    match choosePlayerOnce mark with
    | Some player -> player
    | None -> this.choosePlayer mark

  member this.choosePlayers() : list<Mark * Player> =
    List.zip Mark.all (List.map this.choosePlayer Mark.all)

  member this.playGame
    (board: Board)
    (players: list<Mark * Player>)
    : Mark option =
    match playGameHelper board players with
    | Continue -> this.playGame board players
    | Tie -> None
    | Winner mark -> Some mark

  member this.displayWinner(maybeMark: Mark option) : unit =
    match maybeMark with
    | None -> do conn.print Messages.MSG_Tied Array.empty
    | Some mark -> do conn.print Messages.MSG_PlayerWon [| mark |]
