module TicTacToe.Tests.Player.CommonTactics

open Xunit
open TicTacToe.Data
open TicTacToe.Data.Types
open TicTacToe.Player
open System.Reflection
open System

type Player = Mark -> Board -> int

let generateComputers () : obj array seq =
  seq {
    [| "MediumComputer" :> obj; MediumComputer.getMove (System.Random()) |]
    [| "HardComputer" :> obj; HardComputer.getMove (System.Random()) |]
  }

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects X winning move`` (_, getMove: Player) =
  (*
     0 | X | X
    ---|---|---
     3 | O | O
    ---|---|---
     6 | 7 | 8
  *)
  let board = Board.ofString ",XX,OO,,,"

  let move = getMove Mark.X board

  Assert.Equal(0, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects O winning move`` (_, getMove: Player) =
  (*
     0 | O | O
		---|---|---
		 3 | X | X
		---|---|---
		 6 | 7 | X
  *)
  let board = Board.ofString ",OO,XX,,X"

  let move = getMove Mark.O board

  Assert.Equal(0, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects X blocking move`` (_, getMove: Player) =
  (*
     O | 1 | 2
		---|---|---
		 O | 4 | X
		---|---|---
		 6 | X | 8
  *)
  let board = Board.ofString "O,,O,X,X,"

  let move = getMove Mark.X board

  Assert.Equal(6, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects O blocking move`` (_, getMove: Player) =
  (*
     0 | O | 2
		---|---|---
		 X | 4 | 5
		---|---|---
		 X | X | O
  *)
  let board = Board.ofString ",O,X,,XXO"

  let move = getMove Mark.O board

  Assert.Equal(0, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects X trapping move`` (_, getMove: Player) =
  (*
     0 | X | 2
		---|---|---
		 O | 4 | X
		---|---|---
		 6 | O | 8
  *)
  let board = Board.ofString ",X,O,X,O,"

  let move = getMove Mark.X board

  Assert.Equal(2, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``detects O trapping move`` (_, getMove: Player) =
  (*
     0 | X | 2
    ---|---|---
     O | X | X
    ---|---|---
     6 | O | 8
  *)
  let board = Board.ofString ",X,OXX,O,"

  let move = getMove Mark.O board

  Assert.Equal(6, move)

[<Theory>]
[<MemberData(nameof generateComputers)>]
let ``matches ,XXXOOOX,`` (_, getMove: Player) =
  (*
     0 | X | X
    ---|---|---
     X | O | O
    ---|---|---
     O | X | 8
  *)
  let board = Board.ofString ",XXXOOOX,"

  let move = getMove Mark.O board

  Assert.Equal(0, move)
