module Tests

open System
open Xunit
open TicTacToe
open TicTacToe.Data
open TicTacToe.Tests.Util

[<Fact>]
let ``My test`` () =
  let connection: MockConnection<Messages.IOMessages> = MockConnection ["H"; "C"]
  let players = choosePlayers connection
  Assert.True(true)
