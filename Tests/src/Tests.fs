module Tests

open System
open Xunit
open TicTacToe.Application
open TicTacToe.Data
open TicTacToe.Tests.Util

[<Fact>]
let ``My test`` () =
  let connection: MockConnection<Messages.IOMessages> =
    MockConnection [ "H"; "C" ]

  let app = Application connection
  let players = app.choosePlayers ()
  Assert.True(true)
