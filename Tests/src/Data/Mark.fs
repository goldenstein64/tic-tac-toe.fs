module TicTacToe.Tests.Data.MarkTests

open Xunit
open TicTacToe.Data.Types
open TicTacToe.Data

module other =
  [<Fact>]
  let works () =
    Assert.Equal(Mark.O, Mark.other Mark.X)
    Assert.Equal(Mark.X, Mark.other Mark.O)

module ToString =
  [<Fact>]
  let works () =
    Assert.Equal("X", Mark.toString Mark.X)
    Assert.Equal("O", Mark.toString Mark.O)
