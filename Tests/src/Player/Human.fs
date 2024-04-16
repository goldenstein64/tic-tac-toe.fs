module TicTacToe.Tests.Player.HumanTests

open Xunit
open TicTacToe.Player
open TicTacToe.Data
open TicTacToe.Data.Types
open TicTacToe.Tests.Util

module getMoveOnce =
  [<Fact>]
  let ``asks IO for a move`` () =
    let board = Board.empty
    let conn = MockConnection [ "2" ]

    let move = Human.getMoveOnce conn Mark.X board
    Assert.Equal([| Messages.MSG_PromptMove |], conn.outputs)
    Assert.Equal(Ok 1, move)

  [<Fact>]
  let ``prints position is occupied`` () =
    let board = Board.ofString ",XO,,,,,,"
    let conn = MockConnection [ "3" ]

    let move = Human.getMoveOnce conn Mark.X board

    Assert.Equal([| Messages.MSG_PromptMove |], conn.outputs)
    Assert.Equal(Error Messages.ERR_Occupied, move)

  [<Fact>]
  let ``prints position out of range`` () =
    let board = Board.empty
    let conn = MockConnection [ "0" ]

    let move = Human.getMoveOnce conn Mark.X board

    Assert.Equal([| Messages.MSG_PromptMove |], conn.outputs)
    Assert.Equal(Error Messages.ERR_OutOfRange, move)

  [<Fact>]
  let ``prints out of range on huge int`` () =
    let board = Board.empty
    let conn = MockConnection [ "9999999999999999999999999999999" ]

    let move = Human.getMoveOnce conn Mark.X board

    Assert.Equal([| Messages.MSG_PromptMove |], conn.outputs)
    Assert.Equal(Error Messages.ERR_OutOfRange, move)

  [<Fact>]
  let ``prints NaN on non-int`` () =
    let board = Board.empty
    let conn = MockConnection [ "@" ]

    let move = Human.getMoveOnce conn Mark.X board

    Assert.Equal([| Messages.MSG_PromptMove |], conn.outputs)
    Assert.Equal(Error Messages.ERR_NotANumber, move)
