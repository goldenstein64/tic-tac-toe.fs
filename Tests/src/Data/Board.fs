module TicTacToe.Tests.Data.BoardTests

open Xunit
open TicTacToe.Data
open TicTacToe.Data.Types

module won =
  [<Fact>]
  let ``detects all legal matches`` () =
    let swapMarks c =
      if c = 'X' then 'O'
      elif c = 'O' then 'X'
      else c

    let winPatterns = [ "XXX,,,,,,"; ",,,XXX,,," ]

    for pattern in winPatterns do
      let oPattern = String.map swapMarks pattern

      let xBoard = Board.ofString pattern
      let oBoard = Board.ofString oPattern
      Assert.True(Board.won xBoard Mark.X)
      Assert.True(Board.won oBoard Mark.O)
      Assert.False(Board.won xBoard Mark.O)
      Assert.False(Board.won oBoard Mark.X)

  [<Fact>]
  let ``detects no match`` () =
    let tiePatterns = [ "XXOOOXXXO"; "XXOOOXXOX"; "XXOOXXXOO" ]

    for pattern in tiePatterns do
      let board = Board.ofString pattern
      Assert.False(Board.won board Mark.X)
      Assert.False(Board.won board Mark.O)


module isEmpty =
  [<Fact>]
  let ``detects empty`` () =
    Assert.True(Board.isEmpty (Board.empty ()))

  [<Fact>]
  let ``detects non-empty`` () =
    Assert.False(Board.ofString "XO,XO,XO," |> Board.isEmpty)
    Assert.False(Board.ofString "XXXXXXXX," |> Board.isEmpty)
    Assert.False(Board.ofString ",XXXXXXXX" |> Board.isEmpty)
    Assert.False(Board.ofString "X,,,,,,,," |> Board.isEmpty)
    Assert.False(Board.ofString ",,,,,,,,X" |> Board.isEmpty)

module isFull =
  [<Fact>]
  let ``detects full`` () =
    Assert.True(Board.ofString "XXOOOXXXO" |> Board.isFull)
    Assert.True(Board.ofString "XXOOOXXOX" |> Board.isFull)
    Assert.True(Board.ofString "XXOOXXXOO" |> Board.isFull)

  [<Fact>]
  let ``detects not full`` () =
    Assert.False(Board.ofString "XO,XO,XO," |> Board.isFull)
    Assert.False(Board.ofString "XXXXXXXX," |> Board.isFull)
    Assert.False(Board.ofString ",XXXXXXXX" |> Board.isFull)
    Assert.False(Board.ofString "X,,,,,,,," |> Board.isFull)
    Assert.False(Board.ofString ",,,,,,,,X" |> Board.isFull)

module isMarkedWith =
  [<Fact>]
  let ``false on bad position`` () =
    Assert.False(Board.isMarkedWith (Board.empty ()) None -1)
    Assert.True(Board.isMarkedWith (Board.empty ()) None 0)
    Assert.True(Board.isMarkedWith (Board.empty ()) None 1)
    Assert.True(Board.isMarkedWith (Board.empty ()) None 7)
    Assert.True(Board.isMarkedWith (Board.empty ()) None 8)
    Assert.False(Board.isMarkedWith (Board.empty ()) None 9)

  [<Fact>]
  let ``matches on mark`` () =
    let board = Board.ofString "XO,XO,XO,"

    Assert.True(Board.isMarkedWith board (Some Mark.X) 0)
    Assert.False(Board.isMarkedWith board (Some Mark.O) 0)
    Assert.False(Board.isMarkedWith board None 0)

    Assert.False(Board.isMarkedWith board (Some Mark.X) 1)
    Assert.True(Board.isMarkedWith board (Some Mark.O) 1)
    Assert.False(Board.isMarkedWith board None 1)

    Assert.False(Board.isMarkedWith board (Some Mark.X) 2)
    Assert.False(Board.isMarkedWith board (Some Mark.O) 2)
    Assert.True(Board.isMarkedWith board None 2)

module canMark =
  [<Fact>]
  let ``matches on None`` () =
    let board = Board.ofString "XO,XO,XO,"

    Assert.False(Board.canMark board 0)
    Assert.False(Board.canMark board 1)
    Assert.True(Board.canMark board 2)
    Assert.False(Board.canMark board 3)
    Assert.False(Board.canMark board 4)
    Assert.True(Board.canMark board 5)
    Assert.False(Board.canMark board 6)
    Assert.False(Board.canMark board 7)
    Assert.True(Board.canMark board 8)
