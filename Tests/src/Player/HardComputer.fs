module TicTacToe.Tests.Player.HardComputerTests

open Xunit
open TicTacToe.Player
open TicTacToe.Data
open TicTacToe.Data.Types

module terminal =
  [<Fact>]
  let ``full board returns 0`` () =
    let terminal = Board.ofString "OXXXOOOXX" |> HardComputer.terminal

    Assert.Equal(Some 0, terminal)

  [<Fact>]
  let ``board that X won returns 1`` () =
    let terminal = Board.ofString "X,,XOOX,," |> HardComputer.terminal

    Assert.Equal(Some 1, terminal)

  [<Fact>]
  let ``full board that X won returns 1`` () =
    let terminal = Board.ofString "XXXXOOOXO" |> HardComputer.terminal

    Assert.Equal(Some 1, terminal)

  [<Fact>]
  let ``board that O won returns -1`` () =
    let terminal = Board.ofString "O,,OXXO,X" |> HardComputer.terminal

    Assert.Equal(Some -1, terminal)

  [<Fact>]
  let ``full board that O won returns -1`` () =
    let terminal = Board.ofString "XXOXOXOOX" |> HardComputer.terminal

    Assert.Equal(Some -1, terminal)


module resultOf =
  let RNG = System.Random()

  let generateData (trials: int) : obj array seq =
    let rec generateInitialValues () : Board * int array =
      let initial: Board =
        RNG.GetItems([| Some Mark.X; Some Mark.O; None |], Board.size)

      let emptyIndexes: int array =
        initial
        |> Seq.indexed
        |> Seq.filter (fun (_, m) -> m = None)
        |> Seq.map fst
        |> Array.ofSeq

      if Array.length emptyIndexes <> 0 then
        initial, emptyIndexes
      else
        generateInitialValues ()

    seq {
      for _ in 1..trials do

        let initial, emptyValues = generateInitialValues ()

        Assert.InRange(Array.length emptyValues, 1, Board.size)
        let chosenIndex = emptyValues[RNG.Next(Array.length emptyValues)]

        let expected = Array.copy initial
        let chosenMark = if RNG.Next(2) = 0 then Mark.X else Mark.O
        expected[chosenIndex] <- Some chosenMark

        let results: obj array =
          [| initial; chosenMark; chosenIndex; expected |]

        results
    }

  [<Theory>]
  [<MemberData(nameof generateData, 50)>]
  let ``is calculated correctly``
    (
      initial: Board,
      chosenMark: Mark,
      chosenIndex: int,
      expected: Board
    ) =
    let actual = HardComputer.resultOf initial chosenMark chosenIndex

    Assert.Equal<Board>(expected, actual)
