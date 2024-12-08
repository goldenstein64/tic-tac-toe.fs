module TicTacToe.Tests.AppTests

open Xunit
open System
open TicTacToe.App
open TicTacToe.Tests.Util
open TicTacToe.Data.Types
open TicTacToe.Data.Messages
open TicTacToe.Data
open TicTacToe.Player

module choosePlayerOnce =
  [<Fact>]
  let ``returns computer on CH`` () =
    let conn = MockConnection [ "C"; "H" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X; MSG_PromptComputer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Some HardComputer, chosenPlayer)

  [<Fact>]
  let ``returns computer on CM`` () =
    let conn = MockConnection [ "C"; "M" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X; MSG_PromptComputer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Some MediumComputer, chosenPlayer)

  [<Fact>]
  let ``returns computer on CE`` () =
    let conn = MockConnection [ "C"; "E" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X; MSG_PromptComputer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Some EasyComputer, chosenPlayer)

  [<Fact>]
  let ``returns human on H`` () =
    let conn = MockConnection [ "H" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Some Human, chosenPlayer)

  [<Fact>]
  let ``returns none on invalid computer`` () =
    let conn = MockConnection [ "C"; "@" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X
        MSG_PromptComputer Mark.X
        ERR_InvalidComputer "@" ],
      List.rev conn.outputs
    )

    Assert.Equal(None, chosenPlayer)

  [<Fact>]
  let ``returns none on invalid player`` () =
    let conn = MockConnection [ "@" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayerOnce app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X; ERR_InvalidPlayer "@" ],
      List.rev conn.outputs
    )

    Assert.Equal(None, chosenPlayer)


module choosePlayer =
  [<Fact>]
  let ``retries on invalid player`` () =
    let conn = MockConnection [ "#"; "H" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayer app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X
        ERR_InvalidPlayer "#"
        MSG_PromptPlayer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Human, chosenPlayer)

  [<Fact>]
  let ``retries on invalid computer`` () =
    let conn = MockConnection [ "C"; "@"; "H" ]
    let app = { conn = conn }

    let chosenPlayer = choosePlayer app Mark.X

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X
        MSG_PromptComputer Mark.X
        ERR_InvalidComputer "@"
        MSG_PromptPlayer Mark.X ],
      List.rev conn.outputs
    )

    Assert.Equal(Human, chosenPlayer)

module choosePlayers =
  [<Fact>]
  let ``retries on invalid player`` () =
    let conn = MockConnection [ "@"; "C"; "H"; "@"; "@"; "H" ]
    let app = { conn = conn }

    choosePlayers app |> ignore

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X
        ERR_InvalidPlayer "@"
        MSG_PromptPlayer Mark.X
        MSG_PromptComputer Mark.X
        MSG_PromptPlayer Mark.O
        ERR_InvalidPlayer "@"
        MSG_PromptPlayer Mark.O
        ERR_InvalidPlayer "@"
        MSG_PromptPlayer Mark.O ],
      List.rev conn.outputs
    )

  [<Fact>]
  let ``retries on invalid computer`` () =
    let conn = MockConnection [ "C"; "@"; "C"; "M"; "@"; "C"; "@"; "C"; "E" ]
    let app = { conn = conn }

    choosePlayers app |> ignore

    Assert.Equal<Message list>(
      [ MSG_PromptPlayer Mark.X
        MSG_PromptComputer Mark.X
        ERR_InvalidComputer "@"
        MSG_PromptPlayer Mark.X
        MSG_PromptComputer Mark.X
        MSG_PromptPlayer Mark.O
        ERR_InvalidPlayer "@"
        MSG_PromptPlayer Mark.O
        MSG_PromptComputer Mark.O
        ERR_InvalidComputer "@"
        MSG_PromptPlayer Mark.O
        MSG_PromptComputer Mark.O ],
      List.rev conn.outputs
    )

module displayWinner =
  [<Fact>]
  let ``tie on null`` () =
    let conn = MockConnection []
    let app = { conn = conn }

    displayWinner app None

    Assert.Equal<Message list>([ MSG_Tied ], conn.outputs)

  [<Fact>]
  let ``win on mark X`` () =
    let conn = MockConnection []
    let app = { conn = conn }

    displayWinner app (Some Mark.X)

    Assert.Equal<Message list>([ MSG_PlayerWon Mark.X ], conn.outputs)


  [<Fact>]
  let ``win on mark O`` () =
    let conn = MockConnection []
    let app = { conn = conn }

    displayWinner app (Some Mark.O)

    Assert.Equal<Message list>([ MSG_PlayerWon Mark.O ], conn.outputs)

module playGame =
  let repeat source =
    seq {
      while true do
        yield! source
    }

  [<Fact>]
  let ``can run between humans`` () =
    let conn = MockConnection [ "1"; "2"; "7"; "4"; "9"; "5"; "8" ]
    let app = { conn = conn }

    let human1 = Human.getMove conn
    let human2 = Human.getMove conn
    let players = Map.ofList [ (Mark.X, human1); (Mark.O, human2) ]
    let board = Board.copy Board.empty

    let winner = playGame app board players

    Assert.Equal(Some Mark.X, winner)

    Assert.Equal<Message list>(
      [ MSG_Board board
        MSG_PromptMove Mark.X
        MSG_Board board
        MSG_PromptMove Mark.O
        MSG_Board board
        MSG_PromptMove Mark.X
        MSG_Board board
        MSG_PromptMove Mark.O
        MSG_Board board
        MSG_PromptMove Mark.X
        MSG_Board board
        MSG_PromptMove Mark.O
        MSG_Board board
        MSG_PromptMove Mark.X
        MSG_Board board ],
      List.rev conn.outputs
    )

  [<Fact>]
  let ``can run between computers`` () =
    let conn = MockConnection []
    let app = { conn = conn }

    let computer1 = MediumComputer.getMove (Random())
    let computer2 = MediumComputer.getMove (Random())
    let players = Map [ (Mark.X, computer1); (Mark.O, computer2) ]
    let board = Board.copy Board.empty

    playGame app board players |> ignore

    Assert.Contains(MSG_Board board, conn.outputs)
