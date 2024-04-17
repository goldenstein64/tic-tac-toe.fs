module TicTacToe.Tests.ApplicationTests

open Xunit
open System
open TicTacToe.Application
open TicTacToe.Tests.Util
open TicTacToe.Data.Types
open TicTacToe.Data.Messages
open TicTacToe.Data
open TicTacToe.Player

module choosePlayerOnce =
  [<Fact>]
  let ``returns computer on CH`` () =
    let conn = MockConnection [ "C"; "H" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; MSG_PromptComputer ],
      List.rev conn.outputs
    )

    Assert.Equal(Some HardComputer, chosenPlayer)

  [<Fact>]
  let ``returns computer on CM`` () =
    let conn = MockConnection [ "C"; "M" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; MSG_PromptComputer ],
      List.rev conn.outputs
    )

    Assert.Equal(Some MediumComputer, chosenPlayer)

  [<Fact>]
  let ``returns computer on CE`` () =
    let conn = MockConnection [ "C"; "E" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; MSG_PromptComputer ],
      List.rev conn.outputs
    )

    Assert.Equal(Some EasyComputer, chosenPlayer)

  [<Fact>]
  let ``returns human on H`` () =
    let conn = MockConnection [ "H" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>([ MSG_PromptPlayer ], List.rev conn.outputs)

    Assert.Equal(Some Human, chosenPlayer)

  [<Fact>]
  let ``returns none on invalid computer`` () =
    let conn = MockConnection [ "C"; "@" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; MSG_PromptComputer; ERR_InvalidComputer ],
      List.rev conn.outputs
    )

    Assert.Equal(None, chosenPlayer)

  [<Fact>]
  let ``returns none on invalid player`` () =
    let conn = MockConnection [ "@" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayerOnce Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; ERR_InvalidPlayer ],
      List.rev conn.outputs
    )

    Assert.Equal(None, chosenPlayer)


module choosePlayer =
  [<Fact>]
  let ``retries on invalid player`` () =
    let conn = MockConnection [ "#"; "H" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayer Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer; ERR_InvalidPlayer; MSG_PromptPlayer ],
      List.rev conn.outputs
    )

    Assert.Equal(Human, chosenPlayer)

  [<Fact>]
  let ``retries on invalid computer`` () =
    let conn = MockConnection [ "C"; "@"; "H" ]
    let app = Application conn

    let chosenPlayer = app.choosePlayer Mark.X

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer
        MSG_PromptComputer
        ERR_InvalidComputer
        MSG_PromptPlayer ],
      List.rev conn.outputs
    )

    Assert.Equal(Human, chosenPlayer)

module choosePlayers =
  [<Fact>]
  let ``retries on invalid player`` () =
    let conn = MockConnection [ "@"; "C"; "H"; "@"; "@"; "H" ]
    let app = Application conn

    app.choosePlayers () |> ignore

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer
        ERR_InvalidPlayer
        MSG_PromptPlayer
        MSG_PromptComputer
        MSG_PromptPlayer
        ERR_InvalidPlayer
        MSG_PromptPlayer
        ERR_InvalidPlayer
        MSG_PromptPlayer ],
      List.rev conn.outputs
    )

  [<Fact>]
  let ``retries on invalid computer`` () =
    let conn = MockConnection [ "C"; "@"; "C"; "M"; "@"; "C"; "@"; "C"; "E" ]
    let app = Application conn

    app.choosePlayers () |> ignore

    Assert.Equal<IOMessages list>(
      [ MSG_PromptPlayer
        MSG_PromptComputer
        ERR_InvalidComputer
        MSG_PromptPlayer
        MSG_PromptComputer
        MSG_PromptPlayer
        ERR_InvalidPlayer
        MSG_PromptPlayer
        MSG_PromptComputer
        ERR_InvalidComputer
        MSG_PromptPlayer
        MSG_PromptComputer ],
      List.rev conn.outputs
    )

module displayWinner =
  [<Fact>]
  let ``tie on null`` () =
    let conn = MockConnection []
    let app = Application conn

    app.displayWinner None

    Assert.Equal<IOMessages list>([ MSG_Tied ], conn.outputs)

  [<Fact>]
  let ``win on mark X`` () =
    let conn = MockConnection []
    let app = Application conn

    app.displayWinner (Some Mark.X)

    Assert.Equal<IOMessages list>([ MSG_PlayerWon ], conn.outputs)


  [<Fact>]
  let ``win on mark O`` () =
    let conn = MockConnection []
    let app = Application conn

    app.displayWinner (Some Mark.O)

    Assert.Equal<IOMessages list>([ MSG_PlayerWon ], conn.outputs)

module playGame =
  let repeat source =
    seq {
      while true do
        yield! source
    }

  [<Fact>]
  let ``can run between humans`` () =
    let conn = MockConnection [ "1"; "2"; "7"; "4"; "9"; "5"; "8" ]
    let app = Application conn

    let human1 = Human.getMove conn
    let human2 = Human.getMove conn
    let players = [ human1; human2 ] |> List.zip Mark.all |> repeat
    let board = Board.copy Board.empty

    let winner = app.playGame board players

    Assert.Equal(Some Mark.X, winner)

    Assert.Equal<IOMessages list>(
      [ MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board
        MSG_PromptMove
        MSG_Board ],
      List.rev conn.outputs
    )

  [<Fact>]
  let ``can run between computers`` () =
    let conn = MockConnection []
    let app = Application conn

    let computer1 = MediumComputer.getMove (Random())
    let computer2 = MediumComputer.getMove (Random())
    let players = [ computer1; computer2 ] |> List.zip Mark.all |> repeat
    let board = Board.copy Board.empty

    app.playGame board players |> ignore

    Assert.Contains(MSG_Board, conn.outputs)
