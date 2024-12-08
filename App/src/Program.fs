module TicTacToeConsole.Program

open TicTacToe
open TicTacToe.Data
open TicTacToeConsole.ConsoleConnection

let connection = ConsoleConnection()

let app = { App.conn = connection }

App.choosePlayers app
|> App.playGame app (Board.empty ())
|> App.displayWinner app
