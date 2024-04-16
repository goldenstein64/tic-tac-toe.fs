module TicTacToe.Tests.Util

open TicTacToe.Data

type MockConnection<'t when 't : comparison> (inputs: string list) =
  member val inputs: string list = inputs with set, get
  member val outputs: 't list = [] with set, get

  member this.print (message: 't) (_args: obj array): unit =
    this.outputs <- message :: this.outputs

  member this.prompt (message: 't) (args: obj array): string =
    let result = List.head this.inputs
    this.inputs <- List.tail this.inputs
    this.print message args
    result



