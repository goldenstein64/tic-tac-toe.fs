module TicTacToe.Tests.Util

open TicTacToe.Data
open TicTacToe.Data.Messages

type MockConnection<'t when 't: comparison>(inputs: string list) =
  member val inputs: string list = inputs with set, get
  member val outputs: 't list = [] with set, get

  member this.print = (this :> Connection<'t>).print
  member this.prompt = (this :> Connection<'t>).prompt

  interface Connection<'t> with
    member this.print (message: 't) (_args: obj array) : unit =
      this.outputs <- message :: this.outputs

    member this.prompt (message: 't) (args: obj array) : string =
      printfn "%A" this.inputs
      let result = List.head this.inputs
      this.inputs <- List.tail this.inputs
      this.print message args
      result
