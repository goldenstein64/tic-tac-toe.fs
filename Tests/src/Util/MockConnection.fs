module TicTacToe.Tests.Util

open TicTacToe.Data
open TicTacToe.Data.Messages

type MockConnection(inputs: string list) =
  member val inputs: string list = inputs with set, get
  member val outputs: Message list = [] with set, get

  member this.print = (this :> Connection).print
  member this.prompt = (this :> Connection).prompt

  interface Connection with
    member this.print(message: Message) : unit =
      this.outputs <- message :: this.outputs

    member this.prompt(message: Message) : string =
      printfn "%A" this.inputs
      let result = List.head this.inputs
      this.inputs <- List.tail this.inputs
      this.print message
      result
