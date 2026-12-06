module FsAutoComplete.Tests.Lsp.AdaptiveExtensionsTests

open System
open System.Threading.Tasks
open Expecto
open FSharp.Data.Adaptive
open FsAutoComplete.Adaptive

let private callbacks =
  testList
    "asyncaval.AddCallback"
    [
      testCaseAsync "a value that fails to compute does not stop later values"
      <| async {
        let source = cval 0
        let firstFailed = TaskCompletionSource()

        let value =
          source
          |> AsyncAVal.ofAVal
          |> AsyncAVal.mapAsync (fun v ->
            async {
              do! Async.Sleep 10

              if v = 0 then
                firstFailed.TrySetResult() |> ignore
                failwith "the first value fails"

              return v
            })

        let nextValue = TaskCompletionSource<int>()

        use _ =
          value.AddCallback(false, fun v -> async { nextValue.TrySetResult v |> ignore })

        do! firstFailed.Task.WaitAsync(TimeSpan.FromSeconds 5.) |> Async.AwaitTask
        transact (fun () -> source.Value <- 1)

        let! next = nextValue.Task.WaitAsync(TimeSpan.FromSeconds 5.) |> Async.AwaitTask
        Expect.equal next 1 "The callback receives the next value"
      }
    ]

let private batchReloads =
  testList
    "project reload dependencies"
    [
      testCase "a project returned incidentally follows only its latest dependency" (fun () ->
        let input = cmap [ "A", 0; "B", 0 ]
        let retired = cval 10
        let current = cval 20
        let mutable dependency = retired
        let mutable calls = 0

        let mapping (changes: HashMap<string, int>) =
          if changes.Count > 0 then
            calls <- calls + 1

          let projectB = "B", (dependency.Value, [ dependency :> IAdaptiveValue ])

          if changes.ContainsKey("A") then
            HashMap.ofList [ "A", (0, []); projectB ]
          elif changes.ContainsKey("B") then
            HashMap.single (fst projectB) (snd projectB)
          else
            HashMap.empty

        let reader = (AMap.mapWithAdditionalDependencies mapping input).GetReader()
        let consume () = reader.GetChanges AdaptiveToken.Top |> ignore
        consume ()
        dependency <- current
        transact (fun () -> input["A"] <- 1)
        consume ()
        Expect.equal reader.State["B"] 20 "The loader returned a replacement for B although only A changed"

        let callsAfterReload = calls
        transact (fun () -> retired.Value <- 11)
        consume ()
        Expect.equal calls callsAfterReload "The obsolete B dependency must not reload the project"

        transact (fun () -> current.Value <- 21)
        consume ()
        Expect.equal calls (callsAfterReload + 1) "The current B dependency triggered a reload"
        Expect.equal reader.State["B"] 21 "The latest project value reached the consumer")

      testCase "a referenced output outside the input map moves to the replacement returned by its root" (fun () ->
        let input = cmap [ ("Root", 0) ]
        let previous = cval 1
        let replacement = cval 2
        let mutable emptyBatches = 0

        let mapping (changes: HashMap<string, int>) =
          match HashMap.tryFind "Root" changes with
          | None ->
            emptyBatches <- emptyBatches + 1
            HashMap.empty
          | Some generation ->
            let value = if generation = 0 then previous else replacement

            HashMap.ofList
              [
                "Root", (generation, [])
                "Referenced", (value.Value, [ value :> IAdaptiveValue ])
              ]

        let reader = (AMap.mapWithAdditionalDependencies mapping input).GetReader()
        let consume () = reader.GetChanges AdaptiveToken.Top |> ignore
        consume ()
        Expect.equal reader.State["Referenced"] 1 "The root can return an additional project"
        transact (fun () -> input["Root"] <- 1)
        consume ()
        Expect.equal reader.State["Referenced"] 2 "A later root reload replaces the referenced output"

        let before = emptyBatches
        transact (fun () -> previous.Value <- 3)
        consume ()
        Expect.equal emptyBatches before "The obsolete generated output cannot dispatch an empty reload")

      testCase "a failed replacement keeps the last working dependency available for a later reload" (fun () ->
        let input = cmap [ "A", 0; "B", 0 ]
        let previous = cval 10
        let current = cval 20
        let mutable fail = true
        let mutable replace = false

        let replacement =
          current
          |> AVal.map (fun value ->
            if fail then
              invalidOp "The replacement could not be evaluated"

            value)

        let mapping (changes: HashMap<string, int>) =
          let projectB = if replace then replacement else previous :> aval<_>

          if changes.ContainsKey("A") then
            HashMap.ofList [ "A", AVal.constant 1; "B", projectB ]
          elif changes.ContainsKey("B") then
            HashMap.single "B" projectB
          else
            HashMap.empty

        let reader = (AMap.batchRecalcDirty mapping input).GetReader()
        let consume () = reader.GetChanges AdaptiveToken.Top |> ignore
        consume ()
        replace <- true
        transact (fun () -> input["A"] <- 1)
        Expect.throwsT<InvalidOperationException> consume "The failed evaluation is observable"

        fail <- false
        transact (fun () -> previous.Value <- 11)
        consume ()
        Expect.equal reader.State["B"] 20 "The last working dependency triggered a successful replacement")

      testCase "replacing and removing projects preserves the remaining owners of a shared target" (fun () ->
        let shared = cval 1
        let separate = cval 2
        let input = cmap [ 0, false; 1, false ]

        let result =
          input
          |> AMap.batchRecalcDirty (HashMap.map (fun _ split -> (if split then separate else shared) :> aval<_>))

        let reader = result.GetReader()
        let consume () = reader.GetChanges AdaptiveToken.Top |> ignore
        consume ()

        transact (fun () -> input[0] <- true)
        consume ()
        transact (fun () -> shared.Value <- 3)
        consume ()
        Expect.equal reader.State[1] 3 "The other project still observes the shared target"
        Expect.equal reader.State[0] 2 "The replacement has an independent value"

        transact (fun () ->
          input.Remove(1) |> ignore
          shared.Value <- 4)

        consume ()
        Expect.isFalse (reader.State.ContainsKey(1)) "A dirty removed key stays removed"

        transact (fun () -> separate.Value <- 5)
        consume ()
        Expect.equal reader.State[0] 5 "The remaining project is still connected")
    ]

let tests = testList "Adaptive extensions" [ callbacks; batchReloads ]
