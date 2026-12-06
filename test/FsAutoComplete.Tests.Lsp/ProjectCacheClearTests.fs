module FsAutoComplete.Tests.Lsp.ProjectCacheClearTests

open System
open System.Threading
open System.Threading.Tasks
open Expecto
open FsAutoComplete.Adaptive
open FsAutoComplete.Lsp
open FSharp.Data.Adaptive

let private timeout = TimeSpan.FromSeconds(10.)
let private wait (work: Task<'a>) = work.WaitAsync(timeout).GetAwaiter().GetResult()

let tests =
  testList
    "Project cache clear"
    [
      testCase "Concurrent evaluations share the clear, including after a cancelled wait"
      <| fun () ->
        use entered = new ManualResetEventSlim()
        use release = new ManualResetEventSlim()
        use cancelled = new CancellationTokenSource()
        let mutable calls = 0
        let tick = cval 0
        let projects = tick |> AVal.map (fun _ -> 42)

        let clear _ =
          Interlocked.Increment(&calls) |> ignore
          entered.Set()

          if not (release.Wait(timeout)) then
            failwith "The test did not release the clear"

        let prepared = ProjectCacheClear.prepare clear projects (AVal.constant 1)

        try
          let first = (AVal.force prepared) cancelled.Token
          Expect.isTrue (entered.Wait timeout) "The physical clear started"
          transact (fun () -> tick.Value <- 1)
          let second = (AVal.force prepared) CancellationToken.None
          cancelled.Cancel()

          Expect.throwsT<TaskCanceledException>
            (fun () -> wait first |> ignore)
            "Cancelling the first waiter completes its wait"

          Expect.isFalse second.IsCompleted "The surviving waiter still waits for cache clearing"
          release.Set()
          Expect.equal (wait second) 42 "Options become available after clearing"
          Expect.equal (wait ((AVal.force prepared) CancellationToken.None)) 42 "The warm generation remains available"
          Expect.equal calls 1 "Only one physical clear served the re-evaluations"
        finally
          release.Set()

      testCase "Failed clears are shared and retryable for the same generation"
      <| fun () ->
        use entered = new ManualResetEventSlim()
        use release = new ManualResetEventSlim()
        let mutable calls = 0

        let clear _ =
          if Interlocked.Increment(&calls) = 1 then
            entered.Set()

            if not (release.Wait(timeout)) then
              failwith "The test did not release the clear"

            invalidOp "injected failure"

        let prepared = ProjectCacheClear.prepare clear (AVal.constant 7) (AVal.constant 1)
        let run () = (AVal.force prepared) CancellationToken.None

        try
          let first = run ()
          Expect.isTrue (entered.Wait timeout) "The failing attempt is in flight"
          let joining = run ()
          release.Set()

          for work in [ first; joining ] do
            Expect.throwsT<InvalidOperationException>
              (fun () -> wait work |> ignore)
              "The same failed attempt is observed"

          Expect.equal (wait (run ())) 7 "A new attempt succeeds with the same inputs"
          Expect.equal (wait (run ())) 7 "Success is shared by later callers"
          Expect.equal calls 2 "One failed clear and one successful retry"
        finally
          release.Set()

      testCase "The adaptive graph recovers from a failed clear on the next real project change"
      <| fun () ->
        let projects = cval 1
        let mutable calls = 0

        let clear _ =
          if Interlocked.Increment(&calls) = 1 then
            invalidOp "injected failure"

        let graph =
          ProjectCacheClear.prepare clear projects (AVal.constant 10)
          |> AsyncAVal.ofAVal
          |> AsyncAVal.map (fun run ct -> run ct)

        let read () = AsyncAVal.forceAsync graph |> Async.RunSynchronously
        Expect.throws (fun () -> read () |> ignore) "A failed clear never publishes options"
        transact (fun () -> projects.Value <- 2)
        Expect.equal (read ()) 2 "A later project change can publish successfully"
        Expect.equal (read ()) 2 "The recovered generation stays warm"
        Expect.equal calls 2 "One failed clear followed by one successful clear"

      testCase "Changed project options or checker each require their own clear"
      <| fun () ->
        let projects, checker = cval 1, cval 10
        let calls = ResizeArray<int>()
        let prepared = ProjectCacheClear.prepare calls.Add projects checker
        let read () = wait ((AVal.force prepared) CancellationToken.None)
        Expect.equal (read ()) 1 "Initial options"
        transact (fun () -> projects.Value <- 2)
        Expect.equal (read ()) 2 "Changed project options"
        transact (fun () -> checker.Value <- 20)
        Expect.equal (read ()) 2 "Replacement checker"

        transact (fun () ->
          projects.Value <- 1
          checker.Value <- 10)

        Expect.equal (read ()) 1 "Returning to the original inputs constitutes a new generation"
        Expect.sequenceEqual calls [ 10; 10; 20; 10 ] "Each generation cleared its actual checker"
    ]
