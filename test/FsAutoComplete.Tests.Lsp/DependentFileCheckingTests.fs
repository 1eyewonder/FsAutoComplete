module rec FsAutoComplete.Tests.DependentFileChecking

open Expecto
open FsAutoComplete.Lsp
open Utils.ServerTests
open Helpers
open System.IO
open System.Threading
open System.Threading.Tasks
open Utils.Tests
open Utils.Server
open System
open Ionide.LanguageServerProtocol.Types
open FSharp.Control.Reactive
open FSharpx.Control
open Helpers.Expecto.ShadowedTimeouts

let (</>) (path1: string) path2 = Path.Join(path1, path2)

let private signal<'T> () = TaskCompletionSource<'T>(TaskCreationOptions.RunContinuationsAsynchronously)

let private overlappingSaves () =
  let beginSave (admission: DependentCheckAdmission) root = admission.CommitSave(root, ignore) |> snd

  let timeout = TimeSpan.FromSeconds(10.)
  let wait (work: Task<'T>) = work.WaitAsync(timeout).GetAwaiter().GetResult()

  let run (batch: DependentCheckBatch) project target file check =
    batch.RunCheck(project, target, file, CancellationToken.None, check)

  let publish batch project target file =
    let mutable published = false

    run batch project target file (fun _ complete ->
      task {
        complete ()
        published <- true
      })
    |> wait

    published

  let hold batch project target file =
    let entered = signal<CancellationToken>()
    let release = signal<bool>()

    let work =
      run batch project target file (fun token complete ->
        task {
          entered.TrySetResult(token) |> ignore
          let! success = release.Task.WaitAsync(token)

          if success then
            complete ()
        })

    wait entered.Task,
    (fun success ->
      release.TrySetResult(success) |> ignore
      wait work)

  testList
    "Overlapping saves"
    [
      testCase "Default save concurrency respects the compiler and available check workers" (fun () ->
        let limit compiler cpu configured = (DependentCheckConcurrency.resolve compiler cpu configured).ServerSlots
        Expect.equal (limit false 18 null) 2 "Bound BackgroundCompiler peak memory"
        Expect.equal (limit true 18 null) 18 "Keep TransparentCompiler's existing parallelism"
        Expect.equal (limit false 1 null) 1 "Respect the available check budget on a small host"
        Expect.equal (limit true 1 null) 1 "Keep a single worker available on a small host"
        Expect.equal (limit false 18 "0") 2 "A nonpositive override uses the measured default"
        Expect.equal (limit true 18 "invalid") 18 "An invalid override uses the compiler default"
        Expect.equal (limit false 18 "4") 4 "An explicit study limit overrides the default"
        Expect.equal (limit true 18 "4") 4 "The override also applies to TransparentCompiler")

      testCase "One save limits how many workers it queues at the server semaphore" (fun () ->
        let workers compiler cpu configured =
          (DependentCheckConcurrency.resolve compiler cpu configured).WorkersPerSave

        Expect.equal (workers false 18 null) 2 "Two BackgroundCompiler workers submit to the shared gate"
        Expect.equal (workers true 18 null) 18 "Keep the TransparentCompiler worker budget"
        Expect.equal (workers true 18 "1") 1 "A smaller explicit limit also reduces the queue"
        Expect.equal (workers false 2 "7") 2 "An override can span saves without raising one save's CPU budget")

      testCase "A late save cannot supersede a newer completed check" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"

        do
          use later = beginSave admission "B.fs"
          Expect.isTrue (publish later "App" "net10.0" "Shared.fs") "The newer save published"

        Expect.isFalse
          (publish earlier "App" "net10.0" "Shared.fs")
          "The completed save covers the earlier obligation after disposal"

        Expect.isFalse (publish earlier "App" "net10.0" "B.fs") "The newer root has a foreground check"
        use latest = beginSave admission "C.fs"
        Expect.isTrue (publish latest "App" "net10.0" "Shared.fs") "A fresh save still checks the file")

      for newerPublishes in [ false; true ] do
        for earlierStartsFirst in [ false; true ] do
          testCase
            $"Contested dependent, earlier started first = {earlierStartsFirst}, newer publishes = {newerPublishes}"
            (fun () ->
              let admission = DependentCheckAdmission()
              use earlier = beginSave admission "A.fs"
              use later = beginSave admission "B.fs"
              let mutable attempts = 0
              let mutable earlierPublications = 0

              let runEarlier () =
                run earlier "App" "net10.0" "Shared.fs" (fun token complete ->
                  task {
                    if Interlocked.Increment(&attempts) = 1 && earlierStartsFirst then
                      do! Task.Delay(Timeout.Infinite, token)

                    complete ()
                    Interlocked.Increment(&earlierPublications) |> ignore
                  })

              let inFlight = if earlierStartsFirst then Some(runEarlier ()) else None
              let _, finishLater = hold later "App" "net10.0" "Shared.fs"
              let waiting = inFlight |> Option.defaultWith runEarlier
              Expect.isFalse waiting.IsCompleted "The earlier save waits until the newer publication is decided"
              finishLater newerPublishes
              wait waiting

              Expect.equal
                earlierPublications
                (if newerPublishes then 0 else 1)
                "Exactly one save covers the obligation"

              Expect.equal
                attempts
                ((if earlierStartsFirst then 1 else 0) + earlierPublications)
                "Only an interrupted attempt is repeated")

      testCase "An acknowledged check is not repeated when its cleanup is interrupted" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        let mutable attempts = 0

        let finishing =
          run earlier "App" "net10.0" "Shared.fs" (fun token complete ->
            task {
              attempts <- attempts + 1
              complete ()
              do! Task.Delay(Timeout.Infinite, token)
            })

        use later = beginSave admission "B.fs"
        let _, finish = hold later "App" "net10.0" "Shared.fs"
        finish false
        wait finishing
        Expect.equal attempts 1 "The initial publication already covered the older save")

      testCase "An unsuccessful check without a competing save is attempted once" (fun () ->
        let admission = DependentCheckAdmission()
        use batch = beginSave admission "A.fs"
        let mutable calls = 0

        run batch "App" "net10.0" "Shared.fs" (fun _ _ -> task { calls <- calls + 1 })
        |> wait

        Expect.equal calls 1 "A compiler or analyzer failure does not create a retry loop")

      testCase "A pending save can be cancelled without waiting for the newer check" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        use later = beginSave admission "B.fs"
        let current, finish = hold later "App" "net10.0" "Shared.fs"
        use cancelled = new CancellationTokenSource()

        let pending =
          earlier.RunCheck("App", "net10.0", "Shared.fs", cancelled.Token, (fun _ _ -> failtest "Unexpected check"))

        cancelled.Cancel()

        try
          wait pending
        with :? OperationCanceledException ->
          ()

        Expect.isTrue pending.IsCanceled "A cancelled waiter returns promptly"
        Expect.isFalse current.IsCancellationRequested "The newer save continues"
        finish true)

      testCase "A newer save cancels only the matching project and target" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        let replaced, finishOriginal = hold earlier "App" "net10.0" "Shared.fs"
        let otherTarget, finishTarget = hold earlier "App" "net9.0" "Shared.fs"
        let otherProject, finishProject = hold earlier "Lib" "net10.0" "Shared.fs"
        use later = beginSave admission "B.fs"
        Expect.isTrue (publish later "App" "net10.0" "Shared.fs") "The replacement publishes"
        Expect.isTrue replaced.IsCancellationRequested "The matching attempt was interrupted"
        Expect.isFalse otherTarget.IsCancellationRequested "The other target still needs checking"
        Expect.isFalse otherProject.IsCancellationRequested "The other project still needs checking"
        finishOriginal false
        finishTarget true
        finishProject true)

      testCase "A throwing cancellation callback leaves the next save usable" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        let original, finishOriginal = hold earlier "App" "net10.0" "Shared.fs"

        use _registration =
          original.Register(fun () -> invalidOp "Failing cancellation callback")

        let other, finishOther = hold earlier "Lib" "net10.0" "Shared.fs"
        use later = beginSave admission "Shared.fs"
        Expect.isTrue original.IsCancellationRequested "The check with the throwing callback is cancelled"
        Expect.isTrue other.IsCancellationRequested "The other project check is also cancelled"
        Expect.isTrue (publish later "App" "net10.0" "Shared.fs") "The next save can analyze the file"
        finishOriginal false
        finishOther false)

      testCase "A foreground edit supersedes both running and pending checks for its file" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        let original, finishOriginal = hold earlier "App" "net10.0" "Shared.fs"
        let unrelated, finishOther = hold earlier "App" "net10.0" "Other.fs"
        use later = beginSave admission "B.fs"
        let _, finishLater = hold later "Lib" "net9.0" "Shared.fs"

        let waiting =
          run earlier "Lib" "net9.0" "Shared.fs" (fun _ _ -> failtest "An older save checked the edited file")

        admission.CommitFileChange("Shared.fs", ignore)
        Expect.isTrue original.IsCancellationRequested "The edit cancels the active check for its file"
        Expect.isFalse unrelated.IsCancellationRequested "An edit does not interrupt checks for other files"
        finishLater false
        finishOriginal false
        finishOther true
        wait waiting

        use latest = beginSave admission "B.fs"
        Expect.isTrue (publish latest "Lib" "net9.0" "Shared.fs") "A save after the edit can check that file")
    ]

let sourceCommitOrder workspaceLoader (sourceTextFactory: FsAutoComplete.ISourceTextFactory) transparent =
  testCaseAsync
    "Dependent diagnostics follow source commit order when two saves overlap"
    (async {
      let root =
        Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

      let broken = "namespace SameProject\nmodule A =\n    let renamed = 0\n"
      let timeout = TimeSpan.FromSeconds(45.)

      let preparing =
        Threading.Tasks.TaskCompletionSource<unit>(Threading.Tasks.TaskCreationOptions.RunContinuationsAsynchronously)

      use release = new Threading.ManualResetEventSlim()

      let factory =
        { new FsAutoComplete.ISourceTextFactory with
            member _.Create(file, text: string) =
              if text = broken then
                preparing.TrySetResult(()) |> ignore

                if not (release.Wait(timeout)) then
                  failtest "Timed out waiting for the second save"

              sourceTextFactory.Create(file, text)

            member _.Create(file, stream: Stream) = sourceTextFactory.Create(file, stream)
        }

      let lsp, events = createAdaptiveServer workspaceLoader factory transparent
      use server = lsp

      let cached =
        Server.createForPreparedProjects (Some root) defaultConfigDto (fun () -> server, events)

      let! doc, _ = Server.openDocument "A.fs" cached
      use doc = doc
      let original = File.ReadAllText doc.FilePath
      let reports = Collections.Concurrent.ConcurrentQueue<Diagnostic array>()

      use _subscription =
        events |> fileDiagnostics "B.fs" |> Observable.subscribe reports.Enqueue

      let save text =
        server.TextDocumentDidSave
          {
            TextDocument = doc.TextDocumentIdentifier
            Text = Some text
          }

      let delayed = save broken |> Async.StartAsTask

      try
        do! preparing.Task.WaitAsync(timeout) |> Async.AwaitTask
        do! (Async.StartAsTask(save original)).WaitAsync(timeout) |> Async.AwaitTask
        Expect.isFalse reports.IsEmpty "The first committed save published diagnostics for the closed dependent"
        Expect.isEmpty (Array.last (reports.ToArray())) "The original public function is available"
      finally
        // didSave keeps the document version. Advance the disk stamp like Document.saveText does.
        File.SetLastWriteTimeUtc(doc.FilePath, DateTime.UtcNow)
        release.Set()
        delayed.WaitAsync(timeout).GetAwaiter().GetResult()

      Expect.isTrue
        (Array.last (reports.ToArray())
         |> Array.exists (fun d -> d.Code = Some(U2.C1 39) && d.Message.Contains("hello")))
        "The last committed source removed hello, so its closed dependent must report FS0039"
    })

let interruptedSave workspaceLoader (sourceTextFactory: FsAutoComplete.ISourceTextFactory) transparent =
  testCaseAsync
    "A closed dependent is diagnosed when a preempting save is cancelled before publishing"
    (async {
      let root =
        Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

      let timeout = TimeSpan.FromSeconds(45.)
      let arrivals = [| signal<unit>(); signal<unit>() |]
      use release = new ManualResetEventSlim()
      let mutable armed = false
      let mutable reads = 0

      let factory =
        { new FsAutoComplete.ISourceTextFactory with
            member _.Create(file, text: string) =
              if Volatile.Read(&armed) && Path.GetFileName(string file) = "B.fs" then
                let index = Interlocked.Increment(&reads) - 1

                if index < arrivals.Length then
                  arrivals[index].SetResult(())

                  if not (release.Wait(timeout)) then
                    failtest "Timed out waiting for the newer save to be cancelled"

              sourceTextFactory.Create(file, text)

            member _.Create(file, stream: Stream) = sourceTextFactory.Create(file, stream)
        }

      // Keep both dependent workers in source acquisition before either can publish.
      let setting = "FSAC_DEPENDENT_CHECK_CONCURRENCY"
      let previous = Environment.GetEnvironmentVariable(setting)

      let lsp, events =
        try
          Environment.SetEnvironmentVariable(setting, "4")
          createAdaptiveServer workspaceLoader factory transparent
        finally
          Environment.SetEnvironmentVariable(setting, previous)

      use server = lsp

      let cached =
        Server.createForPreparedProjects (Some root) defaultConfigDto (fun () -> server, events)

      let! olderRoot, _ = Server.openDocument "A.fs" cached
      use olderRoot = olderRoot
      let! newerRoot, _ = Server.openDocument "Foreground.fs" cached
      use newerRoot = newerRoot
      let reports = Collections.Concurrent.ConcurrentQueue<Diagnostic array>()

      use _subscription =
        events |> fileDiagnostics "B.fs" |> Observable.subscribe reports.Enqueue

      let save identifier text =
        server.TextDocumentDidSave
          {
            TextDocument = identifier
            Text = Some text
          }
        |> Async.StartAsTask

      Volatile.Write(&armed, true)

      let older =
        save olderRoot.TextDocumentIdentifier "namespace SameProject\nmodule A =\n    let renamed = 0\n"

      try
        do! arrivals[0].Task.WaitAsync(timeout) |> Async.AwaitTask

        let newer =
          save newerRoot.TextDocumentIdentifier (File.ReadAllText newerRoot.FilePath)

        try
          do! arrivals[1].Task.WaitAsync(timeout) |> Async.AwaitTask

          do!
            server.TextDocumentDidChange
              {
                TextDocument =
                  {
                    Uri = newerRoot.Uri
                    Version = newerRoot.Version + 1
                  }
                ContentChanges =
                  [|
                    U2.C2
                      {
                        Text = "namespace SameProject\nmodule Foreground =\n    let initial = 1\n"
                      }
                  |]
              }
            |> Async.StartAsTask
            |> fun change -> change.WaitAsync(timeout) |> Async.AwaitTask
        finally
          release.Set()
          newer.WaitAsync(timeout).GetAwaiter().GetResult()
      finally
        release.Set()
        older.WaitAsync(timeout).GetAwaiter().GetResult()

      let published = reports.ToArray()

      Expect.isTrue
        (published
         |> Array.tryLast
         |> Option.exists (Array.exists (fun d -> d.Code = Some(U2.C1 39) && d.Message.Contains("hello"))))
        $"The closed dependent must report FS0039 for the still-broken older root ({reads} reads, {published.Length} publications)"

      Expect.isGreaterThanOrEqual reads 3 "The surviving save read the closed dependent again"
    })

type private PublicationFailure =
  | Healthy
  | CompilerDiagnostics
  | AnalyzerDiagnostics
  | DocumentAnalyzed

let private checkPublication
  failure
  workspaceLoader
  (sourceTextFactory: FsAutoComplete.ISourceTextFactory)
  transparent
  =
  testCaseAsync
    (string failure)
    (async {
      let root =
        Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

      let timeout = TimeSpan.FromSeconds(45.)
      let arrivals = [| signal<unit>(); signal<unit>() |]
      use release = new ManualResetEventSlim()
      let mutable armed = false
      let mutable reads = 0

      let factory =
        { new FsAutoComplete.ISourceTextFactory with
            member _.Create(file, text: string) =
              if Volatile.Read(&armed) && Path.GetFileName(string file) = "B.fs" then
                let index = Interlocked.Increment(&reads) - 1

                if index < arrivals.Length then
                  arrivals[index].SetResult(())

                  if index = 0 && not (release.Wait(timeout)) then
                    failtest "Timed out waiting for the newer save to finish"

              sourceTextFactory.Create(file, text)

            member _.Create(file, stream: Stream) = sourceTextFactory.Create(file, stream)
        }

      // Hold the earlier read until the newer save has completed and either delivered or lost the diagnostic.
      let setting = "FSAC_DEPENDENT_CHECK_CONCURRENCY"
      let previous = Environment.GetEnvironmentVariable(setting)

      use events = new Cacher<string * obj>()
      let mutable attempts = 0
      let mutable analyzed = 0
      let mutable analyzedAttempts = 0

      let notify name payload =
        async {
          if armed && name = "textDocument/publishDiagnostics" then
            let p = unbox<PublishDiagnosticsParams> payload

            if
              p.Uri.EndsWith("/B.fs", StringComparison.OrdinalIgnoreCase)
              && p.Diagnostics |> Array.exists (fun d -> d.Code = Some(U2.C1 39))
            then
              let attempt = Interlocked.Increment(&attempts)

              if
                (attempt = 1 && failure = CompilerDiagnostics)
                || (attempt = 2 && failure = AnalyzerDiagnostics)
              then
                raise (IOException("Injected transient diagnostic send failure"))

          if armed && name = "fsharp/documentAnalyzed" then
            let p = unbox<FsAutoComplete.LspHelpers.DocumentAnalyzedNotification> payload

            if p.TextDocument.Uri.EndsWith("/B.fs", StringComparison.OrdinalIgnoreCase) then
              if Interlocked.Increment(&analyzedAttempts) = 1 && failure = DocumentAnalyzed then
                raise (IOException("Injected transient documentAnalyzed failure"))

              Interlocked.Increment(&analyzed) |> ignore

          return! record events name payload
        }

      let requests =
        { new Ionide.LanguageServerProtocol.Server.ClientRequestSender with
            member _.Send name payload = record events name payload
        }

      let client = new FSharpLspClient(notify, requests)

      use server =
        try
          Environment.SetEnvironmentVariable(setting, "4")
          new AdaptiveFSharpLspServer(workspaceLoader (), client, factory, transparent) :> IFSharpLspServer
        finally
          Environment.SetEnvironmentVariable(setting, previous)

      let config =
        { defaultConfigDto with
            UnusedOpensAnalyzer = Some(failure = AnalyzerDiagnostics)
            UnusedDeclarationsAnalyzer = Some false
            SimplifyNameAnalyzer = Some false
            UnnecessaryParenthesesAnalyzer = Some false
            EnableAnalyzers = Some false
        }

      let cached =
        Server.createForPreparedProjects (Some root) config (fun () -> server, events :> ClientEvents)

      let! olderRoot, _ = Server.openDocument "A.fs" cached
      use olderRoot = olderRoot
      let! newerRoot, _ = Server.openDocument "Foreground.fs" cached
      use newerRoot = newerRoot
      let reports = Collections.Concurrent.ConcurrentQueue<Diagnostic array>()

      use _subscription =
        events |> fileDiagnostics "B.fs" |> Observable.subscribe reports.Enqueue

      let save identifier text =
        server.TextDocumentDidSave
          {
            TextDocument = identifier
            Text = Some text
          }
        |> Async.StartAsTask

      Volatile.Write(&armed, true)

      let older =
        save olderRoot.TextDocumentIdentifier "namespace SameProject\nmodule A =\n    let renamed = 0\n"

      try
        do! arrivals[0].Task.WaitAsync(timeout) |> Async.AwaitTask

        let newer =
          save newerRoot.TextDocumentIdentifier (File.ReadAllText newerRoot.FilePath)

        do! arrivals[1].Task.WaitAsync(timeout) |> Async.AwaitTask
        do! newer.WaitAsync(timeout) |> Async.AwaitTask
      finally
        release.Set()
        older.WaitAsync(timeout).GetAwaiter().GetResult()

      let published = reports.ToArray()

      Expect.isTrue
        (published
         |> Array.tryLast
         |> Option.exists (Array.exists (fun d -> d.Code = Some(U2.C1 39) && d.Message.Contains("hello"))))
        $"The closed dependent must report FS0039 for the still-broken older root ({reads} reads, {attempts} attempted sends, {published.Length} delivered, {analyzed} analyzed)"

      Expect.equal analyzed 1 "Only the fully delivered analysis is announced"

      let expectedAttempts =
        match failure with
        | Healthy -> 1
        | CompilerDiagnostics
        | DocumentAnalyzed -> 2
        | AnalyzerDiagnostics -> 4

      Expect.equal attempts expectedAttempts "A failed delivery allows exactly one older check to finish"
    })


let failedPublication workspaceLoader sourceTextFactory transparent =
  testList
    "Save delivery fault injection"
    [
      for failure in [ Healthy; CompilerDiagnostics; AnalyzerDiagnostics; DocumentAnalyzed ] do
        checkPublication failure workspaceLoader sourceTextFactory transparent
    ]

let tests state =
  let sameProjectRoot =
    Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

  let crossProjectRoot tfm =
    Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", $"CrossProject-{tfm}")

  let tfms = [ "net8.0"; "net9.0" ]

  let aFile, bFile = "A.fs", "B.fs"

  testList
    (nameof DependentFileChecking)
    [
      overlappingSaves ()
      testList
        "SameProject"
        [
          // Separate server for each test
          // Otherwise share diag stream -> second test must skip diags of first tests. But only when first test runs (-> running all tests vs. running test alone)
          serverTestListForPreparedProjects "single" state defaultConfigDto (Some sameProjectRoot) (fun server ->
            [
              testCaseAsync
                "When A is modified B is re-checked"
                (async {
                  // open the files as they are on-disk and verify things are good
                  let! (aDoc, aDiags) = Server.openDocument aFile server
                  let! (bDoc, bDiags) = Server.openDocument bFile server
                  use aDoc = aDoc
                  use bDoc = bDoc
                  Expect.isEmpty aDiags $"There should be no diagnostics in {aFile}"
                  Expect.isEmpty bDiags $"There should be no diagnostics in {bFile}"
                  let bDiagsStream = bDoc.CompilerDiagnostics
                  // make a change to A (that is clearly incorrect)
                  let! startAChange = Document.saveText "farts" aDoc |> Async.StartChild
                  // start listening for new diagnostics for B
                  let! diagnosticsForBWaiter =
                    bDiagsStream
                    |> Observable.timeoutSpan (TimeSpan.FromSeconds 15.)
                    |> Async.AwaitObservable
                    |> Async.StartChild

                  let! aDiags = startAChange

                  Expect.isNonEmpty
                    aDiags
                    $"Should have had some compilation errors for {aFile} after erroneous changes"
                  // observe that compilation errors are reported for B
                  let! bDiags = diagnosticsForBWaiter

                  Expect.isNonEmpty
                    bDiags
                    $"Should have some compilation errors for {bFile} after erroneous change to {aFile}"
                })
            ])
          serverTestListForPreparedProjects
            "background references"
            state
            defaultConfigDto
            (Some sameProjectRoot)
            (fun server ->
              [
                testCaseAsync
                  "finds a use in an unopened dependent file after saving its declaration"
                  (async {
                    let! aDoc, diagnostics = Server.openDocument aFile server
                    use aDoc = aDoc
                    Expect.isEmpty diagnostics "the declaration should typecheck"

                    let! saved =
                      Document.saveText (File.ReadAllText(Path.Combine(sameProjectRoot, aFile)) + "\n") aDoc

                    Expect.isEmpty saved "the saved declaration should still typecheck"

                    let! result =
                      aDoc.Server.Server.TextDocumentReferences
                        {
                          TextDocument = aDoc.TextDocumentIdentifier
                          Position = { Line = 3u; Character = 9u }
                          Context = { IncludeDeclaration = false }
                          WorkDoneToken = None
                          PartialResultToken = None
                        }

                    match result with
                    | Ok(Some locations) ->
                      let usesInB =
                        locations
                        |> Array.filter (fun loc -> loc.Uri.EndsWith("/B.fs", StringComparison.Ordinal))

                      Expect.hasLength usesInB 1 "the symbol-use index should contain the usage in B"
                      Expect.equal usesInB[0].Range.Start.Line 3u "the usage is in greet"
                    | other -> failtestf "Could not retrieve references: %A" other
                  })
              ])
          serverTestListForPreparedProjects "multi" state defaultConfigDto (Some sameProjectRoot) (fun server ->
            [
              testCaseAsync
                "When A is modified repeatedly, B is re-checked after each modification"
                (async {
                  // open the files as they are on-disk and verify things are good
                  let! (aDoc, aDiags) = Server.openDocument aFile server
                  let! (bDoc, bDiags) = Server.openDocument bFile server
                  use aDoc = aDoc
                  use bDoc = bDoc
                  Expect.isEmpty aDiags $"There should be no diagnostics in {aFile}"
                  Expect.isEmpty bDiags $"There should be no diagnostics in {bFile}"
                  let bDiagsStream = bDoc.CompilerDiagnostics

                  for i in 0..10 do
                    // make a change to A (that is clearly incorrect)
                    let! startAChange = Document.saveText "farts" aDoc |> Async.StartChild
                    // start listening for new diagnostics for B
                    let! diagnosticsForBWaiter =
                      bDiagsStream
                      |> Observable.skip i
                      |> Observable.timeoutSpan (TimeSpan.FromSeconds 15.)
                      |> Async.AwaitObservable
                      |> Async.StartChild

                    let! aDiags = startAChange

                    Expect.isNonEmpty
                      aDiags
                      $"Should have had some compilation errors for {aFile} after erroneous change #%d{i}"
                    // observe that compilation errors are reported for B
                    let! bDiags = diagnosticsForBWaiter

                    Expect.isNonEmpty
                      bDiags
                      $"Should have some compilation errors for {bFile} after erroneous change #%d{i} to {aFile}"
                })
            ])
        ]
      testCaseAsync
        "Saving and repairing an inferred public type rechecks a closed third-hop dependent"
        (async {
          let root =
            Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "Transitive")

          use copy = DisposableDirectory.From(DirectoryInfo(root))

          let config =
            { defaultConfigDto with
                UnnecessaryParenthesesAnalyzer = Some false
            }

          let server = Server.create (Some copy.DirectoryInfo.FullName) config state
          let! initialized = server
          use _server = initialized.Server
          let! doc, initial = Server.openDocument (Path.Combine("Origin", "Origin.fs")) server
          use doc = doc
          Expect.isEmpty initial "The root starts without errors"

          let direct = Collections.Concurrent.ConcurrentQueue<_>()
          let terminal = Collections.Concurrent.ConcurrentQueue<_>()

          use _direct =
            doc.Server.Events
            |> fileDiagnostics "Bridge.fs"
            |> Observable.subscribe direct.Enqueue

          use _terminal =
            doc.Server.Events
            |> fileDiagnostics "Consumer.fs"
            |> Observable.subscribe terminal.Enqueue

          let save text =
            async {
              let! editDiagnostics = Document.changeTextTo text doc
              Expect.isEmpty editDiagnostics "The root compiles at the new document version"
              File.WriteAllText(doc.FilePath, text)
              let previousDirect = direct.Count
              let previousTerminal = terminal.Count
              let! rootDiagnostics = Document.saveText text doc
              Expect.isEmpty rootDiagnostics "The saved root compiles"
              Expect.isGreaterThan direct.Count previousDirect "The direct project was rechecked"
              Expect.isGreaterThan terminal.Count previousTerminal "The closed third-hop project was rechecked"

              return
                Array.last (terminal.ToArray())
                |> Array.filter (fun d -> d.Source = Some "F# Compiler")
            }

          let original = File.ReadAllText doc.FilePath
          let originalBytes = File.ReadAllBytes doc.FilePath
          let originalStamp = File.GetLastWriteTimeUtc doc.FilePath

          try
            let! broken = save (original.Replace("= 1", "= string 1"))

            Expect.isTrue
              (broken
               |> Array.exists (fun d ->
                 d.Code = Some(Ionide.LanguageServerProtocol.Types.U2.C1 1)
                 && d.Range.Start.Line = 2u))
              $"The consumer's int binding reports a type mismatch: %A{broken}"

            let! repaired = save original
            Expect.isEmpty repaired $"Repairing the root clears the consumer's diagnostics: %A{repaired}"
          finally
            File.WriteAllBytes(doc.FilePath, originalBytes)
            File.SetLastWriteTimeUtc(doc.FilePath, originalStamp)
        })
      for tfm in tfms do
        let crossProject = crossProjectRoot tfm
        let aFile, bFile = Path.Join("Library1" </> "A.fs"), ("App" </> "B.fs")

        testList
          $"CrossProject-{tfm}"
          [
            for previouslyOpen in [ false; true ] do
              serverTestListForPreparedProjects
                (if previouslyOpen then
                   "previously open dependent"
                 else
                   "closed dependent")
                state
                defaultConfigDto
                (Some crossProject)
                (fun server ->
                  [
                    testCaseAsync
                      "Saving and repairing a public signature updates diagnostics in a closed dependent"
                      (async {
                        let! aDoc, initial = Server.openDocument aFile server
                        use aDoc = aDoc
                        Expect.isEmpty initial "The original library compiles"

                        if previouslyOpen then
                          let! dependent, diagnostics = Server.openDocument bFile server
                          Expect.isEmpty diagnostics "The dependent starts clean in the editor"
                          do! Document.close dependent

                        let original = File.ReadAllText aDoc.FilePath

                        let reports = Collections.Concurrent.ConcurrentQueue<Diagnostic array>()
                        let diagnostics = aDoc.Server.Events |> fileDiagnostics (Path.GetFileName bFile)
                        use _subscription = diagnostics |> Observable.subscribe reports.Enqueue

                        let saveAndGetDependentDiagnostics text =
                          async {
                            let before = reports.Count
                            let! rootDiagnostics = Document.saveText text aDoc
                            Expect.isEmpty rootDiagnostics "The library compiles after saving"
                            let after = reports.ToArray()

                            Expect.isGreaterThan
                              after.Length
                              before
                              "The save publishes fresh diagnostics for the closed file"

                            return Array.last after
                          }

                        let! broken =
                          saveAndGetDependentDiagnostics
                            "namespace Library1\n\nmodule Say =\n    let hello (_: int) = ()\n"

                        Expect.isTrue
                          (broken
                           |> Array.exists (fun d ->
                             d.Source = Some "F# Compiler"
                             && d.Code = Some(U2.C1 1)
                             && d.Range.Start.Line = 3u))
                          "The call with a string argument reports a type mismatch"

                        let! repaired = saveAndGetDependentDiagnostics original

                        Expect.isEmpty
                          (repaired |> Array.filter (fun d -> d.Source = Some "F# Compiler"))
                          "Restoring the original signature clears the dependent's compiler diagnostics"

                        if previouslyOpen then
                          let uri = Uri(Path.Combine(crossProject, bFile)).AbsoluteUri
                          let before = reports.Count

                          do!
                            aDoc.Server.Server.TextDocumentDidOpen
                              {
                                TextDocument =
                                  {
                                    Uri = uri
                                    LanguageId = "fsharp"
                                    Version = 1
                                    Text = "module B\nlet value = missingOnReopen\n"
                                  }
                              }

                          try
                            Expect.isGreaterThan reports.Count before "The reopened editor receives new diagnostics"

                            Expect.isTrue
                              (reports.ToArray()
                               |> Array.last
                               |> Array.exists (fun d ->
                                 d.Code = Some(U2.C1 39)
                                 && d.Range.Start.Line = 1u
                                 && d.Range.Start.Character = 12u
                                 && d.Range.End.Character = 27u))
                              "The reopened version one uses its unsaved text"
                          finally
                            aDoc.Server.Server.TextDocumentDidClose { TextDocument = { Uri = uri } }
                            |> Async.RunSynchronously

                      })
                  ])
            serverTestListForPreparedProjects "single" state defaultConfigDto (Some crossProject) (fun server ->
              [
                testCaseAsync
                  "When A is modified B is re-checked"
                  (async {
                    // open the files as they are on-disk and verify things are good
                    let! (aDoc, aDiags) = Server.openDocument aFile server
                    let! (bDoc, bDiags) = Server.openDocument bFile server
                    use aDoc = aDoc
                    use bDoc = bDoc
                    Expect.isEmpty aDiags $"There should be no diagnostics in {aFile}"
                    Expect.isEmpty bDiags $"There should be no diagnostics in {bFile}"
                    let bDiagsStream = bDoc.CompilerDiagnostics
                    // make a change to A (that is clearly incorrect)
                    let! startAChange = Document.saveText "farts" aDoc |> Async.StartChild
                    // start listening for new diagnostics for B
                    let! diagnosticsForBWaiter =
                      bDiagsStream
                      |> Observable.timeoutSpan (TimeSpan.FromSeconds 15.)
                      |> Async.AwaitObservable
                      |> Async.StartChild

                    let! aDiags = startAChange

                    Expect.isNonEmpty
                      aDiags
                      $"Should have had some compilation errors for {aFile} after erroneous changes"
                    // observe that compilation errors are reported for B
                    let! bDiags = diagnosticsForBWaiter

                    Expect.isNonEmpty
                      bDiags
                      $"Should have some compilation errors for {bFile} after erroneous change to {aFile}"
                  })
              ])
          ]
    ]
