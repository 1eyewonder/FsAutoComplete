module rec FsAutoComplete.Tests.DependentFileChecking

open Expecto
open FsAutoComplete.Lsp
open Utils.ServerTests
open Helpers
open System.IO
open Utils.Tests
open Utils.Server
open System
open Ionide.LanguageServerProtocol.Types
open FSharp.Control.Reactive
open FSharpx.Control
open Helpers.Expecto.ShadowedTimeouts

let (</>) (path1: string) path2 = Path.Join(path1, path2)

let private overlappingSaves =
  let beginSave (admission: DependentCheckAdmission) root = admission.CommitSave(root, ignore) |> snd

  let requireCheck check =
    check
    |> Option.defaultWith (fun () -> failtest "Expected the dependent check to start")

  testList
    "Overlapping saves"
    [
      testCase "A late save cannot supersede a newer completed check" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"

        do
          use later = beginSave admission "B.fs"

          let _, check =
            later.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

          use _check = check
          check.Complete()

        Expect.isNone
          (earlier.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs"))
          "The completed save still takes precedence over an earlier save that reaches the file late"

        Expect.isNone
          (earlier.TryBeginCheck("App.fsproj", "net10.0", "B.fs"))
          "The earlier save cannot check the root of the newer save even when that root had no dependent check"

        use latest = beginSave admission "C.fs"

        let _, check =
          latest.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _check = check
        ())

      testCase "A late save can check a file when the newer check ended before publication" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"

        do
          use later = beginSave admission "B.fs"

          let _, pending =
            later.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

          use _pending = pending

          Expect.isNone
            (earlier.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs"))
            "An older save cannot supersede a running check"

          // Editing B cancels that save via its root token. The check exits without publishing.
          admission.CommitFileChange("B.fs", ignore)

        let current, retry =
          earlier.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _retry = retry
        Expect.isFalse current.IsCancellationRequested "The surviving save can publish the dependent diagnostics")

      testCase "A newer save cancels only the matching project and target" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"
        let start project target = earlier.TryBeginCheck(project, target, "Shared.fs") |> requireCheck
        let replaced, check = start "App.fsproj" "net10.0"
        use _original = check
        let otherTarget, check = start "App.fsproj" "net9.0"
        use _otherTarget = check
        let otherProject, check = start "Lib.fsproj" "net10.0"
        use _otherProject = check

        use later = beginSave admission "B.fs"

        let current, check =
          later.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _current = check

        Expect.isTrue replaced.IsCancellationRequested "The newer save cancels the earlier check"
        Expect.isFalse current.IsCancellationRequested "The replacement can finish"
        Expect.isFalse otherTarget.IsCancellationRequested "The shared file still needs checking for the other target"

        Expect.isFalse
          otherProject.IsCancellationRequested
          "The shared file still needs checking for the other project")

      testCase "A throwing cancellation callback leaves the next save usable" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"

        let original, first =
          earlier.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _first = first

        use _registration =
          original.Register(fun () -> invalidOp "Failing cancellation callback")

        let other, second =
          earlier.TryBeginCheck("Lib.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _second = second

        use later = beginSave admission "Shared.fs"
        Expect.isTrue original.IsCancellationRequested "The check with the throwing callback is canceled"
        Expect.isTrue other.IsCancellationRequested "The other project check is also canceled"

        let current, replacement =
          later.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _replacement = replacement
        Expect.isFalse current.IsCancellationRequested "The next save can analyze the file")

      testCase "A foreground edit supersedes both running and pending checks for its file" (fun () ->
        let admission = DependentCheckAdmission()
        use earlier = beginSave admission "A.fs"

        let original, check =
          earlier.TryBeginCheck("App.fsproj", "net10.0", "Shared.fs") |> requireCheck

        use _original = check

        let unrelated, check =
          earlier.TryBeginCheck("App.fsproj", "net10.0", "Other.fs") |> requireCheck

        use _unrelated = check

        admission.CommitFileChange("Shared.fs", ignore)

        Expect.isTrue original.IsCancellationRequested "The edit cancels the active check for its file"
        Expect.isFalse unrelated.IsCancellationRequested "An edit does not interrupt checks for other files"

        Expect.isNone
          (earlier.TryBeginCheck("Lib.fsproj", "net9.0", "Shared.fs"))
          "An older save cannot start a pending check for the edited file in another context"

        use later = beginSave admission "B.fs"

        let token, check =
          later.TryBeginCheck("Lib.fsproj", "net9.0", "Shared.fs") |> requireCheck

        use _current = check
        Expect.isFalse token.IsCancellationRequested "A save that starts after the edit can check that file")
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
      overlappingSaves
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
            serverTestListForPreparedProjects
              "closed dependent"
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
