module FsAutoComplete.Tests.ForegroundDuringSaveTests

open System
open System.IO
open System.Diagnostics
open System.Threading
open System.Threading.Tasks
open Expecto
open FsAutoComplete
open FsAutoComplete.Lsp
open FsAutoComplete.LspHelpers
open Helpers
open Helpers.Expecto.ShadowedTimeouts
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Utils.Server

let private serverAtLimit workspaceLoader sourceTextFactory transparent client limit =
  // These tests run in the sequential phase. Only the new server reads the override.
  let setting = "FSAC_DEPENDENT_CHECK_CONCURRENCY"
  let previous = Environment.GetEnvironmentVariable(setting)

  try
    Environment.SetEnvironmentVariable(setting, string limit)

    new AdaptiveFSharpLspServer(workspaceLoader (), client, sourceTextFactory, transparent) :> IFSharpLspServer
  finally
    Environment.SetEnvironmentVariable(setting, previous)

let private overlappingLimit workspaceLoader sourceTextFactory transparent limit =
  testCaseAsync
    $"Two independent saves share {limit} diagnostic publication slot(s)"
    (async {
      let root = Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking")
      let same path = Path.Combine(root, "SameProject", path)
      let library path = Path.Combine(root, "CrossProject-net8.0", "Library1", path)
      let app path = Path.Combine(root, "CrossProject-net8.0", "App", path)
      let uri file = Utils.normalizePath file |> Path.LocalPathToUri
      let heldFile = uri (same "B.fs")
      let otherFile = uri (app "B.fs")
      let signal () = TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)
      let held = signal ()
      let release = signal ()
      let otherBatch = signal ()
      let otherReport = signal ()

      let latest =
        Collections.Concurrent.ConcurrentDictionary<DocumentUri, Diagnostic array>()

      let analyzed = Collections.Concurrent.ConcurrentDictionary<DocumentUri, unit>()
      let mutable heldReports = 0
      let timeout = TimeSpan.FromSeconds(45.)
      use events = new Cacher<string * obj>()

      let missingHello (report: Diagnostic array) =
        report
        |> Array.exists (fun d -> d.Code = Some(U2.C1 39) && d.Message.Contains("hello"))

      let notify: ClientNotificationSender =
        fun name payload ->
          async {
            match name with
            | "textDocument/publishDiagnostics" ->
              let report = unbox<PublishDiagnosticsParams> payload

              if report.Uri = heldFile || report.Uri = otherFile then
                latest[report.Uri] <- report.Diagnostics

                if missingHello report.Diagnostics then
                  if report.Uri = heldFile && Interlocked.Increment(&heldReports) = 2 then
                    // The compiler sent the first FS0039. Hold the last built-in analyzer's publication.
                    held.TrySetResult(()) |> ignore
                    do! release.Task |> Async.AwaitTask
                  elif report.Uri = otherFile then
                    otherReport.TrySetResult(()) |> ignore
            | "fsharp/documentAnalyzed" ->
              let doc = (unbox<DocumentAnalyzedNotification> payload).TextDocument
              analyzed[doc.Uri] <- ()
            | _ -> ()

            return! record events name payload
          }

      let requests =
        { new ClientRequestSender with
            member _.Send name payload = record events name payload
        }

      use server =
        serverAtLimit workspaceLoader sourceTextFactory transparent (new FSharpLspClient(notify, requests)) limit

      let config =
        { defaultConfigDto with
            AutomaticWorkspaceInit = Some false
            UnusedOpensAnalyzer = Some false
            UnusedDeclarationsAnalyzer = Some false
            SimplifyNameAnalyzer = Some false
            UnnecessaryParenthesesAnalyzer = Some true
            // The analyzer holds its own lock. Enable it only for the file whose publication we hold.
            UnnecessaryParenthesesAnalyzerExclusions = Some [| @"^(?!.*[/\\]SameProject[/\\]B\.fs$)" |]
        }

      let cached =
        Server.createForPreparedProjects None config (fun () -> server, events :> ClientEvents)

      let! _ = cached

      let! loaded =
        server.FSharpWorkspaceLoad
          {
            TextDocuments =
              [| same "SameProject.fsproj"; library "Library1.fsproj"; app "App.fsproj" |]
              |> Array.map (fun file -> { Uri = uri file })
          }

      Expect.isOk loaded "Both independent project graphs loaded into the one server"

      let! firstDoc, _ = Server.openDocument (same "A.fs") cached
      use firstDoc = firstDoc
      let! secondDoc, _ = Server.openDocument (library "A.fs") cached
      use secondDoc = secondDoc

      // This activity starts after the second save committed and finished its foreground root check.
      use listener = new ActivityListener()
      listener.ShouldListenTo <- fun source -> source.Name = "FsAutoComplete"
      listener.Sample <- fun (_: byref<ActivityCreationOptions<ActivityContext>>) -> ActivitySamplingResult.AllData

      listener.ActivityStarted <-
        fun activity ->
          if
            activity.OperationName.EndsWith(".bypassAdaptiveAndCheckDependenciesForFile", StringComparison.Ordinal)
            && string (activity.GetTagItem("fsac.sourceCodePath")) = string (Utils.normalizePath secondDoc.FilePath)
          then
            otherBatch.TrySetResult(()) |> ignore

      ActivitySource.AddActivityListener(listener)

      let save document text =
        server.TextDocumentDidSave
          {
            TextDocument = document
            Text = Some text
          }
        |> Async.StartAsTask

      let first =
        save firstDoc.TextDocumentIdentifier "namespace SameProject\nmodule A =\n    let renamed = 0\n"

      let mutable second = Task.CompletedTask

      try
        do! held.Task.WaitAsync(timeout) |> Async.AwaitTask
        second <- save secondDoc.TextDocumentIdentifier "namespace Library1\nmodule Say =\n    let renamed = 0\n"
        do! otherBatch.Task.WaitAsync(timeout) |> Async.AwaitTask

        if limit = 2 then
          do! otherReport.Task.WaitAsync(timeout) |> Async.AwaitTask
        else
          // A positive two-slot run checks that the new save can reach this independent compiler publication.
          // At one slot we can observe exclusion only over a bounded interval while the first client send is held.
          let! _ = Task.WhenAny(otherReport.Task :> Task, Task.Delay(1500)) |> Async.AwaitTask
          Expect.isFalse otherReport.Task.IsCompleted "The second save cannot publish through the occupied slot"

        Expect.isFalse first.IsCompleted "The first save still awaits the client's analyzer notification"
      finally
        release.TrySetResult(()) |> ignore
        Task.WhenAll(first, second).WaitAsync(timeout).GetAwaiter().GetResult()

      for file in [ heldFile; otherFile ] do
        Expect.isTrue
          (latest.ContainsKey(file) && missingHello latest[file])
          "Each closed file has its own final FS0039"

        Expect.isTrue (analyzed.ContainsKey(file)) "Both dependent checks finish analysis"

      Expect.isTrue otherReport.Task.IsCompleted "The second save published after it was admitted"
    })

let tests workspaceLoader sourceTextFactory transparent =
  testList
    "Foreground during save"
    [
      testCaseAsync
        "Go to definition sees an edit while the client holds a dependent diagnostic"
        (async {
          let root =
            Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

          let dependent =
            Path.Combine(root, "B.fs") |> Utils.normalizePath |> Path.LocalPathToUri

          let received =
            TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

          let release =
            TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

          let mutable dependentReports = 0
          use events = new Cacher<string * obj>()

          let notify: ClientNotificationSender =
            fun name payload ->
              async {
                if name = "textDocument/publishDiagnostics" then
                  let published = unbox<PublishDiagnosticsParams> payload

                  if
                    published.Uri = dependent
                    && published.Diagnostics |> Array.exists (fun d -> d.Code = Some(U2.C1 39))
                  then
                    // The first report is the compiler's. The second comes from the sole enabled analyzer.
                    // Holding it keeps the save slot occupied after the compiler releases its normal typecheck slot.
                    if Interlocked.Increment(&dependentReports) = 2 then
                      received.TrySetResult(()) |> ignore
                      do! release.Task |> Async.AwaitTask

                return! record events name payload
              }

          let requests =
            { new ClientRequestSender with
                member _.Send name payload = record events name payload
            }

          let client = new FSharpLspClient(notify, requests)
          use server = serverAtLimit workspaceLoader sourceTextFactory transparent client 1

          let config =
            { defaultConfigDto with
                UnusedOpensAnalyzer = Some false
                UnusedDeclarationsAnalyzer = Some false
                SimplifyNameAnalyzer = Some false
                UnnecessaryParenthesesAnalyzer = Some true
            }

          let cached =
            Server.createForPreparedProjects (Some root) config (fun () -> server, events :> ClientEvents)

          let! rootDoc, _ = Server.openDocument "A.fs" cached
          use rootDoc = rootDoc
          let! editor, _ = Server.openDocument "Foreground.fs" cached
          use editor = editor

          let save =
            server.TextDocumentDidSave
              {
                TextDocument = rootDoc.TextDocumentIdentifier
                Text = Some "namespace SameProject\nmodule A =\n    let renamed = 0\n"
              }
            |> Async.StartAsTask

          let timeout = TimeSpan.FromSeconds(45.)

          try
            do! received.Task.WaitAsync(timeout) |> Async.AwaitTask
            Expect.isFalse save.IsCompleted "The save must still own the slot while the dependent diagnostic is pending"

            let foreground =
              async {
                // The declaration exists only in this new editor version, so a cached typecheck cannot answer.
                let text =
                  "namespace SameProject\nmodule Foreground =\n  let pending = 41\n  let result = pending + 1\n"

                do!
                  server.TextDocumentDidChange
                    {
                      TextDocument =
                        {
                          Uri = editor.Uri
                          Version = editor.Version + 1
                        }
                      ContentChanges = [| U2.C2 { Text = text } |]
                    }

                return!
                  server.TextDocumentDefinition
                    {
                      TextDocument = editor.TextDocumentIdentifier
                      Position = { Line = 3u; Character = 17u }
                      WorkDoneToken = None
                      PartialResultToken = None
                    }
              }

            let! result = (Async.StartAsTask foreground).WaitAsync(timeout) |> Async.AwaitTask

            match result with
            | Ok(Some(U2.C1(U2.C1 location))) ->
              Expect.equal location.Uri editor.Uri "The definition is in the edited foreground file"

              Expect.equal
                location.Range
                {
                  Start = { Line = 2u; Character = 6u }
                  End = { Line = 2u; Character = 13u }
                }
                "The definition is the new pending binding"
            | other -> failtestf "Expected a definition in the new document version, got %A" other

            Expect.isFalse save.IsCompleted "The foreground request completed before the blocked save"
          finally
            release.TrySetResult(()) |> ignore
            save.WaitAsync(timeout).GetAwaiter().GetResult()
        })
      for limit in [ 1; 2 ] do
        overlappingLimit workspaceLoader sourceTextFactory transparent limit
    ]
