module FsAutoComplete.Tests.ForegroundDuringSaveTests

open System
open System.IO
open System.Threading
open System.Threading.Tasks
open Expecto
open FsAutoComplete
open FsAutoComplete.Lsp
open Helpers
open Helpers.Expecto.ShadowedTimeouts
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Utils.Server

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
          // This group runs in the suite's sequential phase. Only this server reads the one-slot override.
          let setting = "FSAC_DEPENDENT_CHECK_CONCURRENCY"
          let previous = Environment.GetEnvironmentVariable(setting)

          use server =
            try
              Environment.SetEnvironmentVariable(setting, "1")

              new AdaptiveFSharpLspServer(workspaceLoader (), client, sourceTextFactory, transparent)
              :> IFSharpLspServer
            finally
              Environment.SetEnvironmentVariable(setting, previous)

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
    ]
