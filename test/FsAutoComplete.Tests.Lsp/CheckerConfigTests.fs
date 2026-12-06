module FsAutoComplete.Tests.Lsp.CheckerConfigTests

open System
open System.IO
open System.Threading
open Expecto
open FSharp.Compiler.CodeAnalysis
open FSharp.Data.Adaptive
open FsAutoComplete
open FsAutoComplete.Lsp
open Helpers
open Helpers.Expecto.ShadowedTimeouts
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

let private projectTest createLoader factory transparent =
  testCaseAsync "Display preferences preserve warm compiler results and cache size changes replace them"
  <| async {
    let root =
      Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

    let project = Path.Combine(root, "SameProject.fsproj") |> Utils.normalizePath
    let source = Path.Combine(root, "A.fs") |> Utils.normalizePath

    let requests =
      { new ClientRequestSender with
          member _.Send _ _ = AsyncLspResult.success Unchecked.defaultof<_>
      }

    use client = new FSharpLspClient((fun _ _ -> AsyncLspResult.success ()), requests)
    use state = new AdaptiveState(client, factory, createLoader (), transparent)
    state.RootPath <- Some root
    state.WorkspacePaths <- WorkspaceChosen.Projs(HashSet.single project)

    do!
      state.OpenDocument (source, File.ReadAllText(string source), 1) CancellationToken.None
      |> Async.AwaitTask

    let check () =
      state.GetOpenFileTypeCheckResults source
      |> Async.map (Result.defaultWith failtest)

    let! original = check ()
    let! warm = check ()

    Expect.isTrue
      (Object.ReferenceEquals(original.GetCheckResults, warm.GetCheckResults))
      "The result is warm before configuring the editor"

    let before = FSharpChecker.ActualCheckFileCount
    let initial = state.Config

    state.Config <-
      { initial with
          TooltipShowDocumentationLink = not initial.TooltipShowDocumentationLink
      }

    let! display = check ()

    Expect.isTrue
      (Object.ReferenceEquals(original.GetCheckResults, display.GetCheckResults))
      "A presentation setting preserves the same checked file"

    Expect.equal
      FSharpChecker.ActualCheckFileCount
      before
      "The warm lookup performs no additional background compiler checks"

    let settings = state.Config

    state.Config <-
      { settings with
          Fsac =
            { settings.Fsac with
                CachedTypeCheckCount = settings.Fsac.CachedTypeCheckCount + 1L
            }
      }

    let! changed = check ()

    Expect.isFalse
      (Object.ReferenceEquals(original.GetCheckResults, changed.GetCheckResults))
      "The new checker produced fresh results after a cache size change"

    if not transparent then
      Expect.isGreaterThan
        FSharpChecker.ActualCheckFileCount
        before
        "A real background typecheck occurred with the new checker"

    let! warmAgain = check ()

    Expect.isTrue
      (Object.ReferenceEquals(changed.GetCheckResults, warmAgain.GetCheckResults))
      "The replacement checker warms its own cache"
  }

let private scriptTest createLoader factory transparent =
  testCaseAsync "Open script options follow FSI arguments without reloading on display changes"
  <| async {
    let root =
      Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

    let script = Path.Combine(root, "EditorOnly.fsx") |> Utils.normalizePath

    let requests =
      { new ClientRequestSender with
          member _.Send _ _ = AsyncLspResult.success Unchecked.defaultof<_>
      }

    use client = new FSharpLspClient((fun _ _ -> AsyncLspResult.success ()), requests)
    use state = new AdaptiveState(client, factory, createLoader (), transparent)
    state.RootPath <- Some root
    let mutable computed = 0

    use _options =
      state.ScriptFileProjectOptions.Publish.Subscribe(fun _ -> Interlocked.Increment(&computed) |> ignore)

    let source =
      "#if FSAC_CONFIG_TEST\nlet result: int = \"invalid\"\n#else\nlet result = 1\n#endif"

    do! state.OpenDocument (script, source, 1) CancellationToken.None |> Async.AwaitTask

    let getOptions () =
      state.GetProjectOptionsForFile script |> Async.map (Result.defaultWith failtest)

    let errors () =
      async {
        let! result = state.GetOpenFileTypeCheckResults script

        return
          (result |> Result.defaultWith failtest).GetCheckResults.Diagnostics
          |> Array.map _.ErrorNumber
      }

    let! first = getOptions ()
    let! firstErrors = errors ()
    let define = "--define:FSAC_CONFIG_TEST"
    Expect.isFalse (Array.contains define (Array.ofSeq first.OtherOptions)) "The editor flag is initially absent"
    Expect.isFalse (Array.contains 1 firstErrors) "The invalid branch is initially disabled"
    let before = Volatile.Read(&computed)
    Expect.isGreaterThan before 0 "The project-options callback observed the original script"
    let initial = state.Config

    state.Config <-
      { initial with
          TooltipShowDocumentationLink = not initial.TooltipShowDocumentationLink
      }

    let! _ = getOptions ()
    Expect.equal (Volatile.Read(&computed)) before "A presentation setting did not recompute script options"

    state.Config <-
      { state.Config with
          FSIExtraSharedParameters = [| define |]
      }

    let! updated = getOptions ()
    Expect.contains (Array.ofSeq updated.OtherOptions) define "Existing open script options include the new flag"
    let updatedCount = Volatile.Read(&computed)

    state.Config <-
      { state.Config with
          TooltipShowDocumentationLink = not state.Config.TooltipShowDocumentationLink
          FSIExtraSharedParameters = Array.copy state.Config.FSIExtraSharedParameters
      }

    let! _ = getOptions ()

    Expect.equal
      (Volatile.Read(&computed))
      updatedCount
      "Equal FSI arguments in a fresh array keep the open script warm"

    let! updatedErrors = errors ()
    Expect.contains updatedErrors 1 "The flag activates the original script's invalid branch without a document edit"

    state.Config <-
      { state.Config with
          FSIExtraSharedParameters = [||]
      }

    let! removed = getOptions ()

    Expect.isFalse
      (Array.contains define (Array.ofSeq removed.OtherOptions))
      "Removing the flag updates the open script"

    let! repaired = errors ()
    Expect.isFalse (Array.contains 1 repaired) "Removing the flag clears the script diagnostic"

    let beforeSdk = Volatile.Read(&computed)

    state.Config <-
      { state.Config with
          DotNetRoot = Path.Combine(root, "unavailable-dotnet")
      }

    let! _ = getOptions ()

    Expect.isGreaterThan
      (Volatile.Read(&computed))
      beforeSdk
      "Changing away from the installed SDK refreshes the open script's options"

    let withoutSdk = Volatile.Read(&computed)

    state.Config <-
      { state.Config with
          DotNetRoot = initial.DotNetRoot
      }

    let! _ = getOptions ()
    Expect.isGreaterThan (Volatile.Read(&computed)) withoutSdk "Restoring the installed SDK refreshes the options again"
  }

let tests createLoader factory transparent =
  testList
    "Checker configuration"
    [
      projectTest createLoader factory transparent
      scriptTest createLoader factory transparent
    ]
