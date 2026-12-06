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


let private sdkPinTest createLoader factory transparent =
  testCaseAsync "Open scripts follow a rediscovered workspace SDK pin under the same dotnet root"
  <| async {
    let dotnet =
      Ionide.ProjInfo.Paths.dotnetRoot.Value
      |> Option.defaultWith (fun () -> failtest "No dotnet binary found")

    let installed =
      Ionide.ProjInfo.SdkDiscovery.sdks dotnet |> Array.sortByDescending _.Version

    let primary =
      installed
      |> Array.tryHead
      |> Option.defaultWith (fun () -> failtest "No SDK installed")

    let directory = Directory.CreateTempSubdirectory "fsac-script-sdk"

    try
      let pin version =
        File.WriteAllText(
          Path.Combine(directory.FullName, "global.json"),
          $"""{{ "sdk": {{ "version": "%s{version}", "rollForward": "disable" }} }}"""
        )

      pin (string primary.Version)

      let requests =
        { new ClientRequestSender with
            member _.Send _ _ = AsyncLspResult.success Unchecked.defaultof<_>
        }

      use client = new FSharpLspClient((fun _ _ -> AsyncLspResult.success ()), requests)
      use state = new AdaptiveState(client, factory, createLoader (), transparent)
      state.RootPath <- Some directory.FullName

      state.Config <-
        { state.Config with
            DotNetRoot = dotnet.DirectoryName
        }

      let openScript name =
        let file = Path.Combine(directory.FullName, name + ".fsx") |> Utils.normalizePath

        async {
          do!
            state.OpenDocument (file, "let answer = 42", 1) CancellationToken.None
            |> Async.AwaitTask

          return file
        }

      let references file =
        async {
          let! project = state.GetProjectOptionsForFile file

          return
            (project |> Result.defaultWith failtest).OtherOptions
            |> Seq.filter (fun arg ->
              arg.EndsWith("FSharp.Core.dll", StringComparison.Ordinal)
              || arg.EndsWith("FSharp.Compiler.Interactive.Settings.dll", StringComparison.Ordinal))
            |> Set.ofSeq
        }

      let expected sdkPath =
        [ "FSharp.Core.dll"; "FSharp.Compiler.Interactive.Settings.dll" ]
        |> List.map (fun assembly -> "-r:" + Path.Combine(sdkPath, "FSharp", assembly))
        |> Set.ofList

      let rediscover version =
        pin version

        state.Config <-
          { state.Config with
              TooltipShowDocumentationLink = not state.Config.TooltipShowDocumentationLink
          }

      let! active = openScript "Active"
      let! initial = references active
      Expect.equal initial (expected primary.Path.FullName) "The open script uses both references from the pinned SDK"

      // Exercise a real SDK-to-SDK transition on hosts that have multiple SDKs.
      match installed |> Array.tryItem 1 with
      | Some next ->
        rediscover (string next.Version)
        let! fresh = openScript "Fresh"
        let! newRefs = references fresh
        Expect.equal newRefs (expected next.Path.FullName) "A newly opened script uses the newly selected SDK"
        let! activeRefs = references active
        Expect.equal activeRefs newRefs "The already-open script follows the new pin without editing the script"
      | None -> ()

      // A single-SDK host also exercises an effective change and restoration.
      let mutable computed = 0

      use _options =
        state.ScriptFileProjectOptions.Publish.Subscribe(fun options ->
          if options.SourceFilesTagged |> List.contains active then
            Interlocked.Increment(&computed) |> ignore)

      rediscover "99.0.100"
      let! _ = references active
      Expect.isGreaterThan (Volatile.Read(&computed)) 0 "Losing the selected SDK refreshes the open script"

      let beforeRestore = Volatile.Read(&computed)
      rediscover (string primary.Version)
      let! restored = references active
      Expect.equal restored initial "Restoring the original SDK restores both of its reference paths"
      Expect.isGreaterThan (Volatile.Read(&computed)) beforeRestore "Restoring SDK references refreshes the script"

      let beforeDisplay = Volatile.Read(&computed)
      rediscover (string primary.Version)
      let! _ = references active
      Expect.equal (Volatile.Read(&computed)) beforeDisplay "Rediscovering identical SDK references stays warm"
    finally
      directory.Delete(true)
  }

let tests createLoader factory transparent =
  testList
    "Checker configuration"
    [
      projectTest createLoader factory transparent
      scriptTest createLoader factory transparent
      sdkPinTest createLoader factory transparent
    ]
