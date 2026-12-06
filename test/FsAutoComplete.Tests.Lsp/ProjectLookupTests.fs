module FsAutoComplete.Tests.Lsp.ProjectLookupTests

open System
open System.IO
open System.Threading
open Expecto
open FsAutoComplete
open FsAutoComplete.Lsp
open FSharp.Data.Adaptive
open Helpers
open Helpers.Expecto.ShadowedTimeouts
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

let tests workspaceLoader (factory: ISourceTextFactory) transparent =
  testList
    "Project lookup"
    [
      testCaseAsync
        "Closed files, linked files, and editor overlays map to their projects without reading closed sources"
        (async {
          let root = Path.Combine(__SOURCE_DIRECTORY__, "TestCases")

          let path parts =
            parts
            |> List.fold (fun dir name -> Path.Combine(dir, string name)) root
            |> Utils.normalizePath

          let project = path [ "DependentFileChecking"; "SameProject"; "SameProject.fsproj" ]
          let linkedProject = path [ "ProjectLookup"; "Linked.fsproj" ]
          let shared = path [ "DependentFileChecking"; "SameProject"; "A.fs" ]
          let closed = path [ "DependentFileChecking"; "SameProject"; "B.fs" ]
          let script = path [ "ProjectLookup"; "Editor.fsx" ]
          let mutable reads = 0

          let recording =
            { new ISourceTextFactory with
                member _.Create(p, s: string) =
                  Interlocked.Increment(&reads) |> ignore
                  factory.Create(p, s)

                member _.Create(p, s: Stream) =
                  Interlocked.Increment(&reads) |> ignore
                  factory.Create(p, s)
            }

          let requests =
            { new ClientRequestSender with
                member _.Send _ _ = AsyncLspResult.success Unchecked.defaultof<_>
            }

          use client = new FSharpLspClient((fun _ _ -> AsyncLspResult.success ()), requests)
          use state = new AdaptiveState(client, recording, workspaceLoader (), transparent)
          state.RootPath <- Some root
          state.WorkspacePaths <- WorkspaceChosen.Projs(HashSet.ofList [ project; linkedProject ])

          let! missing = state.GetProjectOptionsForFile(path [ "ProjectLookup"; "Missing.fs" ])
          Expect.isError missing "A source outside the project has no options"
          let before = Volatile.Read(&reads)
          let! single = state.GetProjectOptionsForFile shared

          let relativeProject (path: string) = Path.GetRelativePath(root, path)
          let expectedProject = relativeProject (string project)

          let projectOf options =
            options
            |> Result.defaultWith failtest
            |> fun (p: CompilerProjectOption) -> relativeProject p.ProjectFileName

          Expect.equal (projectOf single) expectedProject "The first project by name wins for a linked file"
          Expect.equal (Volatile.Read(&reads)) before "Resolving one closed file does not materialize its source"
          let! mappings = state.GetFilesToProject()

          let selected =
            mappings
            |> Array.map (fun (f, p) -> f, relativeProject p.ProjectFileName)
            |> Map.ofArray

          Expect.equal selected[shared] expectedProject "Both views agree on the shared file's project"
          Expect.equal selected[closed] expectedProject "The unopened sibling has a project"
          Expect.equal (Volatile.Read(&reads)) before "Enumerating projects does not read closed files"

          let overlay = "namespace SameProject\nmodule A =\n    let onlyInEditor = 42\n"

          do!
            state.OpenDocument (shared, overlay, 1) CancellationToken.None
            |> Async.AwaitTask

          let! source = state.GetOpenFileSource shared
          Expect.equal (source |> Result.defaultWith failtest).String overlay "The editor text is visible"
          let! openOptions = state.GetProjectOptionsForFile shared
          Expect.equal (projectOf openOptions) expectedProject "An unsaved edit preserves the linked project choice"

          let scriptText =
            "#load \"../DependentFileChecking/SameProject/A.fs\"\nlet result = SameProject.A.onlyInEditor\n"

          do!
            state.OpenDocument (script, scriptText, 1) CancellationToken.None
            |> Async.AwaitTask

          let! scriptOptions = state.GetProjectOptionsForFile script
          let opts = scriptOptions |> Result.defaultWith failtest
          Expect.contains opts.SourceFilesTagged shared "Project options use the open script's #load"
          let! all = state.GetFilesToProject()
          let scriptProject = all |> Array.find (fun (f, _) -> f = script) |> snd
          Expect.equal scriptProject.ProjectFileName opts.ProjectFileName "The workspace includes open scripts"
        })
    ]
