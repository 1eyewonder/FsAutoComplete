module FsAutoComplete.Tests.Lsp.WorkspaceProjectPathTests

open System
open System.Collections.Concurrent
open System.IO
open Expecto
open FSharp.Data.Adaptive
open FsAutoComplete.Lsp
open Helpers
open Helpers.Expecto.ShadowedTimeouts
open FsAutoComplete
open FsAutoComplete.LspHelpers
open Ionide.LanguageServerProtocol.Types
open Ionide.ProjInfo

let private physical path = Path.GetFullPath(path: string)

let private checkSourceFileIndex (projects: Types.ProjectOptions list) =
  let find name =
    projects
    |> List.find (fun p -> Path.GetFileNameWithoutExtension p.ProjectFileName = name)

  let a, b = find "A", find "B"
  let shared = Path.Combine(Path.GetDirectoryName a.ProjectFileName, "MyModule1.fs")

  let loaded (options: Types.ProjectOptions) : LoadedProject =
    {
      ProjectOptions = options
      LanguageVersion = FCSPatches.LanguageVersionShim.fromOtherOptions options.OtherOptions
      FSharpProjectCompilerOptions = AVal.custom (fun _ -> failtest "Indexing forced a compiler snapshot")
    }

  let key = Utils.normalizePath
  let bKey = key b.ProjectFileName
  let roots = cmap [ key a.ProjectFileName, loaded a; bKey, loaded b ]
  let index = SourceFileIndex.create roots

  let check expected =
    let contexts =
      (AMap.force index).[key shared]
      |> List.map _.ProjectOptions
      |> List.sortBy _.ProjectFileName

    Expect.equal contexts expected "Linked file exposes the latest full project options"

  let replace p = transact (fun () -> roots[bKey] <- loaded p)

  let linked =
    { b with
        SourceFiles = shared :: b.SourceFiles
    }

  check [ a ]
  replace linked
  check [ a; linked ]

  let metadata =
    { linked with
        AllProperties = linked.AllProperties.Add("IndexTestProperty", Set.singleton "changed")
    }

  replace metadata
  check [ a; metadata ]

  let defined =
    { metadata with
        OtherOptions = "--define:INDEX_TEST" :: metadata.OtherOptions
    }

  replace defined
  check [ a; defined ]
  replace b
  check [ a ]
  replace linked
  check [ a; linked ]
  transact (fun () -> roots.Remove bKey |> ignore)
  check [ a ]
  replace linked
  check [ a; linked ]

type private LoadReport =
  {
    Requested: string list
    Returned: Types.ProjectOptions list
    Failed: string list
    Cached: string list
  }

// The adaptive map can enumerate roots in either order. Exercise both while retaining the real loader and its events.
type private RecordingLoader(inner: IWorkspaceLoader, dependenciesFirst) =
  let reports = ConcurrentQueue<LoadReport>()
  member _.Reports = reports.ToArray()

  interface IWorkspaceLoader with
    member _.LoadProjects(paths, properties, binlog) =
      let ordered = paths |> List.sortBy Path.GetFileName
      let ordered = if dependenciesFirst then ordered else List.rev ordered
      let failures, cached = ResizeArray(), ResizeArray()

      use _listener =
        inner.Notifications.Subscribe(function
          | Types.WorkspaceProjectState.Failed(path, _) -> failures.Add(path)
          | Types.WorkspaceProjectState.Loaded(project, _, true) -> cached.Add(project.ProjectFileName)
          | _ -> ())

      let projects = inner.LoadProjects(ordered, properties, binlog) |> Seq.toList

      if not ordered.IsEmpty then
        reports.Enqueue
          {
            Requested = ordered
            Returned = projects
            Failed = List.ofSeq failures
            Cached = List.ofSeq cached
          }

      projects

    member _.LoadProjects(paths) = inner.LoadProjects(paths)
    member _.LoadSln(path) = inner.LoadSln(path)
    member _.LoadSln(path, properties, binlog) = inner.LoadSln(path, properties, binlog)

    [<CLIEvent>]
    member _.Notifications = inner.Notifications

let tests createLoader sourceTextFactory transparent =
  let run dependenciesFirst =
    async {
      let root =
        Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "FindReferences", "Solution")

      let path name = Path.Combine(root, name, name + ".fsproj")
      let requested = [ "A"; "B"; "C" ] |> List.map path

      let fixtureFiles =
        [
          "A/MyModule1.fs"
          "B/MyModule1.fs"
          "B/WorkingModule.fs"
          "B/MyModule3.fs"
          "C/MyModule1.fs"
        ]
        |> List.map (fun f -> Path.GetFullPath(f, root))

      let loader = RecordingLoader(createLoader (), dependenciesFirst)

      let! server, _ =
        serverInitialize
          root
          { defaultConfigDto with
              AutomaticWorkspaceInit = Some false
          }
          (fun () -> createAdaptiveServer (fun () -> loader) sourceTextFactory transparent)

      use _lifetime = server

      let request: WorkspaceLoadParms =
        {
          TextDocuments =
            requested
            |> List.map (fun p -> ({ Uri = Path.FilePathToUri p }: TextDocumentIdentifier))
            |> List.toArray
        }

      let! loaded = server.FSharpWorkspaceLoad request
      Expect.isOk loaded "The explicit workspace load succeeds"
      let report = loader.Reports |> Array.exactlyOne

      if not transparent then
        let expected = FCS.mapManyOptions report.Returned |> Seq.toArray

        let actual =
          FsAutoComplete.Lsp.BackgroundProjectOptions.mapMany report.Returned
          |> Seq.toArray

        Expect.isTrue
          (report.Returned
           |> List.exists (fun p -> not p.AllItems.IsEmpty && not p.AllProperties.IsEmpty))
          "Fixture includes evaluated MSBuild metadata"

        let compilerInputs (p: FSharp.Compiler.CodeAnalysis.FSharpProjectOptions) =
          p.ProjectFileName,
          p.ProjectId,
          p.SourceFiles,
          p.OtherOptions,
          p.LoadTime,
          (p.ReferencedProjects |> Array.map _.OutputFile)

        Expect.equal
          (Array.map compilerInputs actual)
          (Array.map compilerInputs expected)
          "Compiler inputs and reference order match the full-metadata conversion"

        for project in actual do
          for reference in project.ReferencedProjects do
            match reference with
            | FSharp.Compiler.CodeAnalysis.FSharpReferencedProject.FSharpReference(_, dependency) ->
              let root =
                actual |> Array.find (fun p -> p.ProjectFileName = dependency.ProjectFileName)

              Expect.isTrue
                (obj.ReferenceEquals(root, dependency))
                "Direct and transitive references reuse the mapped project"
            | _ -> ()

      let relative p = Path.GetRelativePath(root, physical p)

      let contexts =
        report.Returned
        |> List.map (fun p -> relative p.ProjectFileName, p.TargetFramework)

      let fixtureSet = fixtureFiles |> List.map relative |> Set.ofList

      let sourceContexts =
        [
          for p in report.Returned do
            for f in p.SourceFiles do
              let file = relative f

              if fixtureSet.Contains file then
                yield relative p.ProjectFileName, file
        ]

      let expectedProjects =
        requested |> List.map (fun p -> relative p, "net8.0") |> Set.ofList

      Expect.equal (Set.ofList contexts) expectedProjects "Three unique physical project/TFM pairs"
      Expect.equal (sourceContexts |> List.map snd |> Set.ofList) fixtureSet "All five fixture sources were returned"
      Expect.isEmpty report.Failed "A direct and transitive reference can share the same project instance"
      Expect.equal contexts.Length expectedProjects.Count "Each project/TFM is returned once"
      checkSourceFileIndex report.Returned

      let expectedSources =
        fixtureFiles
        |> List.map (fun f ->
          let name = DirectoryInfo(Path.GetDirectoryName(f)).Name
          relative (path name), relative f)
        |> List.sort

      Expect.equal
        (List.sort sourceContexts)
        expectedSources
        "Each source belongs to its requested project exactly once"

      for requested in report.Requested do
        Expect.equal requested (physical requested) "The loader receives the platform-native absolute project path"

      let! again = server.FSharpWorkspaceLoad request
      Expect.isOk again "Repeat the same editor request"
      Expect.equal loader.Reports.Length 1 "The adaptive project cache reuses the completed load"

      // Some Windows clients send a literal drive colon, others percent-encode it.
      let nativeRequest: WorkspaceLoadParms =
        {
          TextDocuments =
            requested
            |> List.map (fun p -> ({ Uri = Uri(p).AbsoluteUri }: TextDocumentIdentifier))
            |> List.toArray
        }

      let! alternate = server.FSharpWorkspaceLoad nativeRequest
      Expect.isOk alternate "The alternate file URI format resolves to the same workspace"
      Expect.equal loader.Reports.Length 1 "Equivalent URI spellings reuse the same loaded projects"

      let direction =
        if dependenciesFirst then
          "dependencies-first"
        else
          "consumer-first"

      if Environment.GetEnvironmentVariable("FSAC_PROJECT_PATH_PROFILE") = "1" then
        printfn
          "PROJECT_PATH_PROFILE compiler=%s order=%s requests=%d errors=%d returned=%d source_contexts=%d cached_notifications=%d warm_loads=0"
          (if transparent then "transparent" else "background")
          direction
          report.Requested.Length
          report.Failed.Length
          contexts.Length
          sourceContexts.Length
          report.Cached.Length
    }

  testList
    "Workspace project paths"
    [
      testCaseAsync "analyzer discovery follows project metadata without demanding compiler snapshots"
      <| async {
        let projectPath =
          Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "FindReferences", "Solution", "A", "A.fsproj")

        do! prepareTestProjects (Path.GetDirectoryName projectPath)

        let options =
          (createLoader ()).LoadProjects([ projectPath ])
          |> Seq.find (fun project -> project.ProjectFileName = projectPath)

        let project root : LoadedProject =
          let analyzer: Types.Analyzer =
            {
              PropertyName = "PkgAnalyzers"
              NugetPackageRoot = root
              DllRootPath = Path.Combine(root, "analyzers")
            }

          {
            ProjectOptions =
              { options with
                  Analyzers = [ analyzer ]
              }
            LanguageVersion = FCSPatches.LanguageVersionShim.fromOtherOptions options.OtherOptions
            FSharpProjectCompilerOptions =
              AVal.custom (fun _ -> failtest "Analyzer discovery forced a compiler snapshot")
          }

        let key = Utils.normalizePath projectPath
        let projects = cmap [ key, project "original" ]

        let roots =
          AnalyzerProjects.observe projects
          |> AVal.map (List.collect (fun p -> p.ProjectOptions.Analyzers |> List.map _.DllRootPath))

        Expect.equal
          (AVal.force roots)
          [ Path.Combine("original", "analyzers") ]
          "The project contributes its analyzers"

        transact (fun () -> projects.[key] <- project "updated")

        Expect.equal
          (AVal.force roots)
          [ Path.Combine("updated", "analyzers") ]
          "Reloading the same project updates its analyzers"

        transact (fun () -> projects.Remove key |> ignore)
        Expect.isEmpty (AVal.force roots) "Removing the project removes its contribution"
      }
      testCaseAsync "load explicitly requested dependencies first" (run true)
      testCaseAsync "load explicitly requested consumer first" (run false)
    ]
