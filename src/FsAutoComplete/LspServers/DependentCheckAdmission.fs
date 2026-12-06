namespace FsAutoComplete.Lsp

open System
open System.Collections.Generic
open System.Threading
open FsAutoComplete.Logging

type internal DependentCheckLease =
  inherit IDisposable

  abstract Complete: unit -> unit

type internal DependentCheckBatch =
  inherit IDisposable

  abstract TryBeginCheck:
    projectPath: string * targetFramework: string * filePath: string -> (CancellationToken * DependentCheckLease) option

type private SaveState() =
  member val ChangedFiles = HashSet<string>()
  member val Superseded = HashSet<struct (string * string * string)>()
  member val Running = Dictionary<struct (string * string * string), CancellationTokenSource>()

/// Records superseded work only while the older save can still schedule that work.
type internal DependentCheckAdmission() =
  let saves = ResizeArray<SaveState>()
  let logger = LogProvider.getLoggerFor<DependentCheckAdmission>()

  let invalidateFile filePath =
    [|
      for save in saves do
        save.ChangedFiles.Add(filePath) |> ignore

        for KeyValue(struct (_, _, file), cancellation) in save.Running do
          if file = filePath then
            yield cancellation
    |]

  let cancel (sources: CancellationTokenSource array) =
    // Run cancellation callbacks outside the scheduler lock. A worker may finish in the meantime.
    for source in sources do
      try
        source.Cancel()
      with
      | :? ObjectDisposedException -> ()
      | :? AggregateException as ex ->
        logger.error (Log.setMessage "A dependent check cancellation callback failed" >> Log.addExn ex)

  member _.CommitFileChange(filePath, commit) =
    let result, previous = lock saves (fun () -> commit (), invalidateFile filePath)
    cancel previous
    result

  member _.CommitSave(rootFilePath, commit) =
    let save = SaveState()

    let result, previous =
      lock saves (fun () ->
        let result = commit ()
        let previous = invalidateFile rootFilePath
        saves.Add(save)
        result, previous)

    cancel previous

    let batch =
      { new DependentCheckBatch with
          member _.TryBeginCheck(projectPath, targetFramework, filePath) =
            let key = struct (projectPath, targetFramework, filePath)

            let previous, lease =
              lock saves (fun () ->
                let index = saves.IndexOf(save)

                if
                  index < 0
                  || save.ChangedFiles.Contains(filePath)
                  || save.Superseded.Contains(key)
                  || (seq { index .. saves.Count - 1 }
                      |> Seq.exists (fun i -> saves[i].Running.ContainsKey(key)))
                then
                  [||], None
                else
                  let previous =
                    [|
                      for i in 0 .. index - 1 do
                        let older = saves[i]

                        match older.Running.TryGetValue(key) with
                        | true, source -> yield source
                        | _ -> ()
                    |]

                  let source = new CancellationTokenSource()
                  save.Running.Add(key, source)

                  let lease =
                    { new DependentCheckLease with
                        member _.Complete() =
                          lock saves (fun () ->
                            for i in 0 .. saves.IndexOf(save) - 1 do
                              saves[i].Superseded.Add(key) |> ignore)

                        member _.Dispose() =
                          lock saves (fun () -> save.Running.Remove(key) |> ignore)
                          source.Dispose()
                    }

                  previous, Some(source.Token, lease))

            cancel previous
            lease

          member _.Dispose() = lock saves (fun () -> saves.Remove(save) |> ignore)
      }

    result, batch
