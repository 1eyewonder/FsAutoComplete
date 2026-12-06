namespace FsAutoComplete.Lsp

open System
open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open FsAutoComplete.Logging

module internal DependentCheckConcurrency =
  type Limits =
    {
      ServerSlots: int
      WorkersPerSave: int
    }

  let resolve useTransparentCompiler typecheckLimit (configured: string) =
    let slots =
      match Int32.TryParse(configured) with
      | true, value when value > 0 -> value
      | _ when useTransparentCompiler -> typecheckLimit
      | _ -> min 2 typecheckLimit

    // A single save should not queue more workers at the shared semaphore than can make progress.
    {
      ServerSlots = slots
      WorkersPerSave = min typecheckLimit slots
    }

type internal DependentCheckBatch =
  inherit IDisposable

  abstract RunCheck:
    projectPath: string *
    targetFramework: string *
    filePath: string *
    batchToken: CancellationToken *
    check: (CancellationToken -> (unit -> unit) -> Task<unit>) ->
      Task<unit>

type private RunningCheck() =
  member val Cancellation = new CancellationTokenSource()
  member val Finished = TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

type private Admission =
  | Skip
  | WaitFor of Task
  | Start of RunningCheck * CancellationTokenSource array

type private SaveState() =
  member val ChangedFiles = HashSet<string>()
  member val Superseded = HashSet<struct (string * string * string)>()
  member val Running = Dictionary<struct (string * string * string), RunningCheck>()

/// Records superseded work only while the older save can still schedule that work.
type internal DependentCheckAdmission() =
  let saves = ResizeArray<SaveState>()
  let logger = LogProvider.getLoggerFor<DependentCheckAdmission>()

  let invalidateFile filePath =
    [|
      for save in saves do
        save.ChangedFiles.Add(filePath) |> ignore

        for KeyValue(struct (_, _, file), check) in save.Running do
          if file = filePath then
            yield check.Cancellation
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

    let admit key filePath =
      lock saves (fun () ->
        let index = saves.IndexOf(save)

        if
          index < 0
          || save.ChangedFiles.Contains(filePath)
          || save.Superseded.Contains(key)
          || save.Running.ContainsKey(key)
        then
          Skip
        else
          let newer =
            seq { saves.Count - 1 .. -1 .. index + 1 }
            |> Seq.tryPick (fun i ->
              match saves[i].Running.TryGetValue(key) with
              | true, check -> Some check
              | _ -> None)

          match newer with
          | Some check -> WaitFor check.Finished.Task
          | None ->
            let previous =
              [|
                for i in 0 .. index - 1 do
                  match saves[i].Running.TryGetValue(key) with
                  | true, older -> yield older.Cancellation
                  | _ -> ()
              |]

            let current = RunningCheck()
            save.Running.Add(key, current)
            Start(current, previous))

    let batch =
      { new DependentCheckBatch with
          member _.RunCheck(projectPath, targetFramework, filePath, batchToken, check) =
            task {
              let key = struct (projectPath, targetFramework, filePath)
              let mutable pending = true

              while pending do
                batchToken.ThrowIfCancellationRequested()

                match admit key filePath with
                | Skip -> pending <- false
                | WaitFor finished ->
                  // A newer claim only covers this save once its diagnostics have actually been published.
                  do! finished.WaitAsync(batchToken)
                | Start(current, previous) ->
                  use fileCancellation = current.Cancellation

                  try
                    cancel previous

                    use joined =
                      CancellationTokenSource.CreateLinkedTokenSource(batchToken, fileCancellation.Token)

                    let mutable acknowledged = false

                    let published () =
                      lock saves (fun () ->
                        if not joined.IsCancellationRequested then
                          acknowledged <- true

                          for i in 0 .. saves.IndexOf(save) - 1 do
                            saves[i].Superseded.Add(key) |> ignore)

                    try
                      do! check joined.Token published
                    with :? OperationCanceledException when fileCancellation.IsCancellationRequested ->
                      ()

                    // A preempted worker is still responsible if the replacement stops before publication.
                    // Ordinary failures get one attempt. A foreground edit is discarded by admit.
                    pending <- fileCancellation.IsCancellationRequested && not acknowledged
                  finally
                    lock saves (fun () -> save.Running.Remove(key) |> ignore)
                    current.Finished.TrySetResult(()) |> ignore
            }

          member _.Dispose() = lock saves (fun () -> saves.Remove(save) |> ignore)
      }

    result, batch
