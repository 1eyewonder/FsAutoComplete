module internal FsAutoComplete.Lsp.DocumentChanges

open System
open FsAutoComplete
open FsAutoComplete.Logging
open FsAutoComplete.LspHelpers
open FSharp.Data.Adaptive
open FSharp.UMX
open Ionide.LanguageServerProtocol.Types

let private logger = LogProvider.getLoggerByName "FsAutoComplete.Lsp.AdaptiveState"

let private applyMessage
  (factory: ISourceTextFactory)
  onFailure
  (file: VolatileFile)
  (message: DidChangeTextDocumentParams, touched)
  =
  let version = message.TextDocument.Version
  let filePath = file.FileName

  (file, message.ContentChanges)
  ||> Array.fold (fun text change ->
    match change with
    | U2.C2 replacement ->
      { file with
          Source = factory.Create(filePath, replacement.Text)
          Version = version
          LastTouched = touched
      }
    | U2.C1 edit ->
      let range = protocolRangeToRange (UMX.untag filePath) edit.Range

      try
        match text.Source.ModifyText(range, edit.Text) with
        | Ok source ->
          { file with
              Source = source
              Version = version
              LastTouched = touched
          }
        | Error message ->
          onFailure ()

          logger.error (
            Log.setMessage "Error applying {change} to document {file} for version {version} - {range} : {message} "
            >> Log.addContextDestructured "file" filePath
            >> Log.addContextDestructured "version" version
            >> Log.addContextDestructured "message" message
            >> Log.addContextDestructured "range" range
            >> Log.addContextDestructured "change" edit
          )

          text
      with error ->
        onFailure ()

        logger.error (
          Log.setMessage "Error applying {change} to document {file} for version {version} - {range}"
          >> Log.addContextDestructured "file" filePath
          >> Log.addContextDestructured "range" range
          >> Log.addContextDestructured "version" version
          >> Log.addContextDestructured "change" edit
          >> Log.addExn error
        )

        text)

let observe
  (factory: ISourceTextFactory)
  (initial: VolatileFile)
  (changes: aset<DidChangeTextDocumentParams * DateTime>)
  =
  let reader = changes.GetReader()
  let mutable current = initial
  let mutable lastVersion = ValueNone
  let mutable needsReplay = false

  let versionOf (message: DidChangeTextDocumentParams, _) = message.TextDocument.Version

  AVal.custom (fun token ->
    let operations = (reader.GetChanges token).ToArray()
    Array.sortInPlaceBy (fun (op: SetOperation<_>) -> versionOf op.Value) operations

    let mutable previous = lastVersion

    let canAppend =
      not needsReplay
      && operations
         |> Array.forall (fun op ->
           let version = versionOf op.Value
           let newer = previous |> ValueOption.forall (fun prior -> version > prior)
           previous <- ValueSome version
           op.Count = 1 && newer)

    // Equal versions must follow the set's enumeration order, including its tie order after later changes.
    // Full replay also retries failed ranges when a later notification is observed.
    let mutable replayNextTime = false

    let apply change =
      let version = versionOf change

      if lastVersion = ValueSome version then
        replayNextTime <- true

      lastVersion <- ValueSome version
      current <- applyMessage factory (fun () -> replayNextTime <- true) current change

    // If the source factory throws, the reader has already advanced. The next force must recover from the base.
    needsReplay <- true

    if canAppend then
      for op in operations do
        apply op.Value
    else
      current <- initial
      lastVersion <- ValueNone
      changes.Content.GetValue token |> Seq.sortBy versionOf |> Seq.iter apply

    needsReplay <- replayNextTime

    logger.debug (
      Log.setMessage "TextChanged for file : {fileName} {touched} {version}"
      >> Log.addContextDestructured "fileName" current.FileName
      >> Log.addContextDestructured "touched" current.LastTouched
      >> Log.addContextDestructured "version" current.Version
    )

    current)
