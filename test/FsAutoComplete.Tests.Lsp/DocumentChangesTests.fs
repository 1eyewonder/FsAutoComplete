module FsAutoComplete.Tests.DocumentChangesTests

open System
open System.IO
open Expecto
open FsAutoComplete
open FsAutoComplete.Lsp
open FSharp.Data.Adaptive
open Ionide.LanguageServerProtocol.Types

let private path = Utils.normalizePath (Path.GetFullPath "DocumentChanges.fs")
let private uri = Path.LocalPathToUri path
let private factory = RoslynSourceTextFactory() :> ISourceTextFactory

let private initial =
  VolatileFile.Create(factory.Create(path, "abcdef"), 1, DateTime.UnixEpoch)

let private touched seconds = DateTime.UnixEpoch.AddSeconds(float seconds)

let private edit first last text =
  U2.C1
    {
      Range =
        {
          Start = { Line = 0u; Character = first }
          End = { Line = 0u; Character = last }
        }
      RangeLength = None
      Text = text
    }

let private replace text = U2.C2 { Text = text }

let private message version seconds changes : DidChangeTextDocumentParams * DateTime =
  {
    TextDocument = { Uri = uri; Version = version }
    ContentChanges = changes
  },
  touched seconds

let private expectFile (source: aval<VolatileFile>) expected version time =
  let file = AVal.force source
  Expect.equal (file.Source.String, file.Version, file.LastTouched) (expected, version, touched time) "Observed file"

let tests =
  testList
    "Document changes"
    [
      testCase
        "Ordered notifications are applied once even when multiple versions arrive between observations"
        (fun () ->
          let mutable creates = 0

          let counted =
            { new ISourceTextFactory with
                member _.Create(file, text: string) =
                  creates <- creates + 1
                  factory.Create(file, text)

                member _.Create(file, stream: Stream) = factory.Create(file, stream)
            }

          let history = cset ()
          let source = DocumentChanges.observe counted initial history

          for first in [ 2; 6; 10 ] do
            transact (fun () ->
              for version in [ first + 2; first; first + 3; first + 1 ] do
                history.Add(message version version [| replace $"v{version}"; edit 0u 1u "V" |])
                |> ignore)

            let highest = first + 3
            expectFile source $"V{highest}" highest highest

          Expect.equal creates 12 "Each observed or coalesced replacement is applied once")

      testCase "A late edit replays from the original text in version order" (fun () ->
        let history = cset ()
        let source = DocumentChanges.observe factory initial history
        let add m = transact (fun () -> history.Add m |> ignore)
        add (message 3 10 [| edit 1u 2u "Y" |])
        expectFile source "aYcdef" 3 10
        add (message 2 20 [| edit 0u 0u "X" |])
        expectFile source "XYbcdef" 3 10
        add (message 4 30 [||])
        expectFile source "XYbcdef" 3 10
        add (message 5 40 [| edit 2u 3u "😁"; edit 2u 4u "B" |])
        expectFile source "XYBcdef" 5 40)

      testCase "Equal versions keep full replay tie order through additions and removals" (fun () ->
        let history = cset ()
        let source = DocumentChanges.observe factory initial history
        let one = message 3 10 [| replace "one" |]
        let two = message 3 20 [| replace "two" |]

        let check () =
          let text, version, timestamp =
            history.Value
            |> Seq.sortBy (fun (m, _) -> m.TextDocument.Version)
            |> Seq.fold
              (fun (text, _, _) (m, timestamp) ->
                let next =
                  match Array.exactlyOne m.ContentChanges with
                  | U2.C2 replacement -> replacement.Text
                  | U2.C1 suffix -> text + suffix.Text

                next, m.TextDocument.Version, timestamp)
              ("abcdef", 1, DateTime.UnixEpoch)

          let file = AVal.force source

          Expect.equal
            (file.Source.String, file.Version, file.LastTouched)
            (text, version, timestamp)
            "Full replay order"

        transact (fun () -> history.Add one |> ignore)
        check ()
        transact (fun () -> history.Add two |> ignore)
        check ()
        let suffix = message 4 30 [| edit 3u 3u "!" |]
        transact (fun () -> history.Add suffix |> ignore)
        check ()

        transact (fun () ->
          history.Remove one |> ignore
          history.Remove suffix |> ignore)

        check ())

      testCase "A source factory failure can be retried without skipping changes already read" (fun () ->
        let mutable failOnce = true

        let failing =
          { new ISourceTextFactory with
              member _.Create(file, text: string) =
                if text = "xyz" && failOnce then
                  failOnce <- false
                  invalidOp "Temporary source factory failure"

                factory.Create(file, text)

              member _.Create(file, stream: Stream) = factory.Create(file, stream)
          }

        let history = cset ()
        let source = DocumentChanges.observe failing initial history
        let add m = transact (fun () -> history.Add m |> ignore)
        add (message 2 10 [| edit 0u 0u "x" |])
        expectFile source "xabcdef" 2 10
        add (message 3 20 [| replace "xyz" |])
        Expect.throws (fun () -> AVal.force source |> ignore) "The source factory reports its failure"
        add (message 4 30 [| edit 3u 3u "!" |])
        expectFile source "xyz!" 4 30)

      testCase "A failed range does not advance the file and can become valid after a late change" (fun () ->
        let history = cset ()
        let source = DocumentChanges.observe factory initial history
        let add m = transact (fun () -> history.Add m |> ignore)
        add (message 4 10 [| edit 7u 8u "!" |])
        expectFile source "abcdef" 1 0
        add (message 5 20 [||])
        expectFile source "abcdef" 1 0
        add (message 2 30 [| replace "12345678" |])
        expectFile source "1234567!" 4 10)
    ]

let serverTests state =
  let root =
    Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

  Utils.ServerTests.serverTestListForPreparedProjects
    "Document change save"
    state
    Helpers.defaultConfigDto
    (Some root)
    (fun server ->
      [
        testCaseAsync
          "The next incremental edit uses the snapshot supplied by didSave"
          (async {
            let! doc, _ = Utils.Server.Server.openDocument "A.fs" server
            use doc = doc
            let! before = Utils.Server.Document.changeTextTo "module A\nlet n = missing" doc

            Expect.isTrue
              (before |> Array.exists (fun d -> d.Code = Some(U2.C1 39)))
              "The unsaved file uses an undefined name"

            let! saved =
              Utils.Server.Document.saveText "module A\nlet n = 123\nlet required : string = n" doc

            Expect.isTrue
              (saved |> Array.exists (fun d -> d.Code = Some(U2.C1 1)))
              "The saved snapshot has a type mismatch"

            let next = { doc with Version = doc.Version + 1 }

            do!
              doc.Server.Server.TextDocumentDidChange
                {
                  TextDocument = next.VersionedTextDocumentIdentifier
                  ContentChanges =
                    [|
                      U2.C1
                        {
                          Range =
                            {
                              Start = { Line = 1u; Character = 8u }
                              End = { Line = 1u; Character = 11u }
                            }
                          RangeLength = None
                          Text = "\"ok\""
                        }
                    |]
                }

            let! repaired =
              Utils.Server.Document.waitForLatestDiagnostics Helpers.defaultTimeout next

            Expect.isEmpty
              (repaired |> Array.filter (fun d -> d.Source = Some "F# Compiler"))
              "The ranged edit repairs the saved file"
          })
      ])
