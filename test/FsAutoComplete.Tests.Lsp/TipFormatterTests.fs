/// Unit tests for FsAutoComplete.TipFormatter, specifically the <seealso> XML doc tag rendering
/// introduced / fixed in https://github.com/ionide/FsAutoComplete/pull/1463.
module FsAutoComplete.Tests.TipFormatterTests

open Expecto
open System
open System.IO
open FSharp.Compiler.Symbols
open FSharp.Compiler.Text
open FsAutoComplete

/// Build an FSharpXmlDoc from raw XML lines (the same approach used in KeywordList.fs).
let private makeXmlDoc (lines: string[]) = FSharpXmlDoc.FromXmlText(FSharp.Compiler.Xml.XmlDoc(lines, Range.Zero))

/// Call formatDocumentationFromXmlDoc and return the Success string, failing the test otherwise.
let private getDocWith
  (showDocumentationLinks: bool)
  (tryResolveCref: string -> (string * string * string) option)
  (xmlDoc: FSharpXmlDoc)
  =
  match TipFormatter.formatDocumentationFromXmlDoc xmlDoc showDocumentationLinks tryResolveCref with
  | TipFormatter.TipFormatterResult.Success s -> s
  | TipFormatter.TipFormatterResult.None -> failtest "Expected doc content but got None"
  | TipFormatter.TipFormatterResult.Error e -> failtest $"Expected doc content but got Error: {e}"

let private getDoc (xmlDoc: FSharpXmlDoc) = getDocWith false (fun _ -> None) xmlDoc

let private tryResolveAsyncCref cref =
  if cref = "T:Async`1" then
    Some("T:Microsoft.FSharp.Control.FSharpAsync`1", "FSharp.Core", "Async")
  else
    None

let seeAlsoTests =
  testList
    "seealso rendering"
    [
      testCase "cref attribute renders member name as inline code"
      <| fun _ ->
        let xml =
          makeXmlDoc [| "<summary>Description</summary>"; """<seealso cref="T:Foo.Bar"/>""" |]

        let content = getDoc xml
        Expect.stringContains content "* `Foo.Bar`" "cref should render as backtick-quoted member name"

      testCase "cref attribute renders documentation command link when resolver succeeds"
      <| fun _ ->
        let xml =
          makeXmlDoc [| "<summary>Description</summary>"; """<seealso cref="T:Async`1"/>""" |]

        let content = getDocWith true tryResolveAsyncCref xml

        Expect.stringContains
          content
          "command:fsharp.showDocumentation?"
          "resolved seealso cref should become a documentation command link"

        Expect.stringContains content ">Async</a>" "resolved seealso cref should use the resolved display name"

        Expect.isFalse
          (content.Contains "<code>")
          "resolved seealso cref should not emit nested code tags that VS Code displays literally"

      testCase "href void element renders as auto-link"
      <| fun _ ->
        let xml =
          makeXmlDoc
            [|
              "<summary>Description</summary>"
              """<seealso href="https://example.com"/>"""
            |]

        let content = getDoc xml

        Expect.stringContains
          content
          "* [https://example.com](https://example.com)"
          "href void element should produce a Markdown link where both label and URL are the href value"

      testCase "href element with inner text renders as labelled link"
      <| fun _ ->
        let xml =
          makeXmlDoc
            [|
              "<summary>Description</summary>"
              """<seealso href="https://example.com">Click here</seealso>"""
            |]

        let content = getDoc xml

        Expect.stringContains
          content
          "* [Click here](https://example.com)"
          "href with inner text should use the inner text as the link label"

      testCase "langword attribute renders keyword as inline code"
      <| fun _ ->
        let xml =
          makeXmlDoc [| "<summary>Description</summary>"; """<seealso langword="null"/>""" |]

        let content = getDoc xml
        Expect.stringContains content "* `null`" "langword should render as backtick-quoted keyword"

      testCase "unrecognised attribute is silently skipped"
      <| fun _ ->
        let xml =
          makeXmlDoc [| "<summary>Description</summary>"; """<seealso unknown="foo"/>""" |]

        let content = getDoc xml

        Expect.isFalse
          (content.Contains "See also")
          "an unrecognised attribute should produce no See also section rather than garbled output"

      testCase "multiple seealso entries all appear in See also section"
      <| fun _ ->
        let xml =
          makeXmlDoc
            [|
              "<summary>Description</summary>"
              """<seealso cref="T:Foo.Bar"/>"""
              """<seealso href="https://example.com"/>"""
              """<seealso langword="null"/>"""
            |]

        let content = getDoc xml
        Expect.stringContains content "* `Foo.Bar`" "cref entry should be present"

        Expect.stringContains content "* [https://example.com](https://example.com)" "href entry should be present"

        Expect.stringContains content "* `null`" "langword entry should be present"
    ]

/// Tests for <inheritdoc cref="..."/> parsing (property extraction only;
/// full same-assembly cref resolution requires a real XML doc file and is exercised by integration tests).
let inheritDocTests =
  testList
    "inheritdoc rendering"
    [
      testCase "member with only inheritdoc and no cref does not crash and returns empty-ish content"
      <| fun _ ->
        // When inheritdoc has no cref, we can't resolve — should not throw.
        let xml = makeXmlDoc [| """<inheritdoc/>""" |]

        match TipFormatter.formatDocumentationFromXmlDoc xml false (fun _ -> None) with
        | TipFormatter.TipFormatterResult.Success _
        | TipFormatter.TipFormatterResult.None -> ()
        | TipFormatter.TipFormatterResult.Error e -> failtest $"Should not error on bare inheritdoc, got: {e}"

      testCase "member with inheritdoc cref and no summary falls back gracefully"
      <| fun _ ->
        // For FromXmlText (source code) with an inheritdoc cref, we cannot resolve
        // the cref without assembly context — should fall back without crashing.
        let xml = makeXmlDoc [| """<inheritdoc cref="P:Ns.Type.Member"/>""" |]

        match TipFormatter.formatDocumentationFromXmlDoc xml false (fun _ -> None) with
        | TipFormatter.TipFormatterResult.Success _
        | TipFormatter.TipFormatterResult.None -> ()
        | TipFormatter.TipFormatterResult.Error e -> failtest $"Should not error on inheritdoc cref, got: {e}"
    ]

let seeTests =
  testList
    "see rendering"
    [
      testCase "inline see cref renders documentation command link when resolver succeeds"
      <| fun _ ->
        let xml =
          makeXmlDoc
            [|
              """<summary>Testing <see cref="T:Async`1" /> before more text.</summary>"""
            |]

        let content = getDocWith true tryResolveAsyncCref xml

        Expect.stringContains
          content
          "command:fsharp.showDocumentation?"
          "resolved inline see cref should become a documentation command link"

        Expect.stringContains
          content
          "[`Async`](command:fsharp.showDocumentation?"
          "resolved inline see cref should use the resolved display name as an inline-code markdown link"

        Expect.isFalse
          (content.Contains "<code>")
          "resolved inline see cref should not emit nested code tags that VS Code displays literally"

      testCase "inline see cref falls back to code formatting when resolver fails"
      <| fun _ ->
        let xml =
          makeXmlDoc
            [|
              """<summary>Testing <see cref="T:Async`1" /> before more text.</summary>"""
            |]

        let content = getDoc xml
        Expect.stringContains content "``Async`1``" "unresolved inline see cref should stay as inline code"
    ]

/// Helper: wrap a single string as a one-element TaggedText array (the type used by the compiler service).
let private makeTaggedTexts (parts: string list) : FSharp.Compiler.Text.TaggedText[] =
  parts |> List.map FSharp.Compiler.Text.TaggedText.tagText |> List.toArray

let cleanParameterDisplayTests =
  testList
    "cleanParameterDisplay"
    [
      testCase "strips verbose C# interop attributes and shows string default"
      <| fun _ ->
        let input =
          makeTaggedTexts
            [
              "[<System.Runtime.InteropServices.Optional; System.Runtime.InteropServices.DefaultParameterValue(\"\")>] args: string"
            ]

        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "args: string = \"\"" "should strip attribute block and append = \"\""

      testCase "strips short Optional+DefaultParameterValue with string default"
      <| fun _ ->
        let input =
          makeTaggedTexts [ "[<Optional; DefaultParameterValue(\"\")>] args: string" ]

        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "args: string = \"\"" "should strip attribute block and append = \"\""

      testCase "strips Optional+DefaultParameterValue with numeric default"
      <| fun _ ->
        let input = makeTaggedTexts [ "[<Optional; DefaultParameterValue(42)>] count: int" ]
        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "count: int = 42" "should strip attribute block and append = 42"

      testCase "strips Optional-only attribute with no default value"
      <| fun _ ->
        let input = makeTaggedTexts [ "[<Optional>] args: string" ]
        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "args: string" "should strip attribute block and add no suffix"

      testCase "returns plain parameter text unchanged when no attribute block present"
      <| fun _ ->
        let input = makeTaggedTexts [ "args: string" ]
        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "args: string" "should return the original text unchanged"

      testCase "concatenates multiple tagged-text segments before processing"
      <| fun _ ->
        // The compiler service may split a parameter display across several TaggedText tokens.
        let input =
          makeTaggedTexts [ "[<Optional; DefaultParameterValue("; "true"; ")>] flag: bool" ]

        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "flag: bool = true" "should concatenate all segments and strip attribute block"

      testCase "strips DefaultParameterValue with boolean default"
      <| fun _ ->
        let input =
          makeTaggedTexts [ "[<Optional; DefaultParameterValue(false)>] flag: bool" ]

        let result = TipFormatter.cleanParameterDisplay input
        Expect.equal result "flag: bool = false" "should strip attribute block and append = false"
    ]

let private fileDocTests =
  let withXmlDoc (xml: string) f =
    let path = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N") + ".xml")

    try
      File.WriteAllText(path, xml)
      f (fun name -> FSharpXmlDoc.FromXmlFile(path, name))
    finally
      File.Delete path

  let withMembers members =
    withXmlDoc (
      "<doc>\n  <assembly><name>Test</name></assembly>\n  <members>\n"
      + members
      + "\n  </members>\n</doc>"
    )

  testList
    "file documentation"
    [
      testCase "member fragments inherit xml:space from the documentation file"
      <| fun _ ->
        let xml =
          """<doc>
  <members xml:space="preserve">
    <member name="T:Spacing"><summary><c>a</c>   <c>b</c></summary></member>
  </members>
</doc>"""

        withXmlDoc xml (fun doc ->
          Expect.stringContains (getDoc (doc "T:Spacing")) "`a`   `b`" "preserve significant whitespace between tags")

      testCase "adjacent members, duplicate signatures and a forward inheritdoc reference"
      <| fun _ ->
        let members =
          """    <member name="T:Alias"><inheritdoc cref="T:Target"/></member><member name="T:Target"><summary>older</summary></member>
    <member name="T:Target"><summary>Use <c>x</c> &amp; y.</summary></member>
    <member name="T:Target"><param>missing attribute</param></member>"""

        withMembers members (fun doc ->
          let target = getDoc (doc "T:Target")
          Expect.stringContains target "Use `x` & y." "use the last valid definition and preserve inline markup"
          Expect.equal (getDoc (doc "T:Alias")) target "resolve the forward reference from the same index"

          Expect.equal
            (TipFormatter.formatDocumentationFromXmlDoc (doc "T:Missing") false (fun _ -> None))
            TipFormatter.TipFormatterResult.None
            "unknown signature")

      testCase "a malformed trailing member preserves complete documentation"
      <| fun _ ->
        let prefix =
          """    <member name="T:Good"><summary>First <c>symbol</c>.</summary></member>"""

        let malformed =
          """    <member name="T:Bad"><summary>Trailing symbol</something></member>"""

        withMembers prefix (fun good ->
          let expected = getDoc (good "T:Good")
          Expect.stringContains expected "First `symbol`." "the well-formed control renders inline code"

          withMembers (prefix + "\n" + malformed) (fun doc ->
            let format name = TipFormatter.formatDocumentationFromXmlDoc (doc name) false (fun _ -> None)

            Expect.equal
              (format "T:Good")
              (TipFormatter.TipFormatterResult.Success expected)
              "the complete member renders in full despite the malformed tail"

            Expect.equal (format "T:Bad") TipFormatter.TipFormatterResult.None "discard the incomplete member"))

      testCase "concurrent first requests all see the populated index"
      <| fun _ ->
        let members =
          [
            for i in 1..512 -> $"    <member name=\"T:Type{i}\"><summary>Summary {i}.</summary></member>"
          ]
          |> String.concat "\n"

        withMembers members (fun doc ->
          [| 1..32 |]
          |> Array.Parallel.iter (fun i ->
            let rendered = getDoc (doc $"T:Type{i}")
            Expect.stringContains rendered $"Summary {i}." "the requested member should be available"))

      testCase "cached file documentation uses the current request's link resolver"
      <| fun _ ->
        let members =
          """    <member name="T:A"><summary>See <see cref="T:Async`1"/>.</summary></member>
    <member name="T:B"><summary>Other member</summary></member>"""

        withMembers members (fun doc ->
          let plain = getDoc (doc "T:A")
          let linked = getDocWith true tryResolveAsyncCref (doc "T:A")
          Expect.stringContains linked "command:" "the cached member can render links"
          Expect.notEqual linked plain "formatting options belong to the request"
          getDoc (doc "T:B") |> ignore
          Expect.equal (getDoc (doc "T:A")) plain "revisiting a member preserves its documentation")
    ]

let allTests =
  testList
    "TipFormatter"
    [
      testCase "plain text descriptions still render entities and alternatives"
      <| fun _ ->
        let rendered =
          makeXmlDoc [| "<summary>x &lt; y -or- x &amp; y</summary>" |] |> getDoc

        Expect.stringContains rendered ">    x < y" "decode the first alternative"
        Expect.stringContains rendered "*or*" "render the separator"
        Expect.stringContains rendered ">    x & y" "decode the second alternative"

      testCase "resolve each documentation link in the remarks section once"
      <| fun _ ->
        let requests = ResizeArray<string>()

        let resolve cref =
          requests.Add(cref)
          Some(cref, "Example", "Target")

        let xml =
          makeXmlDoc
            [|
              """<summary>Summary</summary><remarks><see cref="T:First"/></remarks><remarks><see cref="T:Second"/></remarks>"""
            |]

        let rendered = getDocWith true resolve xml
        Expect.stringContains rendered "**Remarks**" "render the remarks section"
        Expect.sequenceEqual requests [ "T:First"; "T:Second" ] "resolve in document order"

      seeTests
      seeAlsoTests
      inheritDocTests
      cleanParameterDisplayTests
      fileDocTests
    ]
