module Marksman.Helpers

open System
open System.Runtime.InteropServices
open Ionide.LanguageServerProtocol.Types
open Marksman.Config
open Snapper
open Marksman.Misc
open Marksman.Paths
open Marksman.Names
open Marksman.Doc
open Marksman.Folder
open Marksman.CodeActions

let pathToUri (path: string) = $"file://{path}"

let dummyRoot =
    if RuntimeInformation.IsOSPlatform(OSPlatform.Windows) then
        "c:/"
    else
        "/"

let dummyRootUri = pathToUri dummyRoot

let dummyRootPath pathComps = dummyRoot + (pathComps |> String.concat "/")

let pathComps (path: string) = path.TrimStart('/').Split("/") |> List.ofArray

let mkFolderId str =
    let root = AbsPath.ofSystem str
    let uri = AbsPath.toUri root
    UriWith.mkRoot uri

let mkDocId folderId str =
    let path = LocalPath.ofSystem str
    DocId(UriWith.mkRooted folderId path)

let checkInlineSnapshot (fmt: 'a -> string) (things: seq<'a>) (snapshot: seq<string>) =
    let lines = Seq.map (fun x -> (fmt x).Lines()) things |> Seq.concat

    lines.ShouldMatchInlineSnapshot(snapshot)

/// Splits text with a single `<|>` cursor marker into the text without the marker and the
/// position the marker was at.
let withCursor (markedText: string) : string * Position =
    let marker = "<|>"
    let offset = markedText.IndexOf(marker)

    if offset < 0 || markedText.IndexOf(marker, offset + 1) >= 0 then
        failwith $"Expected exactly one {marker} in: {markedText}"

    let content = markedText.Remove(offset, marker.Length)
    let lineStart = content.LastIndexOf('\n', max 0 (offset - 1)) + 1
    let line = content.AsSpan(0, offset).Count('\n')
    content, Position.Mk(line, offset - lineStart)

/// The position of the `<|>` cursor marker inside `markedSnippet`, a piece of the document's text
/// that occurs in it exactly once. For fixtures shared by several tests.
let cursorIn (doc: Doc) (markedSnippet: string) : Position =
    let snippet, cursorInSnippet = withCursor markedSnippet
    let content = (Doc.text doc).content.ReplaceLineEndings("\n")
    let offset = content.IndexOf(snippet)

    if offset < 0 || content.IndexOf(snippet, offset + 1) >= 0 then
        failwith $"Expected exactly one occurrence of the snippet in the document: {snippet}"

    let _, snippetStart = withCursor (content.Insert(offset, "<|>"))

    if cursorInSnippet.Line = 0u then
        Position.Mk(
            int snippetStart.Line,
            int snippetStart.Character + int cursorInSnippet.Character
        )
    else
        Position.Mk(int snippetStart.Line + int cursorInSnippet.Line, int cursorInSnippet.Character)

let applyDocumentAction (doc: Doc) (action: DocumentAction) : string =
    let before, after = (Doc.text doc).Cutout(action.edit)

    before + action.newText + after

let stripMargin (str: string) =
    let lines = str.Lines()

    lines
    |> Array.map (fun line -> System.Text.RegularExpressions.Regex.Replace(line, "^[\s]*\|", ""))
    |> concatLines

let stripMarginTrim (str: string) = stripMargin (str.Trim())

type FakeDoc =
    class
        static member Mk(content: string, ?path: string, ?root: string, ?config: Config) : Doc =
            let text = Text.mkText content
            let path = defaultArg path "fake.md"
            let pathUri = pathToUri (dummyRootPath (pathComps path))
            let root = Option.map pathComps root |> Option.defaultValue []
            let rootUri = dummyRootPath root |> pathToUri
            let config = defaultArg config Config.Default

            let docId =
                DocId(UriWith.mkRooted (UriWith.mkRoot rootUri) (LocalPath.ofUri pathUri))

            Doc.mk (ParserSettings.OfConfig(config)) docId None text

        static member Mk(contentLines: array<string>, ?path: string, ?config: Config) : Doc =
            let content = String.concat System.Environment.NewLine contentLines
            FakeDoc.Mk(content, ?path = path, ?config = config)
    end

type FakeFolder =
    class
        static member Mk(docs: seq<Doc>, ?config: Config.Config) : Folder =
            let folderId = UriWith.mkRoot dummyRootUri
            Folder.multiFile "dummy" folderId docs config
    end

/// The documents of the folder that a reference by `name` may mean, wherever it is made.
let docsNamed (name: string) (folder: Folder) : seq<Doc> =
    let anyDoc = Folder.docs folder |> Seq.head
    Folder.filterDocsByName (InternName.mkUnchecked (Doc.id anyDoc) name) folder
