/// End-to-end tests of the published `marksman` binary on the sample notes in `notes/`.
///
/// The published binary is trimmed and packed into a single file, which can break it in ways
/// that the in-process tests cannot see (e.g. the trimmer removing code that is only reached
/// via reflection). These tests therefore talk to the real binary the way an editor does.
module Marksman.E2E.PublishedBinaryTests

open System
open System.IO
open System.Threading.Tasks
open Newtonsoft.Json.Linq
open Xunit

open Marksman.E2E.LspSession

let private binaryEnvVar = "MARKSMAN_E2E_BINARY"

/// A test that needs the published binary. `make test` publishes the binary and points
/// MARKSMAN_E2E_BINARY at it; without the variable (e.g. plain `dotnet test`) the test is
/// reported as skipped.
type PublishedBinaryFactAttribute() as this =
    inherit FactAttribute()

    do
        if String.IsNullOrEmpty(Environment.GetEnvironmentVariable(binaryEnvVar)) then
            this.Skip <- $"{binaryEnvVar} is not set; run `make test` to test the published binary"

let private notesDir = Path.Combine(AppContext.BaseDirectory, "notes")
let private noteUri (fileName: string) = Uri(Path.Combine(notesDir, fileName)).AbsoluteUri
let private note (fileName: string) = {| uri = noteUri fileName |}
let private at (line: int) (character: int) = {| line = line; character = character |}

let private fileNames (uris: seq<JToken>) =
    uris
    |> Seq.map (fun uri -> Uri(uri.Value<string>()).Segments |> Array.last)
    |> Seq.distinct
    |> Seq.sort
    |> List.ofSeq

/// Starts the server on the sample notes and completes the LSP handshake.
/// Returns the session together with the server's response to `initialize`.
let private startSession () : Task<LspSession * JToken> =
    task {
        let session =
            new LspSession(Environment.GetEnvironmentVariable(binaryEnvVar))

        let notesUri = Uri(notesDir).AbsoluteUri

        let! initializeResult =
            session.Request(
                "initialize",
                {| processId = Environment.ProcessId
                   rootUri = notesUri
                   workspaceFolders = [| {| uri = notesUri; name = "notes" |} |]
                   capabilities = JObject() |}
            )

        do! session.Notify("initialized", JObject())
        return session, initializeResult
    }

/// Opens a sample note in the server the way an editor does and returns its text.
let private openNote (session: LspSession) (fileName: string) : Task<string> =
    task {
        let text = File.ReadAllText(Path.Combine(notesDir, fileName))

        do!
            session.Notify(
                "textDocument/didOpen",
                {| textDocument =
                    {| uri = noteUri fileName
                       languageId = "markdown"
                       version = 1
                       text = text |} |}
            )

        return text
    }

[<PublishedBinaryFact>]
let config_projectFileIsApplied () =
    task {
        let! session, initializeResult = startSession ()
        use _ = session

        // notes/.marksman.toml asks for incremental (2) text sync; the default is full (1).
        let textSyncKind =
            initializeResult.SelectToken("capabilities.textDocumentSync.change")

        Assert.Equal(2, textSyncKind.Value<int>())
    }

[<PublishedBinaryFact>]
let diagnostics_brokenWikiLink () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        let! diagnostics = session.DiagnosticsFor("index.md")

        let messages = diagnostics.SelectTokens("[*].message") |> Seq.map string

        Assert.Equal<string>([ "Link to non-existent document 'seed-catalog'" ], messages)
    }

[<PublishedBinaryFact>]
let definition_wikiLink () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        // On `guide` in "Read the [[guide]] first"
        let! definition =
            session.Request(
                "textDocument/definition",
                {| textDocument = note "index.md"; position = at 4 12 |}
            )

        Assert.Equal<string>([ "guide.md" ], fileNames (definition.SelectTokens("..uri")))
    }

[<PublishedBinaryFact>]
let references_heading () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        // On the "## Getting Started" heading, which guide.md links to
        let! references =
            session.Request(
                "textDocument/references",
                {| textDocument = note "index.md"
                   position = at 2 5
                   context = {| includeDeclaration = false |} |}
            )

        Assert.Equal<string>([ "guide.md" ], fileNames (references.SelectTokens("..uri")))
    }

[<PublishedBinaryFact>]
let hover_wikiLink () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        let! hover =
            session.Request(
                "textDocument/hover",
                {| textDocument = note "index.md"; position = at 4 12 |}
            )

        Assert.StartsWith("# Planting Guide", hover.SelectToken("contents.value").Value<string>())
    }

[<PublishedBinaryFact>]
let workspaceSymbols_titles () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        let! symbols = session.Request("workspace/symbol", {| query = "H1" |})

        let names = symbols.SelectTokens("[*].name") |> Seq.map string |> Seq.sort

        Assert.Equal<string>([ "H1: Garden Notes"; "H1: Glossary"; "H1: Planting Guide" ], names)
    }

[<PublishedBinaryFact>]
let completion_afterIncrementalEdit () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! text = openNote session "index.md"

        // Start a wiki link on a new last line, sending only the inserted text.
        let lastLine = text.Split('\n').Length - 1

        do!
            session.Notify(
                "textDocument/didChange",
                {| textDocument = {| uri = noteUri "index.md"; version = 2 |}
                   contentChanges =
                    [| {| range = {| start = at lastLine 0; ``end`` = at lastLine 0 |}
                          text = "[[" |} |] |}
            )

        let! completion =
            session.Request(
                "textDocument/completion",
                {| textDocument = note "index.md"; position = at lastLine 2 |}
            )

        let insertedTexts =
            completion.SelectTokens("items[*].textEdit.newText")
            |> Seq.map string
            |> List.ofSeq

        // notes/.marksman.toml limits completion to 2 candidates of the "file-stem" style.
        Assert.Equal(2, insertedTexts.Length)

        Assert.All(
            insertedTexts,
            fun text -> Assert.Contains(text, [ "[[index]]"; "[[guide]]"; "[[glossary]]" ])
        )
    }

[<PublishedBinaryFact>]
let codeAction_tableOfContents () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        let! codeActions =
            session.Request(
                "textDocument/codeAction",
                {| textDocument = note "index.md"
                   range = {| start = at 0 0; ``end`` = at 0 0 |}
                   context = {| diagnostics = JArray() |} |}
            )

        let tableOfContents =
            codeActions.SelectToken("$[?(@.title == 'Create a Table of Contents')]..newText")
            |> string

        // notes/.marksman.toml limits the table of contents to heading levels 1 and 2.
        Assert.Contains("[Getting Started](#getting-started)", tableOfContents)
        Assert.DoesNotContain("Tools", tableOfContents)
    }

[<PublishedBinaryFact>]
let rename_headingUpdatesLinks () =
    task {
        let! session, _ = startSession ()
        use _ = session
        let! _ = openNote session "index.md"

        let! workspaceEdit =
            session.Request(
                "textDocument/rename",
                {| textDocument = note "index.md"
                   position = at 2 5
                   newName = "First Steps" |}
            )

        // The heading itself and the `[[index#Getting Started]]` link in guide.md
        let editedFiles =
            (workspaceEdit["changes"] :?> JObject).Properties()
            |> Seq.map (fun edits -> JValue(edits.Name) :> JToken)
            |> fileNames

        let newTexts = workspaceEdit.SelectTokens("..newText") |> Seq.map string

        Assert.Equal<string>([ "guide.md"; "index.md" ], editedFiles)
        Assert.Equal<string>([ "First Steps"; "First Steps" ], newTexts)
    }

[<PublishedBinaryFact>]
let didDeleteFiles_severalFilesAtOnce () =
    task {
        let! session, _ = startSession ()
        use _ = session

        do!
            session.Notify(
                "workspace/didDeleteFiles",
                {| files = [| note "guide.md"; note "glossary.md" |] |}
            )

        let! symbols = session.Request("workspace/symbol", {| query = "" |})

        Assert.Equal<string>([ "index.md" ], fileNames (symbols.SelectTokens("..uri")))
    }

[<PublishedBinaryFact>]
let shutdown_exitsCleanly () =
    task {
        let! session, _ = startSession ()
        use _ = session

        let! exitCode = session.ShutdownAndExit()

        Assert.Equal(0, exitCode)
    }
