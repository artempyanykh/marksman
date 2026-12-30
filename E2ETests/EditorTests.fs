/// End-to-end tests of the published `marksman` binary through real editors.
///
/// PublishedBinaryTests speaks the protocol itself. Here an editor's own LSP client does:
/// it negotiates capabilities, syncs the text as it is typed, and applies what the server
/// answers, each in its own way. A test asks an editor to do what a user would and looks
/// at the outcome in the editor or in the notes it saved.
///
/// Each editor has a driver script in `editors/` that performs one operation on a copy of
/// the sample notes and exits. The operation comes in MARKSMAN_E2E_OPERATION, one item
/// per line: the name of the operation, the note to open, then the arguments. Positions
/// are zero-based. Lines the operation reports go to the file named by
/// MARKSMAN_E2E_OUTPUT. The operations are:
///
///   diagnostics                  reports the messages of the diagnostics shown for the note
///   definition LINE CHARACTER    jumps to the definition and reports `file:line` of the cursor
///   rename LINE CHARACTER NAME   renames the symbol and saves every changed note
///   complete TEXT                types TEXT on a new last line, accepts the first
///                                completion candidate and saves the note
module Marksman.E2E.EditorTests

open System
open System.Diagnostics
open System.IO
open System.Reflection
open System.Threading
open System.Threading.Tasks
open Xunit
open Xunit.Sdk

open Marksman.E2E.PublishedBinaryTests

/// When set, an editor that is missing fails its tests instead of skipping them. CI sets
/// it wherever it installs the editors, so that a broken installation can't pass quietly.
let private requireEditorsEnvVar = "MARKSMAN_E2E_REQUIRE_EDITORS"

let private editorsAreRequired =
    not (String.IsNullOrEmpty(Environment.GetEnvironmentVariable(requireEditorsEnvVar)))

type Editor =
    {
        name: string
        executable: string
        /// The script in `editors/` and the arguments that make the editor run it
        driver: string
        runDriver: string -> list<string>
    }

let private editors =
    [ { name = "neovim"
        executable = "nvim"
        driver = "neovim.lua"
        runDriver = fun driver -> [ "--headless"; "-u"; "NONE"; "-c"; $"luafile {driver}" ] }
      { name = "emacs"
        executable = "emacs"
        driver = "emacs.el"
        runDriver = fun driver -> [ "--batch"; "-Q"; "-l"; driver ] } ]

let private editorNamed (name: string) = editors |> List.find (fun editor -> editor.name = name)

let private tryFindOnPath (executable: string) : option<string> =
    let fileNames =
        if OperatingSystem.IsWindows() then
            [ executable + ".exe"; executable ]
        else
            [ executable ]

    let directories =
        (Environment.GetEnvironmentVariable("PATH")
         |> Option.ofObj
         |> Option.defaultValue "")
            .Split(Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries)

    Seq.allPairs directories fileNames
    |> Seq.map Path.Combine
    |> Seq.tryFind File.Exists

/// Runs a test once for the named editor. Without the editor or the published binary the
/// run is reported as skipped, unless MARKSMAN_E2E_REQUIRE_EDITORS is set: then the test
/// runs and fails on whatever is missing.
[<AttributeUsage(AttributeTargets.Method, AllowMultiple = true)>]
type EditorAttribute(name: string) as this =
    inherit DataAttribute()

    do
        let editor = editorNamed name

        if not editorsAreRequired then
            if String.IsNullOrEmpty(Environment.GetEnvironmentVariable(binaryEnvVar)) then
                this.Skip <-
                    $"{binaryEnvVar} is not set; run `make test` to test the published binary"
            else if Option.isNone (tryFindOnPath editor.executable) then
                this.Skip <- $"{editor.executable} is not installed"

    override _.GetData(_: MethodInfo) = [ [| box name |] ]

/// What an editor left behind: the lines the operation reported and the notes it worked on.
type EditorRun =
    { reported: list<string>
      notes: string }

    member this.NoteLines(fileName: string) : list<string> =
        File.ReadAllLines(Path.Combine(this.notes, fileName)) |> List.ofArray

    interface IDisposable with
        member this.Dispose() = Directory.Delete(Path.GetDirectoryName(this.notes), true)

/// Generous enough for a slow CI machine; an editor is normally done within a few seconds.
let private runTimeout = TimeSpan.FromMinutes(2.0)

/// Has the editor perform `operation` on `note` in a fresh copy of the sample notes.
let private perform
    (editorName: string)
    (operation: string)
    (note: string)
    (arguments: list<string>)
    : Task<EditorRun> =
    task {
        let editor = editorNamed editorName

        let executable =
            tryFindOnPath editor.executable
            |> Option.defaultWith (fun () ->
                failwith
                    $"{editor.executable} is not on the PATH, and {requireEditorsEnvVar} is set")

        let binary = Environment.GetEnvironmentVariable(binaryEnvVar)

        if String.IsNullOrEmpty(binary) then
            failwith $"{binaryEnvVar} is not set, and {requireEditorsEnvVar} is set"

        let runDir =
            Path.Combine(AppContext.BaseDirectory, "editor-runs", Guid.NewGuid().ToString("N"))

        let notes = Path.Combine(runDir, "notes")
        let output = Path.Combine(runDir, "output")

        let sampleNotes = Path.Combine(AppContext.BaseDirectory, "notes")
        Directory.CreateDirectory(notes) |> ignore

        for file in Directory.GetFiles(sampleNotes) do
            File.Copy(file, Path.Combine(notes, Path.GetFileName(file)))

        let startInfo =
            ProcessStartInfo(
                executable,
                editor.runDriver (Path.Combine(AppContext.BaseDirectory, "editors", editor.driver)),
                WorkingDirectory = notes,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                UseShellExecute = false
            )

        startInfo.Environment["MARKSMAN_E2E_OPERATION"] <-
            String.Join("\n", operation :: Path.Combine(notes, note) :: arguments)

        startInfo.Environment["MARKSMAN_E2E_OUTPUT"] <- output

        use editorProcess = Process.Start(startInfo)
        editorProcess.StandardInput.Close()
        let stdout = editorProcess.StandardOutput.ReadToEndAsync()
        let stderr = editorProcess.StandardError.ReadToEndAsync()

        use timeout = new CancellationTokenSource(runTimeout)

        try
            do! editorProcess.WaitForExitAsync(timeout.Token)
        with :? OperationCanceledException ->
            editorProcess.Kill(entireProcessTree = true)

        let! stdout = stdout
        let! stderr = stderr

        if timeout.IsCancellationRequested || editorProcess.ExitCode <> 0 then
            let outcome =
                if timeout.IsCancellationRequested then
                    "did not finish in time"
                else
                    $"exited with code {editorProcess.ExitCode}"

            failwith
                $"{editor.name} {outcome} on '{operation}'.\nstdout:\n{stdout}\nstderr:\n{stderr}"

        let reported =
            if File.Exists(output) then
                File.ReadAllLines(output) |> List.ofArray
            else
                []

        return { reported = reported; notes = notes }
    }

[<Theory>]
[<Editor("neovim")>]
[<Editor("emacs")>]
let diagnostics_brokenWikiLink (editor: string) =
    task {
        use! run = perform editor "diagnostics" "index.md" []

        // Emacs puts the source and the code of a diagnostic before its message
        let shown = Assert.Single(run.reported)
        Assert.EndsWith("Link to non-existent document 'seed-catalog'", shown)
    }

[<Theory>]
[<Editor("neovim")>]
[<Editor("emacs")>]
let definition_wikiLink (editor: string) =
    task {
        // On `guide` in "Read the [[guide]] first"
        use! run = perform editor "definition" "index.md" [ "4"; "12" ]

        Assert.Equal<string>([ "guide.md:0" ], run.reported)
    }

[<Theory>]
[<Editor("neovim")>]
[<Editor("emacs")>]
let rename_headingUpdatesLinksInOtherNotes (editor: string) =
    task {
        // On the heading "## Getting Started"
        use! run = perform editor "rename" "index.md" [ "2"; "5"; "First Steps" ]

        Assert.Contains("## First Steps", run.NoteLines("index.md"))

        Assert.Contains(
            "Loosen the soil before planting. Back to [[index#First Steps]]. #gardening",
            run.NoteLines("guide.md")
        )
    }

[<Theory>]
[<Editor("neovim")>]
[<Editor("emacs")>]
let completion_wikiLinkIsInserted (editor: string) =
    task {
        // Typed with the capital letter of the title: both editors narrow the candidates
        // themselves, by default with regard to case, against the title "Glossary".
        use! run = perform editor "complete" "index.md" [ "[[Glo" ]

        // notes/.marksman.toml asks for the "file-stem" style of wiki links
        Assert.Equal("[[glossary]]", run.NoteLines("index.md") |> List.last)
    }
