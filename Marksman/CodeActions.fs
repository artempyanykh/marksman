module Marksman.CodeActions

open type System.Environment

open FSharpPlus
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Logging

open Marksman.Misc
open Marksman.Paths
open Marksman.Names
open Marksman.Doc
open Marksman.Folder
open Marksman.Refs
open Marksman.Toc
open Marksman.Structure
open Marksman.Syms
open Marksman.Config

let private logger = LogProvider.getLoggerByName "CodeActions"

type DocumentAction = { name: string; newText: string; edit: Range }

let documentEdit range text documentUri : WorkspaceEdit =
    let textEdit = { NewText = text; Range = range }

    let workspaceChanges = Map.ofList [ documentUri, [| textEdit |] ]

    {
        Changes = Some workspaceChanges
        DocumentChanges = None
        ChangeAnnotations = None
    }

type CreateFileAction = { name: string; newFileUri: DocumentUri }

let createFile newFileUri : WorkspaceEdit =
    let createFile: CreateFile = {
        Kind = "create"
        Uri = newFileUri
        Options = None
        AnnotationId = None
    }

    {
        Changes = None
        DocumentChanges = Some [| U4.C2 createFile |]
        ChangeAnnotations = None
    }

let tableOfContentsInner
    (includeLevels: array<int>)
    (indent: Indent)
    (doc: Doc)
    : DocumentAction option =
    match TableOfContents.mk includeLevels (Doc.cst doc) with
    | Some toc ->
        let rendered = TableOfContents.render (Indent.render indent) toc
        let existingRange = TableOfContents.detect (Doc.text doc)

        let isSame =
            existingRange
            |> Option.map (Doc.text doc).Substring
            |> Option.map (TableOfContents.isSame rendered)
            |> Option.defaultValue false

        if isSame then
            None
        else
            let name =
                match existingRange with
                | None -> "Create a Table of Contents"
                | _ -> "Update the Table of Contents"

            let insertionPoint =
                match existingRange with
                | Some range -> Replacing range
                | None -> TableOfContents.insertionPoint doc

            logger.trace (
                Log.setMessage "Determining table of contents insertion point"
                >> Log.addContext "insertionPoint" insertionPoint
                >> Log.addContext "existing" existingRange
                >> Log.addContext "text" rendered
            )

            let isEmpty lineNumber = (Doc.text doc).LineContent(lineNumber).IsWhitespace()

            let emptyLine = NewLine + NewLine
            let lineBreak = NewLine

            let editRange, newLinesBefore, newLinesAfter =
                match insertionPoint with
                | DocumentBeginning ->
                    let after =
                        if isEmpty (int Text.documentBeginning.Start.Line) then
                            ""
                        else
                            emptyLine

                    Text.documentBeginning, "", after

                | Replacing range ->
                    let startLine = int range.Start.Line

                    let before =
                        if startLine <= 0 || isEmpty (startLine - 1) then "" else emptyLine

                    let after = if isEmpty (int range.End.Line + 1) then "" else emptyLine

                    range, before, after

                | After range ->
                    let lastLine = int range.End.Line
                    let lineAfterLast = lastLine + 1
                    let newRange = Range.Mk(lineAfterLast, 0, lineAfterLast, 0)

                    let before = if isEmpty lastLine then "" else lineBreak
                    let after = if isEmpty lineAfterLast then lineBreak else emptyLine

                    newRange, before, after


            let text = $"{newLinesBefore}{rendered}{newLinesAfter}"

            Some { name = name; newText = text; edit = editRange }

    | _ -> None


let tableOfContents
    (_range: Range)
    (_context: CodeActionContext)
    (config: Config)
    (doc: Doc)
    : DocumentAction option =
    let includeLevels = config.CaTocInclude()
    let indent = config.CaTocIndent()
    tableOfContentsInner includeLevels indent doc

let createMissingFile
    (range: Range)
    (_context: CodeActionContext)
    (doc: Doc)
    (folder: Folder)
    : CreateFileAction option =
    let configuredExts = (Folder.configuredMarkdownExts folder)

    let pos = range.Start

    monad' {
        let! atPos = Doc.cst doc |> Cst.Cst.linkAtPos pos

        // Check only the document part: a missing section still belongs to an
        // existing file and must not offer a create-file action.
        let! symAtPos = doc.Structure |> Structure.tryFindSymbolForConcrete atPos

        let! docAtPos =
            match symAtPos with
            | Sym.Ref(CrossRef r) -> Some(r.Doc)
            | _ -> None

        let matchingDocuments =
            Folder.filterDocsByName (InternName.mkUnchecked doc.Id docAtPos) folder

        // Early return if the file exists
        do! guard (Seq.isEmpty matchingDocuments)

        let! internPath = InternName.tryAsPath { name = docAtPos; src = doc.Id }

        let relPath =
            InternPath.toRel internPath
            |> RelPath.toSystem
            |> ensureMarkdownExt configuredExts
            |> RelPath

        let path = RootPath.append (Folder.rootPath folder) relPath
        let filename = AbsPath.filename path
        let uri = AbsPath.toUri path

        // create the file
        { name = $"Create `{filename}`"; newFileUri = uri }
    }
