module Marksman.Compl

open System
open FSharpPlus.GenericBuilders
open Ionide.LanguageServerProtocol.Logging
open Ionide.LanguageServerProtocol.Types

open Marksman.Misc
open Marksman.Paths
open Marksman.Names
open Marksman.Refs
open Marksman.Text
open Marksman.Cst
open Marksman.Doc
open Marksman.Config
open Marksman.Folder

let private logger = LogProvider.getLoggerByName "Compl"

/// What the cursor is completing, with what has been typed of it so far.
type Slot =
    | WikiDoc of input: string
    | WikiHeading of doc: option<string> * input: string
    | Reference of input: string
    | InlinePath of input: string
    | InlineAnchor of path: option<string> * input: string
    | Tag of input: string

/// Where a completion goes. A candidate is turned into text for the slot, and the edit
/// replaces `range` with that text put between `before` and `after`.
type Site = { slot: Slot; range: Range; before: string; after: string }

module Site =
    /// In a finished link or tag only the slot under the cursor is replaced.
    let ofElement (pos: Position) (element: Element) : option<Site> =
        let only slot range = Some { slot = slot; range = range; before = ""; after = "" }

        let rangeOrCursor node =
            node
            |> Option.map Node.range
            |> Option.defaultValue (Range.Mk(pos, pos))

        match element with
        | WL { data = { doc = doc; heading = None } } ->
            only (WikiDoc(Node.textOpt doc String.Empty)) (rangeOrCursor doc)
        | WL { data = { doc = None; heading = Some heading } } ->
            // The `#` char that precedes the heading is replaced with it
            only (WikiHeading(None, heading.text)) {
                heading.range with
                    Start = heading.range.Start.PrevChar(1)
            }
        | WL { data = { doc = Some doc; heading = Some heading } } ->
            if doc.range.ContainsInclusive(pos) then
                only (WikiDoc doc.text) doc.range
            else
                only
                    (WikiHeading(Some doc.text, heading.text))
                    (Range.Mk(doc.range.Start, heading.range.End))
        | ML { data = MdLink.RF(_, label) }
        | ML { data = MdLink.RC label }
        | ML { data = MdLink.RS label } -> only (Reference label.text) label.range
        | ML { data = MdLink.IL(_, url, _) } ->
            let path, anchor =
                match url |> Option.map Url.ofUrlNode with
                | Some url -> url.url, url.anchor
                | None -> None, None

            match path, anchor with
            | path, None -> only (InlinePath(Node.textOpt path String.Empty)) (rangeOrCursor path)
            | None, Some anchor -> only (InlineAnchor(None, anchor.text)) anchor.range
            | Some path, Some anchor ->
                if path.range.ContainsInclusive(pos) then
                    only (InlinePath path.text) path.range
                else
                    only
                        (InlineAnchor(Some path.text, anchor.text))
                        (Range.Mk(path.range.Start, anchor.range.End))
        | T { data = { name = name } } -> only (Tag name.text) name.range
        | H _
        | MLD _
        | YML _ -> None

    /// Finds the link the cursor is in when its closing brackets are missing, so the
    /// parser did not recognise it. Looks left of the cursor for the nearest bracket,
    /// which has to be an opening one, and right of it for where the typed text ends.
    /// Such a link is replaced whole: its opening is written again before the completed
    /// slot and the closing it lacks comes after.
    let ofUnfinishedLink (line: Line) (pos: Position) : option<Site> =
        let lineNo = int pos.Line
        let content = line.text.Substring(Line.range line)
        let cursor = int pos.Character

        let isBracket (c: char) = "[]()".Contains(c)

        let opening =
            if cursor < 1 || cursor > content.Length then
                -1
            else
                content.LastIndexOfAny([| '['; ']'; '('; ')' |], cursor - 1)

        let inputStart = opening + 1

        // The typed text ends at `isAfterInput` or at the end of the line. A closing
        // bracket right after it is replaced together with the element.
        let site (start: int) (isAfterInput: char -> bool) (closing: char) toSlot =
            let inputEnd =
                seq { cursor .. content.Length - 1 }
                |> Seq.tryFind (fun i -> isAfterInput content[i])
                |> Option.defaultValue content.Length

            let closes = inputEnd < content.Length && content[inputEnd] = closing
            let end_ = if closes then inputEnd + 1 else inputEnd

            let input = content.Substring(inputStart, inputEnd - inputStart)

            let slot, before, after = toSlot input

            {
                slot = slot
                range = Range.Mk(lineNo, start, lineNo, end_)
                before = before
                after = after
            }

        // `doc#heading`, where either part may be missing
        let split (input: string) : option<string> * option<string> =
            match input.IndexOf('#') with
            | -1 -> Some input, None
            | 0 -> None, Some(input.TrimStart('#'))
            | hash -> Some(input.Substring(0, hash)), Some(input.Substring(hash + 1))

        if opening < 0 then
            None
        else if content[opening] = '[' && opening > 0 && content[opening - 1] = '[' then
            site (opening - 1) (fun c -> Char.IsWhiteSpace(c) || isBracket c) ']' (fun input ->
                match split input with
                | doc, None -> WikiDoc(Option.defaultValue String.Empty doc), "[[", "]]"
                | doc, Some heading -> WikiHeading(doc, heading), "[[", "]]")
            |> Some
        else if content[opening] = '[' then
            site opening (fun c -> Char.IsWhiteSpace(c) || c = ']') ']' (fun input ->
                Reference input, "[", "]")
            |> Some
        else if content[opening] = '(' then
            // The text part of an inline link: `[text](`
            let textStart =
                if opening >= 2 && content[opening - 1] = ']' then
                    let bracket =
                        content.LastIndexOfAny([| '['; ']'; '('; ')' |], opening - 2)

                    if bracket >= 0 && content[bracket] = '[' then
                        Some(bracket + 1)
                    else
                        None
                else
                    None

            // A URL has no whitespace, so whitespace before the cursor means this is
            // an ordinary parenthesis
            let hasWhitespace =
                content.Substring(inputStart, cursor - inputStart)
                |> Seq.exists Char.IsWhiteSpace

            match textStart with
            | Some textStart when not hasWhitespace ->
                let text = content.Substring(textStart, opening - 1 - textStart)

                site
                    (textStart - 1)
                    (fun c -> Char.IsWhiteSpace(c) || isBracket c)
                    ')'
                    (fun input ->
                        match split input with
                        | path, None ->
                            InlinePath(Option.defaultValue String.Empty path), $"[{text}](", ")"
                        | None, Some anchor -> InlineAnchor(None, anchor), $"[{text}](#", ")"
                        | path, Some anchor -> InlineAnchor(path, anchor), $"[{text}](", ")")
                |> Some
            | _ -> None
        else
            None

    /// A `#` right before the cursor opens a tag whose name is yet to be typed.
    let ofTagOpening (line: Line) (pos: Position) : option<Site> =
        let content = line.text.Substring(Line.range line)
        let cursor = int pos.Character

        if cursor >= 1 && cursor <= content.Length && content[cursor - 1] = '#' then
            Some {
                slot = Tag String.Empty
                range = Range.Mk(pos, pos)
                before = ""
                after = ""
            }
        else
            None

    /// Finished elements come from the syntax tree; elements being typed don't parse and
    /// are found by scanning the line. An unfinished link wins over a tag because `[[#f`
    /// contains what parses as the tag `#f`.
    let atPos (doc: Doc) (pos: Position) : option<Site> =
        let cst = Doc.cst doc
        let line = Line.ofPos (Doc.text doc) pos

        let finishedTag () =
            Cst.elements cst
            // Inclusive because we want to cover cases when the cursor is right after the tag's end
            |> Array.tryFind (function
                | T { data = { name = name } } -> (Node.range name).ContainsInclusive(pos)
                | _ -> false)
            |> Option.bind (ofElement pos)

        let tagOpening () = line |> Option.bind (fun line -> ofTagOpening line pos)

        let finishedLink () = Cst.linkAtPos pos cst |> Option.bind (ofElement pos)

        let unfinishedLink () = line |> Option.bind (fun line -> ofUnfinishedLink line pos)

        finishedLink ()
        |> Option.orElseWith unfinishedLink
        |> Option.orElseWith finishedTag
        |> Option.orElseWith tagOpening

module CompletionHelpers =
    let wikiTargetLink (config: Config) (doc: Doc) : WikiDest =
        let docPath = Doc.pathFromRoot doc

        match config.ComplWikiStyle() with
        | TitleSlug -> Slug.str (Doc.name doc) |> WTitle
        | FileStem ->
            let name = docPath |> RelPath.filenameStem
            WPath(Approx(RelPath name))
        | FilePathStem ->
            let relPath =
                CanonDocPath.mk (config.CoreMarkdownFileExtensions()) docPath
                |> CanonDocPath.toRel

            WPath(ExactAbs(RootedRelPath.mk (Doc.rootPath doc) (Rel relPath)))


module Candidates =
    let findDocCandidates (folder: Folder) (srcDoc: Doc) (destPart: option<InternName>) : seq<Doc> =
        let candidates =
            match destPart with
            | None -> Folder.docs folder
            | Some name -> FileLink.filterFuzzyMatchingDocs folder name

        candidates |> Seq.filter (fun d -> d <> srcDoc)

    /// The documents the path typed in an inline link may complete to, each with the
    /// text it is written as. The typed path is read the way it is when resolved. After
    /// `./` or `../` it is relative to the source document: documents are written relative,
    /// and only those are offered whose path continues the typed one. Otherwise documents
    /// match loosely and are written from the root.
    let findInlinePathCandidates
        (folder: Folder)
        (srcDoc: Doc)
        (typedPath: string)
        : seq<Doc * string> =
        let markdownExts =
            (Folder.configOrDefault folder).CoreMarkdownFileExtensions()

        let srcPath = (Doc.id srcDoc).Path

        match InternName.mkChecked markdownExts (Doc.id srcDoc) typedPath with
        | None -> Seq.empty
        | Some name ->
            match InternName.tryAsPath name, RootedRelPath.directory srcPath with
            | Some(ExactRel _), Some srcDir ->
                let urlEncoded (parts: seq<string>) =
                    parts |> Seq.map (fun part -> part.UrlEncode()) |> String.concat "/"

                let written doc =
                    let fromSrc =
                        RootedRelPath.relativeFrom srcDir (Doc.id doc).Path
                        |> Rel
                        |> LocalPath.components
                        |> urlEncoded

                    // Without a leading dot the path would not be read as relative
                    if fromSrc.StartsWith("../") then fromSrc else "./" + fromSrc

                // The typed path may or may not be encoded
                let typed =
                    typedPath.Split('/')
                    |> Seq.map (fun part -> part.UrlDecode())
                    |> urlEncoded

                findDocCandidates folder srcDoc None
                |> Seq.map (fun doc -> doc, written doc)
                |> Seq.filter (fun (_, written) ->
                    written.StartsWith(typed, StringComparison.OrdinalIgnoreCase))
            | _ ->
                findDocCandidates folder srcDoc (Some name)
                |> Seq.map (fun doc ->
                    doc, (Doc.pathFromRoot doc |> RelPath.toSystem).AbsPathUrlEncode())

    let findHeadingCandidates (targetDocs: seq<Doc>) (headingPart: string) : seq<Doc * string> =
        let inputSlug = Slug.ofString headingPart

        let matchingHeadings destDoc =
            seq {
                for sym, els in Structure.Structure.symbolsWithConcrete (Doc.structure destDoc) do
                    match sym with
                    // We are not interested in completing titles as headings
                    | Syms.Sym.Def(Syms.Header _) -> yield! els |> Seq.choose Element.asHeading
                    | _ -> ()
            }
            |> Seq.map (fun { data = h } -> Heading.name h)
            |> Seq.filter (fun h -> Slug.isSubSequence inputSlug (Slug.ofString h))
            // There may be several headings with the same name.
            // Remove duplicates in completion candidates
            |> Set.ofSeq

        let prepareForDoc d =
            let headings = matchingHeadings d
            let docWithHeadings = headings |> Seq.map (fun h -> d, h)
            docWithHeadings

        targetDocs |> Seq.collect prepareForDoc

    let findLinkDefCandidates (srcDoc: Doc) (input: string) : seq<MdLinkDef> =
        let inputLabel = LinkLabel.ofString input

        seq {
            for sym, els in Structure.Structure.symbolsWithConcrete (Doc.structure srcDoc) do
                match sym with
                | Syms.Sym.Def(Syms.LinkDef label) when LinkLabel.isSubSequenceOf inputLabel label ->
                    yield! els |> Seq.choose Element.asLinkDef
                | _ -> ()
        }
        |> Seq.sortBy Node.range
        |> Seq.map Node.data

    let findTagCandidates (folder: Folder) (input: string) : seq<string * int> =
        let inputLower = input.ToLowerInvariant()

        seq {
            for doc in Folder.docs folder do
                for sym, els in Structure.Structure.symbolsWithConcrete (Doc.structure doc) do
                    match sym with
                    | Syms.Sym.Tag(Syms.Tag tagName) when
                        inputLower.IsSubSequenceOf(tagName.ToLowerInvariant())
                        && not (input.Equals(tagName))
                        ->
                        // The tag is used as many times as it has elements
                        yield tagName, Set.count els
                    | _ -> ()
        }
        |> Seq.groupBy fst
        |> Seq.map (fun (tagName, uses) -> tagName, Seq.sumBy snd uses)


/// A candidate as it is shown and written for a slot. The editor narrows the list by
/// matching what is typed against `filterText`, or the label when there is none.
type Proposal = {
    label: string
    detail: option<string>
    documentation: option<string>
    newText: string
    filterText: option<string>
}

module Proposal =
    let private mk label newText filterText = {
        label = label
        detail = None
        documentation = None
        newText = newText
        filterText = Some filterText
    }

    let forSlot (folder: Folder) (srcDoc: Doc) (slot: Slot) : seq<Proposal> =
        let config = Folder.configOrDefault folder
        let markdownExts = config.CoreMarkdownFileExtensions()

        let wikiTarget doc =
            CompletionHelpers.wikiTargetLink config doc
            |> WikiDest.encode
            |> WikiEncoded.raw

        let relPath doc = Doc.pathFromRoot doc |> RelPath.toSystem

        let nameUnlessPath doc =
            Some(Doc.name doc) |> Option.filter (fun name -> name <> relPath doc)

        match slot with
        | WikiDoc input ->
            let name = InternName.mkUnchecked (Doc.id srcDoc) input

            Candidates.findDocCandidates folder srcDoc (Some name)
            |> Seq.map (fun doc -> {
                mk (Doc.name doc) (wikiTarget doc) (Doc.name doc) with
                    detail = Some(relPath doc)
            })
        | WikiHeading(None, input) ->
            Candidates.findHeadingCandidates [ srcDoc ] input
            |> Seq.map (fun (_, heading) ->
                let text = "#" + WikiEncoded.raw (WikiEncoded.encode heading)
                mk heading text text)
        | WikiHeading(Some typedDoc, input) ->
            let name = InternName.mkUnchecked (Doc.id srcDoc) typedDoc

            let docs = Candidates.findDocCandidates folder srcDoc (Some name)

            Candidates.findHeadingCandidates docs input
            |> Seq.map (fun (doc, heading) -> {
                mk
                    $"{Doc.name doc} / {heading}"
                    $"{wikiTarget doc}#{WikiEncoded.raw (WikiEncoded.encode heading)}"
                    // The editor matches against what is typed, which is not the target's link text
                    $"{typedDoc}#{heading}" with
                    detail = Some(relPath doc)
            })
        | Reference input ->
            Candidates.findLinkDefCandidates srcDoc input
            |> Seq.map (fun def ->
                let label = MdLinkDef.labelContent def

                {
                    mk label label label with
                        detail = MdLinkDef.titleContent def
                        documentation = Some(MdLinkDef.urlContent def)
                })
        | InlinePath input ->
            Candidates.findInlinePathCandidates folder srcDoc input
            |> Seq.map (fun (doc, target) -> {
                mk (relPath doc) target target with
                    detail = nameUnlessPath doc
            })
        | InlineAnchor(None, input) ->
            Candidates.findHeadingCandidates [ srcDoc ] input
            |> Seq.map (fun (_, heading) -> mk heading (Slug.str heading) (Slug.str heading))
        | InlineAnchor(Some path, input) ->
            Candidates.findInlinePathCandidates folder srcDoc path
            |> Seq.collect (fun (doc, target) ->
                Candidates.findHeadingCandidates [ doc ] input
                |> Seq.map (fun (_, heading) -> {
                    mk
                        $"{relPath doc} / {heading}"
                        $"{target}#{Slug.str heading}"
                        $"{target}#{heading}" with
                        detail = nameUnlessPath doc
                }))
        | Tag input ->
            Candidates.findTagCandidates folder input
            // IDEA: since we have numUsages we could provide sort text that would sort based on usages.
            |> Seq.map (fun (tag, numUsages) -> {
                label = tag
                detail = Some $"{numUsages} usages"
                documentation = None
                newText = tag
                filterText = None
            })

    let toCompletionItem (site: Site) (proposal: Proposal) : CompletionItem =
        let inSite text = site.before + text + site.after

        {
            CompletionItem.Create(proposal.label) with
                Detail = proposal.detail
                Documentation = proposal.documentation |> Option.map U2.C1
                TextEdit = Some(U2.C1 { Range = site.range; NewText = inSite proposal.newText })
                FilterText = proposal.filterText |> Option.map inSite
                Kind = Some CompletionItemKind.Reference
        }

let findCandidatesInDoc (folder: Folder) (doc: Doc) (pos: Position) : seq<CompletionItem> =
    match Site.atPos doc pos with
    | None ->
        logger.trace (Log.setMessage "No completion point found")
        Seq.empty
    | Some site ->
        logger.trace (Log.setMessage "Found completion point" >> Log.addContext "site" site)

        Proposal.forSlot folder doc site.slot
        |> Seq.map (Proposal.toCompletionItem site)
