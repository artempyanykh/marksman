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
    open FSharpPlus.Operators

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

    /// Reads the link the cursor is in when it lacks its closing brackets, which keeps
    /// the parser from recognising it. The nearest bracket left of the cursor has to
    /// open the link, and what is typed of the link ends at the first whitespace or
    /// bracket from the cursor on. Gives the link as it would parse once closed, and
    /// the brackets that close it.
    let private unfinishedLink (line: Line) (pos: Position) : option<Element * string> =
        let isBracket (c: char) = "[]()".Contains(c)
        let isBracketOrSpace (c: char) = Char.IsWhiteSpace(c) || isBracket c

        let node (start: Position) (end_: Position) (data: string -> 'T) : Node<'T> =
            let range = Range.Mk(start, end_)
            let text = line.text.Substring(range)
            Node.mk text range (data text)

        monad' {
            let! beforeCursor = Line.cursorBefore pos line
            let! opening = Cursor.tryFindCharMatching Cursor.backward isBracket beforeCursor
            let openingPos = Cursor.pos opening
            let inputStart = openingPos.NextChar(1)

            // What is typed of the link goes on from the cursor until `isAfterInput`
            let inputEnd (isAfterInput: char -> bool) : Position =
                Cursor.forward beforeCursor
                >>= Cursor.tryFindCharMatching Cursor.forward isAfterInput
                |>> Cursor.pos
                |> Option.defaultValue (Line.range line).End

            // A URL has no whitespace, so after whitespace a parenthesis is an ordinary one
            let isUrlSoFar =
                line.text.Substring(Range.Mk(inputStart, pos))
                |> Seq.forall (Char.IsWhiteSpace >> not)

            match Cursor.backward opening, Cursor.char opening with
            | Some outer, '[' when Cursor.char outer = '[' ->
                let end_ = inputEnd isBracketOrSpace

                let target =
                    Url.ofTextNode WikiEncoded.mkUnchecked (node inputStart end_ ignore)

                let link = { doc = target.url; heading = target.anchor }
                return WL(node (Cursor.pos outer) end_ (fun _ -> link)), "]]"
            | _, '[' ->
                let end_ = inputEnd (fun c -> Char.IsWhiteSpace(c) || c = ']')
                let label = node inputStart end_ ignore
                return ML(node openingPos end_ (fun _ -> MdLink.RS label)), "]"
            | Some textClosing, '(' when Cursor.char textClosing = ']' && isUrlSoFar ->
                // The text of the link has to come in brackets right before
                let! textOpening =
                    Cursor.backward textClosing
                    >>= Cursor.tryFindCharMatching Cursor.backward isBracket
                    |> Option.filter (fun cursor -> Cursor.char cursor = '[')

                let textStart = Cursor.pos textOpening
                let end_ = inputEnd isBracketOrSpace
                let text = node (textStart.NextChar(1)) (Cursor.pos textClosing) ignore
                let url = node inputStart end_ UrlEncoded.mkUnchecked
                return ML(node textStart end_ (fun _ -> MdLink.IL(text, Some url, None))), ")"
            | _ -> return! None
        }

    /// A link that is still being typed is replaced whole: what is typed of it around
    /// the slot is written again, followed by the closing it lacks.
    let ofUnfinishedLink (line: Line) (pos: Position) : option<Site> =
        monad' {
            let! link, closing = unfinishedLink line pos
            let typed = Element.range link
            let! inLink = ofElement pos link

            // Of the closing a first bracket may be there already
            let hasClosing =
                Line.toCursorAt typed.End line
                |> Option.exists (fun cursor -> Cursor.char cursor = closing[0])

            let end_ = if hasClosing then typed.End.NextChar(1) else typed.End
            let typedBetween start end_ = line.text.Substring(Range.Mk(start, end_))

            return {
                slot = inLink.slot
                range = Range.Mk(typed.Start, end_)
                before = typedBetween typed.Start inLink.range.Start
                after = typedBetween inLink.range.End typed.End + closing
            }
        }

    /// A `#` right before the cursor opens a tag whose name is yet to be typed,
    /// when it stands where the parser would take a tag.
    let ofTagOpening (line: Line) (pos: Position) : option<Site> =
        Line.cursorBefore pos line
        |> Option.filter (fun cursor ->
            Cursor.char cursor = '#'
            && Cursor.backwardChar cursor
               |> Option.forall Parser.Markdown.canPrecedeTag)
        |> Option.map (fun _ -> {
            slot = Tag String.Empty
            range = Range.Mk(pos, pos)
            before = ""
            after = ""
        })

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

    /// The link to `doc` as a path from the root.
    let private absoluteLink (doc: Doc) : string =
        (Doc.pathFromRoot doc |> RelPath.toSystem).AbsPathUrlEncode()

    /// The path typed in a relative link, split like a shell does to complete it: the
    /// directory, which is kept as typed, and the start of a name to look for in it.
    let private splitTypedRelativePath (typedPath: string) : string * string =
        let typedDir, typedName =
            match typedPath.LastIndexOf('/') with
            | -1 -> "", typedPath
            | slash -> typedPath.Substring(0, slash + 1), typedPath.Substring(slash + 1)

        if typedName = "." || typedName = ".." then
            typedPath + "/", ""
        else
            typedDir, typedName

    /// The link to `doc` as a path from the directory `dir`, when it is in or below it.
    let private linkBelow (dir: RootedRelPath) (doc: Doc) : option<string> =
        let fromDir = RootedRelPath.relativeFrom dir (Doc.id doc).Path

        match LocalPath.components (Rel fromDir) |> Array.tryHead with
        | Some ".." -> None
        | _ -> Some((RelPath.toSystem fromDir).RelPathUrlEncode())

    /// The documents the path typed in an inline link may complete to, each with the
    /// link it is written as. The typed path is read the way it is when resolved. After
    /// `./` or `../` it is relative to the source document and is completed like a path
    /// in a shell: the documents in or below the typed directory whose path continues
    /// the typed name, written after the directory as typed. Otherwise documents match
    /// loosely and links are written from the root.
    let findInlinePathCandidates
        (folder: Folder)
        (srcDoc: Doc)
        (typedPath: string)
        : seq<Doc * string> =
        let markdownExts =
            (Folder.configOrDefault folder).CoreMarkdownFileExtensions()

        let srcId = Doc.id srcDoc

        match InternName.mkChecked markdownExts srcId typedPath with
        | None -> Seq.empty
        | Some name ->
            match InternName.tryAsPath name, RootedRelPath.directory srcId.Path with
            | Some(ExactRel _), Some srcDir ->
                let typedDir, typedName = splitTypedRelativePath typedPath
                // The typed path may or may not be encoded
                let typedDirLink = typedDir.RelPathUrlEncode()
                let typedNameLink = typedName.RelPathUrlEncode()

                let dir =
                    LocalPath.tryOfSystem (typedDir.UrlDecode())
                    |> Option.bind (RootedRelPath.combine srcDir)

                let linkContinuingTypedPath doc =
                    dir
                    |> Option.bind (fun dir -> linkBelow dir doc)
                    |> Option.filter (fun link ->
                        link.StartsWith(typedNameLink, StringComparison.OrdinalIgnoreCase))
                    |> Option.map (fun link -> doc, typedDirLink + link)

                findDocCandidates folder srcDoc None
                |> Seq.choose linkContinuingTypedPath
            | _ ->
                findDocCandidates folder srcDoc (Some name)
                |> Seq.map (fun doc -> doc, absoluteLink doc)

    let findHeadingCandidates (targetDocs: seq<Doc>) (headingPart: string) : seq<Doc * string> =
        let inputSlug = Slug.ofString headingPart

        // We are not interested in completing titles as headings
        let asHeader =
            function
            | Syms.Sym.Def(Syms.Header _ as header) -> Some header
            | _ -> None

        let matchingHeadings (destDoc: Doc) =
            destDoc.Structure.ChooseSymbols(asHeader)
            |> Seq.collect snd
            |> Seq.choose Element.asHeading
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

        let asMatchingLinkDef =
            function
            | Syms.Sym.Def(Syms.LinkDef label) when LinkLabel.isSubSequenceOf inputLabel label ->
                Some label
            | _ -> None

        srcDoc.Structure.ChooseSymbols(asMatchingLinkDef)
        |> Seq.collect snd
        |> Seq.choose Element.asLinkDef
        |> Seq.sortBy Node.range
        |> Seq.map Node.data

    let findTagCandidates (folder: Folder) (input: string) : seq<string * int> =
        let inputLower = input.ToLowerInvariant()

        let asMatchingTag =
            function
            | Syms.Sym.Tag(Syms.Tag name) when
                inputLower.IsSubSequenceOf(name.ToLowerInvariant()) && input <> name
                ->
                Some name
            | _ -> None

        Folder.docs folder
        |> Seq.collect (fun doc -> doc.Structure.ChooseSymbols(asMatchingTag))
        |> Seq.groupBy fst
        // A tag is used as many times as it has elements
        |> Seq.map (fun (name, uses) -> name, uses |> Seq.sumBy (snd >> Set.count))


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
