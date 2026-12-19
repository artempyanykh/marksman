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

[<RequireQualifiedAccess>]
type PartialElement =
    | WikiLink of dest: option<WikiEncodedNode> * heading: option<WikiEncodedNode> * range: Range
    | InlineLink of
        text: option<TextNode> *
        path: option<UrlEncodedNode> *
        anchor: option<UrlEncodedNode> *
        range: Range
    | ReferenceLink of label: option<TextNode> * range: Range
    /// The name is absent right after the opening '#'
    | Tag of name: option<TextNode> * range: Range

    override this.ToString() =
        match this with
        | PartialElement.WikiLink(dest, heading, range) ->
            $"WL {range.Display}: dest={Node.fmtOptWiki dest}; heading={Node.fmtOptWiki heading}"
        | PartialElement.InlineLink(text, path, anchor, range) ->
            $"IL {range.Display}: text={Node.fmtOptText text}; path={Node.fmtOptUrl path}; anchor={Node.fmtOptUrl anchor}"
        | PartialElement.ReferenceLink(label, range) ->
            $"RL {range.Display}: label={Node.fmtOptText label}"
        | PartialElement.Tag(name, range) -> $"T {range.Display}: name={Node.fmtOptText name}"

module PartialElement =
    open FSharpPlus.Operators

    let range =
        function
        | PartialElement.WikiLink(_, _, range)
        | PartialElement.InlineLink(_, _, _, range)
        | PartialElement.ReferenceLink(_, range)
        | PartialElement.Tag(_, range) -> range

    let linkInLine (line: Line) (pos: Position) : option<PartialElement> =
        monad' {
            let! startCursor =
                match Line.toCursorAt pos line with
                | Some cursor -> Cursor.backward cursor
                | _ when Line.endsAt pos line -> Line.endCursor line
                | _ -> None

            // A closing bracket between an opening one and the cursor means the cursor is past
            // an element that's already complete.
            let! precedingPunct =
                startCursor
                |> Cursor.tryFindCharMatching Cursor.backward (fun c -> "[(])".Contains(c))
                |> Option.filter (fun cursor -> "[(".Contains(Cursor.char cursor))

            let lineRange = Line.range line

            match Cursor.backwardChar precedingPunct, Cursor.char precedingPunct with
            | Some '[', '[' -> // wiki
                let elementStart = Cursor.backward precedingPunct |> Option.get

                let findEnd =
                    Cursor.tryFindCharMatching Cursor.forward (fun c ->
                        Char.IsWhiteSpace(c) || c = ']' || c = '[' || c = ')' || c = '(')

                // No need to try to match ]] because then it would be a proper Element, not
                // just a partial one
                let inputEnd = Cursor.forward startCursor >>= findEnd

                let elementEnd =
                    match inputEnd with
                    | Some endCursor when (Cursor.char endCursor) = ']' -> Cursor.forward endCursor
                    | other -> other

                let elementRangeEnd =
                    elementEnd |>> Cursor.pos |> Option.defaultValue lineRange.End

                let elementRange = Range.Mk(Cursor.pos elementStart, elementRangeEnd)

                let dest, heading =
                    monad' {
                        let! inputStart =
                            (Cursor.forward precedingPunct)
                            |> Option.filter (fun x -> Cursor.pos x < elementRangeEnd)

                        let inputRangeStart = Cursor.pos inputStart

                        let inputRangeEnd =
                            inputEnd |>> Cursor.pos |> Option.defaultValue lineRange.End

                        let inputRange = Range.Mk(inputRangeStart, inputRangeEnd)

                        let inputNode =
                            let text = line.text.Substring(inputRange)
                            Node.mkText text inputRange

                        let url = Url.ofTextNode WikiEncoded.mkUnchecked inputNode
                        url.url, url.anchor
                    }
                    |> Option.defaultValue (None, None)


                PartialElement.WikiLink(dest, heading, elementRange)
            | _, '[' ->
                let elementStart = precedingPunct
                let inputStart = Cursor.forward precedingPunct

                let findEnd =
                    Cursor.tryFindCharMatching Cursor.forward (fun c ->
                        Char.IsWhiteSpace(c) || c = ']')

                let inputEnd = Cursor.forward startCursor >>= findEnd

                let elementEnd =
                    match inputEnd with
                    | Some endCursor when (Cursor.char endCursor) = ']' -> Cursor.forward endCursor
                    | other -> other

                let elementRangeEnd =
                    elementEnd |>> Cursor.pos |> Option.defaultValue lineRange.End

                let inputRange =
                    Range.Mk(
                        inputStart |>> Cursor.pos |> Option.defaultValue lineRange.End,
                        inputEnd |>> Cursor.pos |> Option.defaultValue lineRange.End
                    )

                let input =
                    if inputRange.IsEmpty() then
                        None
                    else
                        inputStart |> Option.map (fun _ -> line.text.Substring(inputRange))

                let inputNode = input |>> fun input -> Node.mkText input inputRange

                let elementRange = Range.Mk(Cursor.pos elementStart, elementRangeEnd)

                PartialElement.ReferenceLink(inputNode, elementRange)
            | _, '(' -> // "inline link"
                let findStartOrWs =
                    Cursor.tryFindCharMatching Cursor.backward (fun c ->
                        Char.IsWhiteSpace(c) || c = '[' || c = ']' || c = '(' || c = ')')

                let findStart =
                    Cursor.tryFindCharMatching Cursor.backward (fun c ->
                        c = '[' || c = ']' || c = '(' || c = ')')

                // Inline link can't have whitespace in the URL part. Short-circuit to exit
                let doubleCheckStart =
                    findStartOrWs startCursor
                    |> Option.defaultWith (fun () ->
                        failwith "Expected to find a cursor, found none")

                let! _ =
                    if Cursor.isBeforeOrAt doubleCheckStart precedingPunct then
                        Some()
                    else
                        None

                let precedingClosingBracket =
                    Cursor.backward precedingPunct
                    |> Option.filter (fun c -> Cursor.char c = ']')

                let potentialStart =
                    precedingClosingBracket >>= Cursor.backward >>= findStart

                let elementStart, textNode =
                    match potentialStart with
                    | Some c when Cursor.char c = '[' ->
                        // proper inline link start [...](
                        let textStart = Cursor.forward c
                        let textEnd = Cursor.backward precedingPunct

                        let textNode =
                            Option.map2
                                (fun s e ->
                                    let range = Range.Mk(Cursor.pos s, Cursor.pos e)
                                    let text = line.text.Substring(range)
                                    Node.mkText text range)
                                textStart
                                textEnd

                        c, textNode
                    | _ -> precedingPunct, None

                let findEnd =
                    Cursor.tryFindCharMatching Cursor.forward (fun c ->
                        Char.IsWhiteSpace(c) || c = '[' || c = ']' || c = '(' || c = ')')

                let labelStart = Cursor.forward precedingPunct
                let labelEnd = Cursor.forward startCursor >>= findEnd

                let labelRangeStart =
                    labelStart |>> Cursor.pos |> Option.defaultValue lineRange.End

                let labelRangeEnd =
                    labelEnd |>> Cursor.pos |> Option.defaultValue lineRange.End

                let labelRange = Range.Mk(labelRangeStart, labelRangeEnd)

                let labelNode =
                    if labelRange.IsEmpty() then
                        None
                    else
                        let text = line.text.Substring(labelRange)
                        Node.mkText text labelRange |> Some

                let path, anchor =
                    labelNode
                    |>> Url.ofTextNode UrlEncoded.mkUnchecked
                    |>> (fun url -> url.url, url.anchor)
                    |> Option.defaultValue (None, None)

                let elementEnd =
                    match labelEnd with
                    | Some endCursor when (Cursor.char endCursor) = ')' -> Cursor.forward endCursor
                    | other -> other

                let elementRangeEnd =
                    elementEnd |>> Cursor.pos |> Option.defaultValue lineRange.End

                let elementRange = Range.Mk(Cursor.pos elementStart, elementRangeEnd)

                PartialElement.InlineLink(textNode, path, anchor, elementRange)
            | _, _ -> return! None
        }

    let tagOpeningInLine (line: Line) (pos: Position) : option<PartialElement> =
        let potentialHash =
            (Line.toCursorAt pos line >>= Cursor.backward)
            // The cursor can be at EOF, so check the end of line
            |> Option.orElseWith (fun () -> Line.endCursor line)
            |> Option.map Cursor.char

        match potentialHash with
        | Some '#' -> Some(PartialElement.Tag(None, Range.Mk(pos, pos)))
        | _ -> None

    let inLine (line: Line) (pos: Position) : option<PartialElement> =
        let link = linkInLine line pos
        let tag () = tagOpeningInLine line pos

        link |> Option.orElseWith tag

    let inText (text: Text) (pos: Position) : option<PartialElement> =
        Line.ofPos text pos |> Option.bind (fun l -> inLine l pos)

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

    /// A link that is still being typed is replaced whole: its opening is written again
    /// before the completed slot and the closing it lacks comes after.
    let ofUnfinished (element: PartialElement) : option<Site> =
        let whole slot before after =
            Some {
                slot = slot
                range = PartialElement.range element
                before = before
                after = after
            }

        match element with
        | PartialElement.WikiLink(doc, None, _) ->
            whole (WikiDoc(Node.textOpt doc String.Empty)) "[[" "]]"
        | PartialElement.WikiLink(doc, Some heading, _) ->
            whole (WikiHeading(doc |> Option.map Node.text, heading.text)) "[[" "]]"
        | PartialElement.ReferenceLink(label, _) ->
            whole (Reference(Node.textOpt label String.Empty)) "[" "]"
        // Without the text part in brackets a parenthesis is unlikely to start a link
        | PartialElement.InlineLink(None, _, _, _) -> None
        | PartialElement.InlineLink(Some text, path, None, _) ->
            whole (InlinePath(Node.textOpt path String.Empty)) $"[{text.text}](" ")"
        | PartialElement.InlineLink(Some text, None, Some anchor, _) ->
            whole (InlineAnchor(None, anchor.text)) $"[{text.text}](#" ")"
        | PartialElement.InlineLink(Some text, Some path, Some anchor, _) ->
            whole (InlineAnchor(Some path.text, anchor.text)) $"[{text.text}](" ")"
        | PartialElement.Tag(name, range) ->
            Some {
                slot = Tag(Node.textOpt name String.Empty)
                range = range
                before = ""
                after = ""
            }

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

        let tagOpening () =
            line
            |> Option.bind (fun line -> PartialElement.tagOpeningInLine line pos)
            |> Option.bind ofUnfinished

        let finishedLink () = Cst.linkAtPos pos cst |> Option.bind (ofElement pos)

        let unfinishedLink () =
            line
            |> Option.bind (fun line -> PartialElement.linkInLine line pos)
            |> Option.bind ofUnfinished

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

    let findHeadingCandidates
        (folder: Folder)
        (srcDoc: Doc)
        (destPart: option<InternName>)
        (headingPart: string)
        : seq<Doc * string> =
        let targetDocs =
            destPart
            |> Option.map (FileLink.filterFuzzyMatchingDocs folder)
            |> Option.defaultValue [ srcDoc ]

        let targetDocs =
            if destPart.IsSome then
                targetDocs |> Seq.filter (fun d -> d <> srcDoc)
            else
                targetDocs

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
            Candidates.findHeadingCandidates folder srcDoc None input
            |> Seq.map (fun (_, heading) ->
                let text = "#" + WikiEncoded.raw (WikiEncoded.encode heading)
                mk heading text text)
        | WikiHeading(Some typedDoc, input) ->
            let name = InternName.mkUnchecked (Doc.id srcDoc) typedDoc

            Candidates.findHeadingCandidates folder srcDoc (Some name) input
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
            let docs =
                match InternName.mkChecked markdownExts (Doc.id srcDoc) input with
                | Some name -> Candidates.findDocCandidates folder srcDoc (Some name)
                | None when input.IsEmpty() -> Candidates.findDocCandidates folder srcDoc None
                | None -> Seq.empty

            docs
            |> Seq.map (fun doc ->
                let encoded = (relPath doc).AbsPathUrlEncode()
                { mk (relPath doc) encoded encoded with detail = nameUnlessPath doc })
        | InlineAnchor(None, input) ->
            Candidates.findHeadingCandidates folder srcDoc None input
            |> Seq.map (fun (_, heading) -> mk heading (Slug.str heading) (Slug.str heading))
        | InlineAnchor(Some path, input) ->
            match InternName.mkChecked markdownExts (Doc.id srcDoc) path with
            | None -> Seq.empty
            | Some name ->
                Candidates.findHeadingCandidates folder srcDoc (Some name) input
                |> Seq.map (fun (doc, heading) ->
                    let encoded = (relPath doc).AbsPathUrlEncode()

                    {
                        mk
                            $"{relPath doc} / {heading}"
                            $"{encoded}#{Slug.str heading}"
                            $"{encoded}#{heading}" with
                            detail = nameUnlessPath doc
                    })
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
