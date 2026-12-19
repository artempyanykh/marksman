module Marksman.Cst

open System

open FSharpPlus.Operators
open Ionide.LanguageServerProtocol.Types

open Marksman.Misc
open Marksman.Names
open Marksman.Paths

type Node<'A> = { text: string; range: Range; data: 'A }

type TextNode = Node<unit>
type UrlEncodedNode = Node<UrlEncoded>
type WikiEncodedNode = Node<WikiEncoded>

module Node =
    let mk text range inner = { text = text; range = range; data = inner }
    let mkText text range : TextNode = mk text range ()
    let asText node = mkText node.text node.range
    let text node = node.text
    let textOpt nodeOpt def = Option.map text nodeOpt |> Option.defaultValue def
    let range node = node.range
    let data node = node.data
    let inner node = node.data
    let fmtText (node: TextNode) : string = $"{node.text} @ {node.range.Display}"
    let fmtUrl (node: UrlEncodedNode) : string = $"{node.text} @ {node.range.Display}"
    let fmtWiki (node: WikiEncodedNode) : string = $"{node.text} @ {node.range.Display}"

    let fmtOptText (node: option<TextNode>) : string = fmtOption fmtText node
    let fmtOptUrl (node: option<UrlEncodedNode>) : string = fmtOption fmtUrl node
    let fmtOptWiki (node: option<WikiEncodedNode>) : string = fmtOption fmtWiki node

type WikiLink = { doc: option<WikiEncodedNode>; heading: option<WikiEncodedNode> }

type WikiDest =
    | WTitle of string
    | WPath of InternPath

module WikiDest =
    let encode wd =
        match wd with
        | WTitle t -> WikiEncoded.encode t
        | WPath p ->
            let relPath = (InternPath.toRel >> RelPath.toSystem) p
            relPath.EncodePathForWiki() |> WikiEncoded.mkUnchecked

module WikiLink =
    let destDoc (dest: WikiLink) : option<WikiEncoded> = dest.doc |> Option.map Node.data

    let destHeading (dest: WikiLink) : option<WikiEncoded> = dest.heading |> Option.map Node.data

    let fmt (wl: WikiLink) : string =
        let lines = ResizeArray()

        wl.doc
        |> Option.iter (fun d -> $"doc={d.text}; {d.range.Display}" |> lines.Add)

        wl.heading
        |> Option.iter (fun h -> $"head={h.text}; {h.range.Display}" |> lines.Add)

        String.Join(Environment.NewLine, lines)

    let render
        (doc: option<WikiEncoded>)
        (heading: option<WikiEncoded>)
        (includeBraces: bool)
        : string =
        let docText = doc |> Option.map WikiEncoded.raw |> Option.defaultValue ""

        let renderHeading h = "#" + (WikiEncoded.raw h)

        let headingText =
            heading
            |> Option.map renderHeading

            |> Option.defaultValue ""

        let linkText = $"{docText}{headingText}"
        if includeBraces then $"[[{linkText}]]" else linkText

    let contentRange ({ doc = doc; heading = heading }: WikiLink) =
        match Option.map Node.range doc, Option.map Node.range heading with
        | None, None -> None
        | Some _ as range, None -> range
        | None, (Some _ as range) -> range
        | Some docRange, Some headingRange ->
            Some { Start = docRange.Start; End = headingRange.End }

[<RequireQualifiedAccess>]
type MdLink =
    // inline
    | IL of text: TextNode * url: option<UrlEncodedNode> * title: option<TextNode>
    // reference full
    | RF of text: TextNode * label: TextNode
    // reference collapsed
    | RC of label: TextNode
    // reference shortcut
    | RS of label: TextNode

type Url<'T> = {
    url: Option<Node<'T>>
    anchor: Option<Node<'T>>
} with

    override this.ToString() : string =
        let parts =
            [
                this.url
                |> Option.map (fun x -> x.text, x.range)
                |> Option.map (fun (text, range) -> $"docUrl={text} @ {range.Display}")
                |> Option.toList
                this.anchor
                |> Option.map (fun x -> x.text, x.range)
                |> Option.map (fun (text, range) -> $"anchor={text} @ {range.Display}")
                |> Option.toList
            ]
            |> List.concat

        String.Join(';', parts)

module Url =
    let anchor (x: Url<'T>) = x.anchor

    let ofTextNode (coder: string -> 'T) (url: TextNode) : Url<'T> =
        let offsetHash = url.text.IndexOf('#')

        if offsetHash < 0 then
            let url = Node.mk url.text url.range (coder url.text)
            { url = Some url; anchor = None }
        else if offsetHash = 0 then
            let text = url.text.TrimStart('#')
            let range = { url.range with Start = url.range.Start.NextChar(1) }
            let anchor = Node.mk text range (coder text)
            { url = None; anchor = Some anchor }
        else
            let docText = url.text.Substring(0, offsetHash)

            let docRange = { url.range with End = url.range.Start.NextChar(offsetHash) }

            let docUrl = Node.mk docText docRange (coder docText)

            let anchorText = url.text.Substring(offsetHash + 1)

            let anchorRange = { url.range with Start = url.range.Start.NextChar(offsetHash + 1) }

            let anchor = Node.mk anchorText anchorRange (coder anchorText)

            { url = Some docUrl; anchor = Some anchor }

    let ofUrlNode (url: UrlEncodedNode) : Url<UrlEncoded> =
        ofTextNode UrlEncoded.mkUnchecked (Node.asText url)

module MdLink =
    let fmt (ml: MdLink) : string =
        match ml with
        | MdLink.IL(label, url, title) ->
            let fmtLabel = Node.fmtText label
            let fmtUrl = Option.map Node.fmtUrl url |> Option.defaultValue "∅"
            let fmtTitle = Option.map Node.fmtText title |> Option.defaultValue "∅"
            $"IL: label={fmtLabel}; url={fmtUrl}; title={fmtTitle}"
        | MdLink.RF(text, label) ->
            let fmtText = Node.fmtText text
            let fmtLabel = Node.fmtText label
            $"RF: text={fmtText}; label={fmtLabel}"
        | MdLink.RC label ->
            let fmtLabel = Node.fmtText label
            $"RC: label={fmtLabel}"
        | MdLink.RS label ->
            let fmtLabel = Node.fmtText label
            $"RS: label={fmtLabel}"

    let referenceLabel =
        function
        | MdLink.RF(_, label)
        | MdLink.RC label
        | MdLink.RS label -> Some label
        | MdLink.IL _ -> None

    let renderInline text path anchor =
        let text = text |> Option.defaultValue String.Empty
        let path = path |> Option.defaultValue String.Empty

        let anchor =
            anchor
            |> Option.map (fun x -> "#" + x)
            |> Option.defaultValue String.Empty

        $"[{text}]({path}{anchor})"

type MdLinkDef = { label: TextNode; url: UrlEncodedNode; title: option<TextNode> }

module MdLinkDef =
    let mk label url title = { label = label; url = url; title = title }

    let normalizedLabel t = LinkLabel.ofString (Node.text t.label)

    let label t = t.label
    let labelContent t = Node.text t.label

    let titleContent t = t.title |> Option.map Node.text

    let urlContent t = Node.text t.url

    let fmt (mld: MdLinkDef) =
        let fmtLabel = Node.fmtText mld.label
        let fmtUrl = Node.fmtUrl mld.url

        let fmtTitle =
            mld.title |> Option.map Node.fmtText |> Option.defaultValue "∅"

        $"label={fmtLabel}; url={fmtUrl}; title={fmtTitle}"

    let name (mld: MdLinkDef) = mld.label |> Node.text

    let toAbstract (mdDef: MdLinkDef) : Ast.MdLinkDef = {
        label = mdDef.label.text
        url = mdDef.url.data
    }


type Tag = { name: TextNode }

module Tag =
    let fmt (t: Tag) = $"name={t.name.text}; range={t.name.range.Display}"

type Element =
    | H of Node<Heading>
    | WL of Node<WikiLink>
    | ML of Node<MdLink>
    | MLD of Node<MdLinkDef>
    | T of Node<Tag>
    | YML of TextNode

    member this.Range =
        match this with
        | H n -> n.range
        | WL n -> n.range
        | ML n -> n.range
        | MLD n -> n.range
        | T n -> n.range
        | YML n -> n.range

and Heading = {
    level: int
    isTitle: bool
    title: TextNode
    disambiguation: option<string>
    scope: Range
}

let rec private fmtElement =
    function
    | H h -> fmtHeading h
    | WL x -> fmtWikiLink x
    | ML l -> fmtMdLink l
    | MLD r -> fmtMdLinkDef r
    | T t -> fmtTag t
    | YML y -> Node.fmtText y

and private fmtHeading node =
    let inner = node.data

    let l1 =
        $"H{inner.level}: range={node.range.Display}; scope={inner.scope.Display}"

    let l2 = $"  text=`{node.text}`"

    let l3 = $"  title=`{inner.title.text}` @ {inner.title.range.Display}"

    String.Join(Environment.NewLine, [| l1; l2; l3 |])

and private fmtWikiLink node =
    let first = $"WL: {node.text}; {node.range.Display}"
    let rest = (indentFmt WikiLink.fmt) node.data
    String.Join(Environment.NewLine, [ first; rest ])

and private fmtMdLink node =
    let first = $"ML: {node.text} @ {node.range.Display}"
    let rest = (indentFmt MdLink.fmt) node.data
    String.Join(Environment.NewLine, [ first; rest ])

and private fmtMdLinkDef node =
    let first = $"MLD: {node.text} @ {node.range.Display}"
    let rest = (indentFmt MdLinkDef.fmt) node.data
    String.Join(Environment.NewLine, [ first; rest ])

and private fmtTag node = $"T: {Tag.fmt node.data} @ {node.range.Display}"

module Heading =
    let fmt = fmtHeading

    let name (heading: Heading) : string = Node.text heading.title

    let slug (heading: Heading) : Slug =
        match heading.disambiguation with
        | None -> name heading
        | Some d -> $"{name heading}-{d}"
        |> Slug.ofString

    let isTitle (heading: Heading) = heading.isTitle

    let range (heading: Heading) : Range = heading.title.range

    let scope (heading: Heading) : Range = heading.scope

    let toAbstract (cHead: Heading) : Ast.Heading = {
        level = cHead.level
        isTitle = cHead.isTitle
        text = cHead.title.text
        id = slug cHead
    }


module Element =
    let fmt = fmtElement

    let range (el: Element) = el.Range

    let rangeStart (el: Element) = el.Range.Start

    let text =
        function
        | H n -> n.text
        | WL n -> n.text
        | ML n -> n.text
        | MLD n -> n.text
        | T n -> n.text
        | YML n -> n.text

    let asHeading =
        function
        | H h -> Some h
        | _ -> None

    let asWikiLink =
        function
        | WL ref -> Some ref
        | _ -> None

    let asLinkDef =
        function
        | MLD def -> Some def
        | _ -> None

    let asTag =
        function
        | T tag -> Some tag
        | _ -> None

    let isDecl =
        function
        | WL _
        | ML _
        | T _ -> false
        | YML _
        | H _
        | MLD _ -> true

    let isLink =
        function
        | WL _
        | ML _ -> true
        | H _
        | MLD _
        | T _
        | YML _ -> false

    let isTitle el =
        asHeading el |>> Node.data |>> Heading.isTitle
        |> Option.defaultValue false

    let private getNodeOptData nodeOpt =
        Option.map (fun ({ data = data }: Node<'A>) -> data) nodeOpt

    let private getNodeOptText nodeOpt =
        Option.map (fun ({ text = text }: Node<'A>) -> text) nodeOpt

    let toAbstract (cel: Element) : option<Ast.Element> =
        match cel with
        | H { data = cHead } -> Heading.toAbstract cHead |> Ast.Element.H |> Some
        | WL { data = cWiki } ->
            let doc = getNodeOptData cWiki.doc |>> WikiEncoded.decode
            let heading = getNodeOptData cWiki.heading |>> WikiEncoded.decode
            Ast.Element.WL { doc = doc; heading = heading } |> Some
        | ML { data = mdLink } ->
            match mdLink with
            | MdLink.IL(text, url, _) ->
                let urlNode = url |>> Url.ofUrlNode

                let url =
                    urlNode >>= (fun x -> x.url) |>> (fun x -> UrlEncoded.decode x.data)

                let anchor =
                    urlNode >>= (fun x -> x.anchor)
                    |>> (fun x -> UrlEncoded.decode x.data)

                Ast.Element.ML { text = text.text; url = url; anchor = anchor }
                |> Some
            | MdLink.RF(text, label) -> Ast.Element.MR(Ast.Full(text.text, label.text)) |> Some
            | MdLink.RC label -> Ast.Element.MR(Ast.Collapsed(label.text)) |> Some
            | MdLink.RS label -> Ast.Element.MR(Ast.Shortcut(label.text)) |> Some
        | MLD { data = mdDef } -> MdLinkDef.toAbstract mdDef |> Ast.Element.MLD |> Some
        | T { data = tag } -> Ast.Element.T(Ast.Tag tag.name.text) |> Some
        | YML _ -> None

type Cst = { elements: Element[]; childMap: Map<Element, Element[]> }

module Cst =
    let elements (cst: Cst) : Element[] = cst.elements

    let children cst el = Map.tryFind el cst.childMap |> Option.defaultValue [||]

    let topLevelHeadings (cst: Cst) =
        // Collect headings which are not nested under any other headings
        // E.g.
        // ## L2
        // # L1
        // ## L3
        // Top level: L2, L1
        let go (revHeads, level) =
            function
            | H heading ->
                if heading.data.level <= level then
                    heading :: revHeads, heading.data.level
                else
                    revHeads, level
            | _ -> revHeads, level

        let revTopLevel, _ = Array.fold go ([], 999) (elements cst)
        List.rev revTopLevel

    // TODO: speed this up. We can do faster search since the elements are ordered by their position/scope
    let elementAtPos (pos: Position) (cst: Cst) : option<Element> =
        Array.tryFind (fun el -> (Element.range el).ContainsInclusive(pos)) (elements cst)

    /// The link the position is in. A position right after a link is not in it: there
    /// the next link starts, or a new element is being typed.
    let linkAtPos (pos: Position) (cst: Cst) : option<Element> =
        let isAtPos el =
            let range = Element.range el
            range.Start <= pos && pos < range.End

        let wikiLink =
            elements cst
            |> Array.tryFind (function
                | WL _ as el -> isAtPos el
                | _ -> false)

        let mdLink () =
            elements cst
            |> Array.tryFind (function
                | ML _ as el -> isAtPos el
                | _ -> false)

        wikiLink |> Option.orElseWith mdLink
