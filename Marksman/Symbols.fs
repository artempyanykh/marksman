module Marksman.Symbols

open Ionide.LanguageServerProtocol.Types

open Marksman.Misc
open Marksman.Names
open Marksman.Cst
open Marksman.Doc
open Marksman.Folder
open Marksman.Workspace

let headingToSymbolName (h: Node<Heading>) : string = $"H{h.data.level}: {Heading.name h.data}"

let tagToSymbolName (t: Node<Tag>) : string = $"Tag: {t.data.name.text}"

let tagToSymbolInfo (docUri: DocId) (t: Node<Tag>) : SymbolInformation =
    let name = tagToSymbolName t
    let kind = SymbolKind.String
    let location = { Uri = docUri.Uri; Range = t.range }

    let sym = {
        Name = name
        Kind = kind
        Location = location
        ContainerName = None
        Tags = None
        Deprecated = None
    }

    sym

let headingToSymbolInfo (docUri: DocId) (h: Node<Heading>) : SymbolInformation =
    let name = headingToSymbolName h
    let kind = SymbolKind.String
    let location = { Uri = docUri.Uri; Range = h.range }

    let sym = {
        Name = name
        Kind = kind
        Location = location
        ContainerName = None
        Tags = None
        Deprecated = None
    }

    sym

let rec tagToDocumentSymbol (t: Node<Tag>) : DocumentSymbol =
    let name = t.data.name.text
    let kind = SymbolKind.String
    let range = t.range

    {
        Name = name
        Detail = None
        Kind = kind
        Range = range
        SelectionRange = range
        Children = None
        Tags = None
        Deprecated = None
    }

let rec headingToDocumentSymbol (isEmacs: bool) (cst: Cst) (h: Node<Heading>) : DocumentSymbol =
    let name = Heading.name h.data
    let kind = SymbolKind.String
    let range = h.data.scope
    let selectionRange = h.range

    let toDocumentSymbol (e: Element) : option<DocumentSymbol> =
        match e with
        | H h -> Some(headingToDocumentSymbol isEmacs cst h)
        | T t -> Some(tagToDocumentSymbol t)
        | _ -> None

    let children =
        Cst.children cst (H h)
        |> Array.map toDocumentSymbol
        |> Array.collect Option.toArray

    let children =
        if Array.isEmpty children then
            None
        // Emacs' imenu with consult/counsel/etc. doesn't allow selecting intermediate
        // nodes that have children. As a workaround we add a '.' this node.
        else if isEmacs then
            let thisHeading = {
                Name = "."
                Detail = None
                Kind = kind
                Range = selectionRange
                SelectionRange = selectionRange
                Children = None
                Tags = None
                Deprecated = None
            }

            Some(Array.append [| thisHeading |] children)
        else
            Some children

    {
        Name = name
        Detail = None
        Kind = kind
        Range = range
        SelectionRange = selectionRange
        Children = children
        Tags = None
        Deprecated = None
    }

let docSymbols
    (hierarchy: bool)
    (isEmacs: bool)
    (doc: Doc)
    : U2<array<SymbolInformation>, array<DocumentSymbol>> =
    if hierarchy then
        let cst = Doc.cst doc
        let topLevelHeadings = Cst.topLevelHeadings cst

        topLevelHeadings
        |> Seq.map (headingToDocumentSymbol isEmacs cst)
        |> Array.ofSeq
        |> U2.C2
    else
        let elements = Doc.cst doc |> Cst.elements

        let allHeadings =
            elements
            |> Seq.choose Element.asHeading
            |> Seq.map (headingToSymbolInfo (Doc.id doc))
            |> Array.ofSeq

        let allTags =
            elements
            |> Seq.choose Element.asTag
            |> Seq.map (tagToSymbolInfo (Doc.id doc))
            |> Array.ofSeq

        Array.append allHeadings allTags |> U2.C1

let workspaceSymbols (query: string) (ws: Workspace) : array<SymbolInformation> =
    seq {
        for folder in Workspace.folders ws do
            for doc in Folder.docs folder do
                let elements = Doc.cst doc |> Cst.elements

                let matchingHeadingSymbols =
                    elements
                    |> Seq.choose Element.asHeading
                    |> Seq.filter (headingToSymbolName >> query.IsSubSequenceOf)
                    |> Seq.map (headingToSymbolInfo (Doc.id doc))

                let matchingTagSymbols =
                    elements
                    |> Seq.choose Element.asTag
                    |> Seq.filter (tagToSymbolName >> query.IsSubSequenceOf)
                    |> Seq.map (tagToSymbolInfo (Doc.id doc))

                yield! Seq.append matchingHeadingSymbols matchingTagSymbols
    }
    |> Array.ofSeq
