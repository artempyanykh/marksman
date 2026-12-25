module Marksman.Index

open Ionide.LanguageServerProtocol.Types

open Marksman.Cst
open Marksman.Misc

// TODO: get rid of this; use Structure directly
type Index = {
    titles: array<Node<Heading>>
    headings: array<Node<Heading>>
    wikiLinks: array<Node<WikiLink>>
    mdLinks: array<Node<MdLink>>
    linkDefs: array<Node<MdLinkDef>>
    tags: array<Node<Tag>>
    yamlFrontMatter: option<TextNode>
}

module Index =
    let ofCst (cels: Cst.Element[]) : Index =
        let titles = ResizeArray()
        let wikiLinks = ResizeArray()
        let headings = ResizeArray()
        let mdLinks = ResizeArray()
        let linkDefs = ResizeArray()
        let tags = ResizeArray()
        let mutable yaml = None

        for el in cels do
            match el with
            | H hn ->
                if Heading.isTitle hn.data then
                    titles.Add(hn)

                headings.Add(hn)
            | WL wl -> wikiLinks.Add(wl)
            | ML ml -> mdLinks.Add(ml)
            | MLD linkDef -> linkDefs.Add(linkDef)
            | T t -> tags.Add(t)
            | YML yml -> yaml <- Some yml

        let titles = titles.ToArray()
        let wikiLinks = wikiLinks.ToArray()
        let mdLinks = mdLinks.ToArray()
        let linkDefs = linkDefs.ToArray()
        let headings = headings.ToArray()
        let tags = tags.ToArray()

        {
            titles = titles
            headings = headings
            wikiLinks = wikiLinks
            mdLinks = mdLinks
            linkDefs = linkDefs
            tags = tags
            yamlFrontMatter = yaml
        }

    let titles index = index.titles

    let title = titles >> Array.tryHead

    let wikiLinks index = index.wikiLinks

    let mdLinks index = index.mdLinks

    let links index =
        Seq.append (wikiLinks index |> Seq.map WL) (mdLinks index |> Seq.map ML)

    let tags index = index.tags

    let filterLinkDefs (pred: LinkLabel -> bool) index =
        index.linkDefs
        |> Seq.filter (fun { data = ld } -> pred (MdLinkDef.normalizedLabel ld))

    let headings index = index.headings

    let linkAtPos (pos: Position) index =
        let matching el =
            let range = Node.range el
            range.Start <= pos && pos < range.End

        let fromWiki () = Array.tryFind matching index.wikiLinks |> Option.map WL
        let fromMd () = Array.tryFind matching index.mdLinks |> Option.map ML

        fromWiki () |> Option.orElseWith fromMd
