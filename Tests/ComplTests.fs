module Marksman.ComplTests

open Ionide.LanguageServerProtocol.Types
open Xunit
open Snapper

open Marksman.Helpers
open Marksman.Compl
open Marksman.Doc
open Marksman.Folder
open Marksman.Misc
open Marksman.Text

/// Checks the completion site of the element being typed at `<|>`, found by scanning the
/// text and not from the syntax tree; nothing is `[]`.
let checkUnfinished (markedText: string) (expected: list<string>) =
    let content, cursor = withCursor markedText

    let site =
        Line.ofPos (Text.mkText content) cursor
        |> Option.bind (fun line ->
            Site.ofUnfinishedLink line cursor
            |> Option.orElseWith (fun () -> Site.ofTagOpening line cursor))

    let fmt (site: Site) = $"%A{site.slot} {site.range.Display} {site.before}…{site.after}"

    checkInlineSnapshot fmt (Option.toList site) expected


module UnfinishedWiki =
    [<Fact>]
    let empty () = checkUnfinished "<|>" []

    [<Fact>]
    let emptyEof () = checkUnfinished "[[<|>" [ "WikiDoc \"\" (0,0)-(0,2) [[…]]" ]

    [<Fact>]
    let emptyEol () = checkUnfinished "[[<|>\n" [ "WikiDoc \"\" (0,0)-(0,2) [[…]]" ]

    [<Fact>]
    let emptyNonEol () = checkUnfinished "[[<|> " [ "WikiDoc \"\" (0,0)-(0,2) [[…]]" ]

    [<Fact>]
    let someEof () = checkUnfinished "[[<|>t" [ "WikiDoc \"t\" (0,0)-(0,3) [[…]]" ]

    [<Fact>]
    let someEol () = checkUnfinished "[[<|>to\n" [ "WikiDoc \"to\" (0,0)-(0,4) [[…]]" ]

    [<Fact>]
    let someWs () = checkUnfinished "[[<|>t " [ "WikiDoc \"t\" (0,0)-(0,3) [[…]]" ]

    [<Fact>]
    let someAndTextAfter () = checkUnfinished "[[<|>t other" [ "WikiDoc \"t\" (0,0)-(0,3) [[…]]" ]

    [<Fact>]
    let emptyHeading () =
        checkUnfinished "[[#<|>" [ "WikiHeading (None, \"\") (0,0)-(0,3) [[…]]" ]

    [<Fact>]
    let nonEmptyHeading () =
        checkUnfinished "[[#<|>hea] " [ "WikiHeading (None, \"hea\") (0,0)-(0,7) [[…]]" ]

    [<Fact>]
    let cursorAfterClosedLink () =
        checkUnfinished "[[foo]]<|>" []
        checkUnfinished "[[foo]] bar<|>" []

module UnfinishedReference =
    [<Fact>]
    let empty () = checkUnfinished "<|>" []

    [<Fact>]
    let emptyEof () = checkUnfinished "[<|>" [ "Reference \"\" (0,0)-(0,1) […]" ]

    [<Fact>]
    let emptyEol () = checkUnfinished "[<|>\n" [ "Reference \"\" (0,0)-(0,1) […]" ]

    [<Fact>]
    let emptyNonEol () = checkUnfinished "[<|> " [ "Reference \"\" (0,0)-(0,1) […]" ]

    [<Fact>]
    let someEof () = checkUnfinished "[<|>t" [ "Reference \"t\" (0,0)-(0,2) […]" ]

    [<Fact>]
    let someEol () = checkUnfinished "[<|>t\n" [ "Reference \"t\" (0,0)-(0,2) […]" ]

    [<Fact>]
    let someWs () = checkUnfinished "[<|>t " [ "Reference \"t\" (0,0)-(0,2) […]" ]

    [<Fact>]
    let someAndTextAfter () = checkUnfinished "[<|>t other" [ "Reference \"t\" (0,0)-(0,2) […]" ]

    [<Fact>]
    let emptyBrackets () = checkUnfinished "[<|>]" [ "Reference \"\" (0,0)-(0,2) […]" ]

    [<Fact>]
    let partialReference () = checkUnfinished "[l][<|>" [ "Reference \"\" (0,3)-(0,4) […]" ]

module UnfinishedInline =
    [<Fact>]
    let empty () = checkUnfinished "<|>" []

    [<Fact>]
    let emptyEof () = checkUnfinished "(<|>" []

    [<Fact>]
    let emptyEol () = checkUnfinished "(<|>\n" []

    [<Fact>]
    let emptyLinkEof () = checkUnfinished "](<|>" []

    [<Fact>]
    let emptyLinkEol () = checkUnfinished "](<|>\n" []

    [<Fact>]
    let emptyNonEol () = checkUnfinished "](<|> " []

    [<Fact>]
    let emptyNonEolFurther () = checkUnfinished "]( <|>" []

    [<Fact>]
    let someEol () = checkUnfinished "](<|>t" []

    [<Fact>]
    let someWs () = checkUnfinished "](<|>t " []

    [<Fact>]
    let someAndTextAfter () = checkUnfinished "](<|>t other" []

    [<Fact>]
    let someAndTextBeforeAfter () = checkUnfinished "before](<|>t other" []

    [<Fact>]
    let emptyBrackets () = checkUnfinished "](<|>)\n" []

    [<Fact>]
    let bracketsAndOpenParen () = checkUnfinished "[](<|>" [ "InlinePath \"\" (0,0)-(0,3) [](…)" ]

    [<Fact>]
    let bracketsWithTextAndOpenParen () =
        checkUnfinished "[b](<|>" [ "InlinePath \"\" (0,0)-(0,4) [b](…)" ]

    [<Fact>]
    let bracketsWithSpacedTextAndOpenParen () =
        checkUnfinished "[a b](c<|>" [ "InlinePath \"c\" (0,0)-(0,7) [a b](…)" ]

    [<Fact>]
    let anchor1 () =
        checkUnfinished "](<|>t# other" []
        checkUnfinished "](t<|># other" []
        checkUnfinished "](t#<|> other" []

    [<Fact>]
    let anchor2 () =
        checkUnfinished "](#<|>a other" [ "Tag \"\" (0,3)-(0,3) …" ]

        checkUnfinished "](#a <|>other" []

    [<Fact>]
    let anchor3 () = checkUnfinished "(#a <|>)" []

    [<Fact>]
    let anchor4 () = checkUnfinished "](#a<|>)" []

    [<Fact>]
    let anchor5 () = checkUnfinished "](doc.md#<|>" []

    [<Fact>]
    let anchor6 () = checkUnfinished "(#<|> " [ "Tag \"\" (0,2)-(0,2) …" ]

    [<Fact>]
    let withText_path () = checkUnfinished "[a](t<|>" [ "InlinePath \"t\" (0,0)-(0,5) [a](…)" ]

    [<Fact>]
    let withText_pathBeforeWhitespace () =
        checkUnfinished "[a](t<|> b" [ "InlinePath \"t\" (0,0)-(0,5) [a](…)" ]

    [<Fact>]
    let withText_pathBeforeClosingParen () =
        checkUnfinished "x [a](t<|>) [b" [ "InlinePath \"t\" (0,2)-(0,8) [a](…)" ]

    [<Fact>]
    let withText_anchor () =
        checkUnfinished "[a](#h<|>" [ "InlineAnchor (None, \"h\") (0,0)-(0,6) [a](#…)" ]

    [<Fact>]
    let withText_pathAndAnchor () =
        checkUnfinished "[a](p.md#h<|>" [
            "InlineAnchor (Some \"p.md\", \"h\") (0,0)-(0,10) [a](…)"
        ]

    [<Fact>]
    let withText_whitespaceBeforeCursor () = checkUnfinished "[a](p q<|>" []

module UnfinishedTag =
    [<Fact>]
    let opening1 () = checkUnfinished "#<|>" [ "Tag \"\" (0,1)-(0,1) …" ]

    [<Fact>]
    let opening2 () = checkUnfinished "#<|> " [ "Tag \"\" (0,1)-(0,1) …" ]

    [<Fact>]
    let opening3 () = checkUnfinished "##<|> " [ "Tag \"\" (0,2)-(0,2) …" ]

    [<Fact>]
    let openingInsideWord () = checkUnfinished "hello#<|> " []

    [<Fact>]
    let openingAfterPunctuation () = checkUnfinished "hello, #<|> " [ "Tag \"\" (0,8)-(0,8) …" ]

    [<Fact>]
    let noOpeningAtLineStartBeforeTrailingHash () = checkUnfinished "<|>ab #" []


module Candidates =
    /// Checks the completions offered in `doc` with the cursor at `<|>` in `markedSnippet`.
    let checkCandidates
        (folder: Folder)
        (doc: Doc)
        (markedSnippet: string)
        (expected: list<string>)
        =
        let completions =
            findCandidatesInDoc folder doc (cursorIn doc markedSnippet)
            |> Array.ofSeq

        let fmtItem (ci: CompletionItem) =
            let filterText = ci.FilterText |> Option.defaultValue "<no-filter>"

            let asTextEdit =
                function
                | U2.C1 te -> te
                | U2.C2 _ -> failwith "Expected a TextEdit"

            ci.TextEdit
            |> Option.map asTextEdit
            |> Option.map (fun te -> $"{te.Range.Display}: {te.NewText} / {filterText}")
            |> Option.defaultValue "<no-edit>"

        let lines = Array.map fmtItem completions

        lines.ShouldMatchInlineSnapshot(expected)

    let globalDoc1 =
        FakeDoc.Mk(
            path = "doc1.md",
            contentLines = [|
                "# H1"
                "[[#"
                "# A"
                "## H2"
                "#B"
                "## H2"
                "[](/doc%202.md#)"
                "[[#]]"
            |]
        )

    let globalDoc2 =
        FakeDoc.Mk(path = "doc 2.md", contentLines = [| "# H2"; "[[h1#"; "## D2 H2" |])

    let globalFolder = FakeFolder.Mk([ globalDoc1; globalDoc2 ])

    [<Fact>]
    let noDupsOnAchor_intraFile () =
        checkCandidates globalFolder globalDoc1 "[[#<|>\n# A" [ "(1,0)-(1,3): [[#H2]] / [[#H2]]" ]

    [<Fact>]
    let noExtraHash_wikiHeading_intraFile_issue174 () =
        checkCandidates globalFolder globalDoc1 "[[#<|>]]" [ "(7,2)-(7,3): #H2 / #H2" ]

    [<Fact>]
    let noCompletionAfterClosedWikiLink () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "[[foo]] and" |])

        let doc2 = FakeDoc.Mk(path = "foo.md", contentLines = [| "# Foo" |])
        checkCandidates (FakeFolder.Mk([ doc1; doc2 ])) doc1 "[[foo]]<|> and" []

    [<Fact>]
    let noHeadingThatCannotBeLinkedTo () =
        let doc =
            FakeDoc.Mk(path = "doc.md", contentLines = [| "# Doc"; "## !!!"; "## Sub"; "[[#" |])

        checkCandidates (FakeFolder.Mk([ doc ])) doc "[[#<|>" [ "(3,0)-(3,3): [[#Sub]] / [[#Sub]]" ]

    [<Fact>]
    let noDupsOnAchor_crossFile () =
        checkCandidates globalFolder globalDoc2 "[[h1#<|>" [ "(1,0)-(1,5): [[h1#H2]] / [[h1#H2]]" ]

    [<Fact>]
    let fileWithSpaces_anchor () =
        checkCandidates globalFolder globalDoc1 "[](/doc%202.md#<|>)" [
            "(6,3)-(6,15): /doc%202.md#d2-h2 / /doc%202.md#D2 H2"
        ]

    [<Fact>]
    let docAndHeadingFuzzy () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[do#]]" |])

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2"; "## H2.1"; "## H2.2" |])

        let doc3 =
            FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3"; "## H3" |])

        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkCandidates folder doc1 "[[do#<|>]]" [
            "(1,2)-(1,5): doc-2#H2.1 / do#H2.1"
            "(1,2)-(1,5): doc-2#H2.2 / do#H2.2"
            "(1,2)-(1,5): doc-3#H3 / do#H3"
        ]

    [<Fact>]
    let referenceEmptyBrackets () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "[]"; ""; "[link-1]: url1"; "[link-2]: url2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[<|>]" [
            "(1,0)-(1,2): [link-1] / [link-1]"
            "(1,0)-(1,2): [link-2] / [link-2]"
        ]

    [<Fact>]
    let referenceNonEmptyBrackets () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "[l]"; ""; "[link-1]: url1"; "[link-2]: url2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[l<|>]" [
            "(1,1)-(1,2): link-1 / link-1"
            "(1,1)-(1,2): link-2 / link-2"
        ]

    [<Fact>]
    let inlineEmpty () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[]()" |])

        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2" |])
        let doc3 = FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3" |])
        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkCandidates folder doc1 "[](<|>)" [
            "(1,3)-(1,3): /doc2.md / /doc2.md"
            "(1,3)-(1,3): /doc3.md / /doc3.md"
        ]

    [<Fact>]
    let partialWikiDoc () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[" |])

        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2" |])
        let doc3 = FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3" |])
        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkCandidates folder doc1 "[[<|>" [
            "(1,0)-(1,2): [[doc-2]] / [[Doc 2]]"
            "(1,0)-(1,2): [[doc-3]] / [[Doc 3]]"
        ]

    [<Fact>]
    let partialWikiHeading () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "[[#"; "## H2.1"; "## H2.2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[[#<|>" [
            "(1,0)-(1,3): [[#H2.1]] / [[#H2.1]]"
            "(1,0)-(1,3): [[#H2.2]] / [[#H2.2]]"
        ]

    [<Fact>]
    let partialWikiDocHeading () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[d#" |])

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2"; "## H2" |])

        let doc3 =
            FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3"; "## H3" |])

        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkCandidates folder doc1 "[[d#<|>" [
            "(1,0)-(1,4): [[doc-2#H2]] / [[d#H2]]"
            "(1,0)-(1,4): [[doc-3#H3]] / [[d#H3]]"
        ]


    [<Fact>]
    let partialWikiDocHeading_FilePathStem () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[d#" |])

        let doc2 =
            FakeDoc.Mk(path = "sub2/doc2.md", contentLines = [| "# Doc 2"; "## H2" |])

        let doc3 =
            FakeDoc.Mk(path = "sub3/this is doc 3.md", contentLines = [| "# Doc 3"; "## H3" |])

        let config = { Config.Config.Empty with complWikiStyle = Some Config.FilePathStem }

        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ], config = config)

        checkCandidates folder doc1 "[[d#<|>" [
            "(1,0)-(1,4): [[sub2/doc2#H2]] / [[d#H2]]"
            "(1,0)-(1,4): [[sub3/this is doc 3#H3]] / [[d#H3]]"
        ]


    [<Fact>]
    let partialWikiDocHeading_FileStem () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[d#" |])

        let doc2 =
            FakeDoc.Mk(path = "sub2/doc2.md", contentLines = [| "# Doc 2"; "## H2" |])

        let doc3 =
            FakeDoc.Mk(path = "sub3/this is doc 3.md", contentLines = [| "# Doc 3"; "## H3" |])

        let config = { Config.Config.Empty with complWikiStyle = Some Config.FileStem }

        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ], config = config)

        checkCandidates folder doc1 "[[d#<|>" [
            "(1,0)-(1,4): [[doc2#H2]] / [[d#H2]]"
            "(1,0)-(1,4): [[this is doc 3#H3]] / [[d#H3]]"
        ]

    [<Fact>]
    let partialWikiDoc_FileStem_ArbitraryPath () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[sun" |])

        let doc2 =
            FakeDoc.Mk(path = "20221218.md", contentLines = [| "# Sun 18 Dec 2022" |])

        let folder = FakeFolder.Mk([ doc1; doc2 ])

        checkCandidates folder doc1 "[[sun<|>" [
            "(1,0)-(1,5): [[sun-18-dec-2022]] / [[Sun 18 Dec 2022]]"
        ]

    [<Fact>]
    let partialReferenceEmpty () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "["; ""; "[link-1]: url1"; "[link-2]: url2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[<|>\n" [
            "(1,0)-(1,1): [link-1] / [link-1]"
            "(1,0)-(1,1): [link-2] / [link-2]"
        ]

    [<Fact>]
    let partialInlineHeading () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "[link](#"; "## H2.1"; "## H2.2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[link](#<|>" [
            "(1,0)-(1,8): [link](#h21) / [link](#h21)"
            "(1,0)-(1,8): [link](#h22) / [link](#h22)"
        ]

    [<Fact>]
    let partialInlineDoc () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[](" |])

        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2" |])
        let doc3 = FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3" |])
        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkCandidates folder doc1 "[](<|>" [
            "(1,0)-(1,3): [](/doc2.md) / [](/doc2.md)"
            "(1,0)-(1,3): [](/doc3.md) / [](/doc3.md)"
        ]

    [<Fact>]
    let noInlineCompletionWithoutLinkText () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "see (/doc" |])

        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2" |])
        checkCandidates (FakeFolder.Mk([ doc1; doc2 ])) doc1 "see (/doc<|>" []

    [<Fact>]
    let inlinePathIsFilteredByItsEncodedForm () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[text](/my%20)" |])

        let doc2 =
            FakeDoc.Mk(path = "my notes.md", contentLines = [| "# Notes" |])

        checkCandidates (FakeFolder.Mk([ doc1; doc2 ])) doc1 "[text](/my%20<|>)" [
            "(1,7)-(1,13): /my%20notes.md / /my%20notes.md"
        ]

    module InlinePathStyle =
        let src =
            FakeDoc.Mk(
                path = "notes/src.md",
                contentLines = [|
                    "# Src"
                    "[a](./"
                    "[b](../"
                    "[c](./sub/"
                    "[d](../to"
                    "[e](/no"
                    "[f](si"
                    "[g](./sibling.md#"
                    "[h](./my"
                    "[text](./si)"
                    "[i](./SI"
                    "[j](../notes/si"
                    "[k](.."
                    "[l](./sub/../my"
                |]
            )

        let sibling =
            FakeDoc.Mk(path = "notes/sibling.md", contentLines = [| "# Sibling"; "## Part" |])

        let nested =
            FakeDoc.Mk(path = "notes/sub/nested.md", contentLines = [| "# Nested" |])

        let top = FakeDoc.Mk(path = "top.md", contentLines = [| "# Top" |])

        let spaced =
            FakeDoc.Mk(path = "notes/my notes.md", contentLines = [| "# Spaced" |])

        let folder = FakeFolder.Mk([ src; sibling; nested; top; spaced ])

        [<Fact>]
        let sameDirectory () =
            checkCandidates folder src "[a](./<|>" [
                "(1,0)-(1,6): [a](./my%20notes.md) / [a](./my%20notes.md)"
                "(1,0)-(1,6): [a](./sibling.md) / [a](./sibling.md)"
                "(1,0)-(1,6): [a](./sub/nested.md) / [a](./sub/nested.md)"
            ]

        [<Fact>]
        let parentDirectory () =
            checkCandidates folder src "[b](../<|>" [
                "(2,0)-(2,7): [b](../notes/my%20notes.md) / [b](../notes/my%20notes.md)"
                "(2,0)-(2,7): [b](../notes/sibling.md) / [b](../notes/sibling.md)"
                "(2,0)-(2,7): [b](../notes/sub/nested.md) / [b](../notes/sub/nested.md)"
                "(2,0)-(2,7): [b](../top.md) / [b](../top.md)"
            ]

        [<Fact>]
        let subdirectory () =
            checkCandidates folder src "[c](./sub/<|>" [
                "(3,0)-(3,10): [c](./sub/nested.md) / [c](./sub/nested.md)"
            ]

        [<Fact>]
        let parentDirectoryWithName () =
            checkCandidates folder src "[d](../to<|>" [
                "(4,0)-(4,9): [d](../top.md) / [d](../top.md)"
            ]

        [<Fact>]
        let fromRoot () =
            checkCandidates folder src "[e](/no<|>" [
                "(5,0)-(5,7): [e](/notes/my%20notes.md) / [e](/notes/my%20notes.md)"
                "(5,0)-(5,7): [e](/notes/sibling.md) / [e](/notes/sibling.md)"
                "(5,0)-(5,7): [e](/notes/sub/nested.md) / [e](/notes/sub/nested.md)"
            ]

        [<Fact>]
        let bareName () =
            checkCandidates folder src "[f](si<|>" [
                "(6,0)-(6,6): [f](/notes/sibling.md) / [f](/notes/sibling.md)"
            ]

        [<Fact>]
        let anchorOfRelativePath () =
            checkCandidates folder src "[g](./sibling.md#<|>" [
                "(7,0)-(7,17): [g](./sibling.md#part) / [g](./sibling.md#Part)"
            ]

        [<Fact>]
        let encodedRelativePath () =
            checkCandidates folder src "[h](./my<|>" [
                "(8,0)-(8,8): [h](./my%20notes.md) / [h](./my%20notes.md)"
            ]

        [<Fact>]
        let finishedLink () =
            checkCandidates folder src "[text](./si<|>)" [
                "(9,7)-(9,11): ./sibling.md / ./sibling.md"
            ]

        [<Fact>]
        let relativePathIgnoresCase () =
            checkCandidates folder src "[i](./SI<|>" [
                "(10,0)-(10,8): [i](./sibling.md) / [i](./sibling.md)"
            ]

        [<Fact>]
        let roundaboutPathKeepsTheTypedDirectory () =
            checkCandidates folder src "[j](../notes/si<|>" [
                "(11,0)-(11,15): [j](../notes/sibling.md) / [j](../notes/sibling.md)"
            ]

        [<Fact>]
        let parentDirectoryWithoutSlash () =
            checkCandidates folder src "[k](..<|>" [
                "(12,0)-(12,6): [k](../notes/my%20notes.md) / [k](../notes/my%20notes.md)"
                "(12,0)-(12,6): [k](../notes/sibling.md) / [k](../notes/sibling.md)"
                "(12,0)-(12,6): [k](../notes/sub/nested.md) / [k](../notes/sub/nested.md)"
                "(12,0)-(12,6): [k](../top.md) / [k](../top.md)"
            ]

        [<Fact>]
        let directoryLeftAndReentered () =
            checkCandidates folder src "[l](./sub/../my<|>" [
                "(13,0)-(13,15): [l](./sub/../my%20notes.md) / [l](./sub/../my%20notes.md)"
            ]

    module InsideFinishedLinks =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [|
                    "# Doc 1"
                    "[[do#H2]]"
                    "[text][l]"
                    "[text](/doc2.md)"
                    "[text](#h)"
                    "[text](/doc2.md#h)"
                    "[part](/doc2.md#h"
                    "[[doc#H"
                    "## Here"
                    ""
                    "[l1]: url"
                |]
            )

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2"; "## H2.1"; "## Hello" |])

        let folder = FakeFolder.Mk([ doc1; doc2 ])

        [<Fact>]
        let wikiDocBeforeHeading () =
            checkCandidates folder doc1 "[[do<|>#H2]]" [ "(1,2)-(1,4): doc-2 / Doc 2" ]

        [<Fact>]
        let unfinishedWikiDocBeforeHeading () =
            checkCandidates folder doc1 "[[doc<|>#H" [ "(7,0)-(7,7): [[doc-2#H]] / [[Doc 2#H]]" ]

        [<Fact>]
        let fullReferenceLabel () =
            checkCandidates folder doc1 "[text][l<|>]" [ "(2,7)-(2,8): l1 / l1" ]

        [<Fact>]
        let inlinePath () =
            checkCandidates folder doc1 "[text](/doc<|>2.md)" [
                "(3,7)-(3,15): /doc2.md / /doc2.md"
            ]

        [<Fact>]
        let inlineAnchorInSameDoc () =
            checkCandidates folder doc1 "[text](#h<|>)" [ "(4,8)-(4,9): here / here" ]

        [<Fact>]
        let inlinePathBeforeAnchor () =
            checkCandidates folder doc1 "[text](/doc<|>2.md#h)" [
                "(5,7)-(5,15): /doc2.md / /doc2.md"
            ]

        [<Fact>]
        let inlineAnchorInOtherDoc () =
            checkCandidates folder doc1 "md#h<|>)" [
                "(5,7)-(5,17): /doc2.md#h21 / /doc2.md#H2.1"
                "(5,7)-(5,17): /doc2.md#hello / /doc2.md#Hello"
            ]

        [<Fact>]
        let unfinishedInlineAnchorInOtherDoc () =
            checkCandidates folder doc1 "[part](/doc2.md#h<|>" [
                "(6,0)-(6,17): [part](/doc2.md#h21) / [part](/doc2.md#H2.1)"
                "(6,0)-(6,17): [part](/doc2.md#hello) / [part](/doc2.md#Hello)"
            ]

    module WikiWithSpaces_TitleSlug =
        let doc1 = FakeDoc.Mk(path = "doc1.md", contentLines = [| "# A A B B" |])
        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# A A C C" |])
        let doc3 = FakeDoc.Mk(path = "doc3.md", contentLines = [| "# A B B D" |])

        let doc4 =
            FakeDoc.Mk(path = "doc4.md", contentLines = [| "[[a]]"; "[[a-a]]"; "[[a-b]]" |])

        let folder = FakeFolder.Mk([ doc1; doc2; doc3; doc4 ])

        [<Fact>]
        let test1 () =
            checkCandidates folder doc4 "[[a<|>]]" [
                "(0,2)-(0,3): a-a-b-b / A A B B"
                "(0,2)-(0,3): a-a-c-c / A A C C"
                "(0,2)-(0,3): a-b-b-d / A B B D"
            ]

        [<Fact>]
        let test2 () =
            checkCandidates folder doc4 "[[a-a<|>]]" [
                "(1,2)-(1,5): a-a-b-b / A A B B"
                "(1,2)-(1,5): a-a-c-c / A A C C"
            ]

        [<Fact>]
        let test3 () =
            checkCandidates folder doc4 "[[a-b<|>]]" [
                "(2,2)-(2,5): a-a-b-b / A A B B"
                "(2,2)-(2,5): a-b-b-d / A B B D"
            ]

    module WikiWithSpaces_FileStem =
        let doc1 = FakeDoc.Mk(path = "doc one.md", contentLines = [| "# Doc 1" |])
        let doc2 = FakeDoc.Mk(path = "doc two.md", contentLines = [| "# Doc 2" |])

        let doc3 =
            FakeDoc.Mk(path = "another doc.md", contentLines = [| "# Doc 3" |])

        let doc4 =
            FakeDoc.Mk(path = "doc4.md", contentLines = [| "[[do]]"; "[[doc o]]"; "[[ano]]" |])

        let folder =
            FakeFolder.Mk(
                [ doc1; doc2; doc3; doc4 ],
                config = { Config.Config.Empty with complWikiStyle = Some Config.FileStem }
            )

        [<Fact>]
        let test1 () =
            checkCandidates folder doc4 "[[do<|>]]" [
                "(0,2)-(0,4): another doc / Doc 3"
                "(0,2)-(0,4): doc one / Doc 1"
                "(0,2)-(0,4): doc two / Doc 2"
            ]

        [<Fact>]
        let test2 () =
            checkCandidates folder doc4 "[[doc o<|>]]" [ "(1,2)-(1,7): doc one / Doc 1" ]

        [<Fact>]
        let test3 () =
            checkCandidates folder doc4 "[[ano<|>]]" [ "(2,2)-(2,5): another doc / Doc 3" ]

    [<Fact>]
    let wiki_HeadingWithSpecialChars_NotEncoded () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "## Foo / Bar"; "## Baz"; "[[#f"; "" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkCandidates folder doc1 "[[#f<|>" [ "(3,0)-(3,4): [[#Foo / Bar]] / [[#Foo / Bar]]" ]

    [<Fact>]
    // # has a special meaning in URIs. Because of this Uri library doesn't handle
    // paths with # well and we can't provide subtitle completion.
    // Best workaround -- don't use paths with # sign.
    let wiki_FileWithSpecialChars_Subtitle_NoCompletionProvided () =
        let doc1 =
            FakeDoc.Mk(
                path = "blah#blah.md",
                contentLines = [| "# Blah Blah"; "## Subtitle 1"; "## Subtitle 2" |]
            )

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "[[blah%23blah#]]" |])

        let config = { Config.Config.Empty with complWikiStyle = Some Config.FileStem }

        let folder = FakeFolder.Mk([ doc1; doc2 ], config)

        checkCandidates folder doc2 "[[blah%23blah#<|>]]" []

    [<Fact>]
    let wiki_CrossHeading_TitleNameVsSlug () =
        let d1 =
            FakeDoc.Mk(path = "d1.md", contentLines = [| "# Doc Title"; "## Subtitle" |])

        let d2 = FakeDoc.Mk(path = "d2.md", contentLines = [| "[[Doc Title#]]" |])

        let folder = FakeFolder.Mk([ d1; d2 ])

        checkCandidates folder d2 "[[Doc Title#<|>]]" [
            "(0,2)-(0,12): doc-title#Subtitle / Doc Title#Subtitle"
        ]

    module Tags =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [|
                    "We have #tag and #anotherTag"
                    "And an opening # "
                    "And partial #ta "
                    "In parentheses (#ta"
                    "Opening in parentheses (#"
                |]
            )

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "And #somethingElse #otherDocTag" |])

        let folder = FakeFolder.Mk([ doc1; doc2 ])

        [<Fact>]
        let tagOpening () =
            checkCandidates folder doc1 "And an opening #<|> " [
                "(1,16)-(1,16): anotherTag / <no-filter>"
                "(1,16)-(1,16): ta / <no-filter>"
                "(1,16)-(1,16): tag / <no-filter>"
                "(1,16)-(1,16): otherDocTag / <no-filter>"
                "(1,16)-(1,16): somethingElse / <no-filter>"
            ]

        [<Fact>]
        let tagWithName () =
            checkCandidates folder doc1 "And partial #ta<|> " [
                "(2,13)-(2,15): anotherTag / <no-filter>"
                "(2,13)-(2,15): tag / <no-filter>"
                "(2,13)-(2,15): otherDocTag / <no-filter>"
            ]

        [<Fact>]
        let tagInParentheses () =
            checkCandidates folder doc1 "(#ta<|>" [
                "(3,17)-(3,19): anotherTag / <no-filter>"
                "(3,17)-(3,19): tag / <no-filter>"
                "(3,17)-(3,19): otherDocTag / <no-filter>"
            ]

        [<Fact>]
        let tagOpeningInParentheses () =
            checkCandidates folder doc1 "Opening in parentheses (#<|>" [
                "(4,25)-(4,25): anotherTag / <no-filter>"
                "(4,25)-(4,25): ta / <no-filter>"
                "(4,25)-(4,25): tag / <no-filter>"
                "(4,25)-(4,25): otherDocTag / <no-filter>"
                "(4,25)-(4,25): somethingElse / <no-filter>"
            ]
