module Marksman.ComplTests

open Ionide.LanguageServerProtocol.Types
open Xunit
open Snapper

open Marksman.Helpers
open Marksman.Compl
open Marksman.Misc

/// Checks what `PartialElement.inText` finds with the cursor at `<|>`; nothing is `[]`.
let checkPartialElement (markedText: string) (expected: list<string>) =
    let content, cursor = withCursor markedText
    let element = PartialElement.inText (Text.mkText content) cursor
    checkInlineSnapshot string (Option.toList element) expected

let findCandidatesInDoc folder doc pos = findCandidatesInDoc folder doc pos |> Array.ofSeq

module PartialElementWiki =
    [<Fact>]
    let empty () = checkPartialElement "<|>" []

    [<Fact>]
    let emptyEof () = checkPartialElement "[[<|>" [ "WL (0,0)-(1,0): dest=∅; heading=∅" ]

    [<Fact>]
    let emptyEol () = checkPartialElement "[[<|>\n" [ "WL (0,0)-(0,2): dest=∅; heading=∅" ]

    [<Fact>]
    let emptyNonEol () = checkPartialElement "[[<|> " [ "WL (0,0)-(0,2): dest=∅; heading=∅" ]

    [<Fact>]
    let someEof () =
        checkPartialElement "[[<|>t" [ "WL (0,0)-(1,0): dest=t @ (0,2)-(1,0); heading=∅" ]

    [<Fact>]
    let someEol () =
        checkPartialElement "[[<|>to\n" [ "WL (0,0)-(0,4): dest=to @ (0,2)-(0,4); heading=∅" ]

    [<Fact>]
    let someWs () =
        checkPartialElement "[[<|>t " [ "WL (0,0)-(0,3): dest=t @ (0,2)-(0,3); heading=∅" ]

    [<Fact>]
    let someAndTextAfter () =
        checkPartialElement "[[<|>t other" [ "WL (0,0)-(0,3): dest=t @ (0,2)-(0,3); heading=∅" ]

    [<Fact>]
    let emptyHeading () =
        checkPartialElement "[[#<|>" [ "WL (0,0)-(1,0): dest=∅; heading= @ (0,3)-(1,0)" ]

    [<Fact>]
    let nonEmptyHeading () =
        checkPartialElement "[[#<|>hea] " [ "WL (0,0)-(0,7): dest=∅; heading=hea @ (0,3)-(0,6)" ]

module PartialElementReference =
    [<Fact>]
    let empty () = checkPartialElement "<|>" []

    [<Fact>]
    let emptyEof () = checkPartialElement "[<|>" [ "RL (0,0)-(1,0): label=∅" ]

    [<Fact>]
    let emptyEol () = checkPartialElement "[<|>\n" [ "RL (0,0)-(0,1): label=∅" ]

    [<Fact>]
    let emptyNonEol () = checkPartialElement "[<|> " [ "RL (0,0)-(0,1): label=∅" ]

    [<Fact>]
    let someEof () =
        checkPartialElement "[<|>t" [ "RL (0,0)-(1,0): label=t @ (0,1)-(1,0)" ]

    [<Fact>]
    let someEol () =
        checkPartialElement "[<|>t\n" [ "RL (0,0)-(0,2): label=t @ (0,1)-(0,2)" ]

    [<Fact>]
    let someWs () =
        checkPartialElement "[<|>t " [ "RL (0,0)-(0,2): label=t @ (0,1)-(0,2)" ]

    [<Fact>]
    let someAndTextAfter () =
        checkPartialElement "[<|>t other" [ "RL (0,0)-(0,2): label=t @ (0,1)-(0,2)" ]

    [<Fact>]
    let emptyBrackets () = checkPartialElement "[<|>]" [ "RL (0,0)-(1,0): label=∅" ]

    [<Fact>]
    let partialReference () = checkPartialElement "[l][<|>" [ "RL (0,3)-(1,0): label=∅" ]

module PartialElementInline =
    [<Fact>]
    let empty () = checkPartialElement "<|>" []

    [<Fact>]
    let emptyEof () =
        checkPartialElement "(<|>" [ "IL (0,0)-(1,0): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let emptyEol () =
        checkPartialElement "(<|>\n" [ "IL (0,0)-(0,1): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let emptyLinkEof () =
        checkPartialElement "](<|>" [ "IL (0,1)-(1,0): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let emptyLinkEol () =
        checkPartialElement "](<|>\n" [ "IL (0,1)-(0,2): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let emptyNonEol () =
        checkPartialElement "](<|> " [ "IL (0,1)-(0,2): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let emptyNonEolFurther () = checkPartialElement "]( <|>" []

    [<Fact>]
    let someEol () =
        checkPartialElement "](<|>t" [ "IL (0,1)-(1,0): text=∅; path=t @ (0,2)-(1,0); anchor=∅" ]

    [<Fact>]
    let someWs () =
        checkPartialElement "](<|>t " [ "IL (0,1)-(0,3): text=∅; path=t @ (0,2)-(0,3); anchor=∅" ]

    [<Fact>]
    let someAndTextAfter () =
        checkPartialElement "](<|>t other" [
            "IL (0,1)-(0,3): text=∅; path=t @ (0,2)-(0,3); anchor=∅"
        ]

    [<Fact>]
    let someAndTextBeforeAfter () =
        checkPartialElement "before](<|>t other" [
            "IL (0,7)-(0,9): text=∅; path=t @ (0,8)-(0,9); anchor=∅"
        ]

    [<Fact>]
    let emptyBrackets () =
        checkPartialElement "](<|>)\n" [ "IL (0,1)-(0,3): text=∅; path=∅; anchor=∅" ]

    [<Fact>]
    let bracketsAndOpenParen () =
        checkPartialElement "[](<|>" [ "IL (0,0)-(1,0): text= @ (0,1)-(0,1); path=∅; anchor=∅" ]

    [<Fact>]
    let bracketsWithTextAndOpenParen () =
        checkPartialElement "[b](<|>" [ "IL (0,0)-(1,0): text=b @ (0,1)-(0,2); path=∅; anchor=∅" ]

    [<Fact>]
    let bracketsWithSpacedTextAndOpenParen () =
        checkPartialElement "[a b](c<|>" [
            "IL (0,0)-(1,0): text=a b @ (0,1)-(0,4); path=c @ (0,6)-(1,0); anchor=∅"
        ]

    [<Fact>]
    let anchor1 () =
        let expected = [
            "IL (0,1)-(0,4): text=∅; path=t @ (0,2)-(0,3); anchor= @ (0,4)-(0,4)"
        ]

        checkPartialElement "](<|>t# other" expected
        checkPartialElement "](t<|># other" expected
        checkPartialElement "](t#<|> other" expected

    [<Fact>]
    let anchor2 () =
        checkPartialElement "](#<|>a other" [
            "IL (0,1)-(0,4): text=∅; path=∅; anchor=a @ (0,3)-(0,4)"
        ]

        checkPartialElement "](#a <|>other" []

    [<Fact>]
    let anchor3 () = checkPartialElement "(#a <|>)" []

    [<Fact>]
    let anchor4 () =
        checkPartialElement "](#a<|>)" [ "IL (0,1)-(1,0): text=∅; path=∅; anchor=a @ (0,3)-(0,4)" ]

    [<Fact>]
    let anchor5 () =
        checkPartialElement "](doc.md#<|>" [
            "IL (0,1)-(1,0): text=∅; path=doc.md @ (0,2)-(0,8); anchor= @ (0,9)-(1,0)"
        ]

    [<Fact>]
    let anchor6 () =
        checkPartialElement "(#<|> " [ "IL (0,0)-(0,2): text=∅; path=∅; anchor= @ (0,2)-(0,2)" ]

module PartialElementTag =
    [<Fact>]
    let opening1 () = checkPartialElement "#<|>" [ "TO: cursorPos=(0,1)" ]

    [<Fact>]
    let opening2 () = checkPartialElement "#<|> " [ "TO: cursorPos=(0,1)" ]

    [<Fact>]
    let opening3 () = checkPartialElement "##<|> " [ "TO: cursorPos=(0,2)" ]

    [<Fact>]
    let opening4 () =
        // This one is arguably where we may want to NOT suggest any completion.
        // IOW we may require that a hash sign is preceded with a punctuation or
        // a whitespace char.
        checkPartialElement "hello#<|> " [ "TO: cursorPos=(0,6)" ]


module Candidates =
    let checkSnapshot (completions: array<CompletionItem>) (expected: list<string>) =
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
            contentLines =
                //  012345678901234567890
                [|
                    "# H1" // 0
                    "[[#"
                    "# A"
                    "## H2" // 3
                    "#B"
                    "## H2"
                    "[](/doc%202.md#)"
                    "[[#]]"
                |] // 7
        //  012345678901234567890
        )

    let globalDoc2 =
        FakeDoc.Mk(path = "doc 2.md", contentLines = [| "# H2"; "[[h1#"; "## D2 H2" |])

    let globalFolder = FakeFolder.Mk([ globalDoc1; globalDoc2 ])

    [<Fact>]
    let noDupsOnAchor_intraFile () =
        checkSnapshot (findCandidatesInDoc globalFolder globalDoc1 (Position.Mk(1, 3))) [
            "(1,0)-(1,3): [[#H2]] / [[#H2]]"
        ]

    [<Fact>]
    let noExtraHash_wikiHeading_intraFile_issue174 () =
        checkSnapshot (findCandidatesInDoc globalFolder globalDoc1 (Position.Mk(7, 3))) [
            "(7,2)-(7,3): #H2 / #H2"
        ]

    [<Fact>]
    let noDupsOnAchor_crossFile () =
        checkSnapshot (findCandidatesInDoc globalFolder globalDoc2 (Position.Mk(1, 5))) [
            "(1,0)-(1,5): [[h1#H2]] / [[h1#H2]]"
        ]

    [<Fact>]
    let fileWithSpaces_anchor () =
        checkSnapshot (findCandidatesInDoc globalFolder globalDoc1 (Position.Mk(6, 15))) [
            "(6,3)-(6,15): /doc%202.md#d2-h2 / /doc%202.md#D2 H2"
        ]

    [<Fact>]
    let docAndHeadingFuzzy () =
        //                                                                   012345
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[do#]]" |])

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2"; "## H2.1"; "## H2.2" |])

        let doc3 =
            FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3"; "## H3" |])

        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 5))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 1))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 2))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 3))) [
            "(1,3)-(1,3): /doc2.md / <no-filter>"
            "(1,3)-(1,3): /doc3.md / <no-filter>"
        ]

    [<Fact>]
    let partialWikiDoc () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[" |])

        let doc2 = FakeDoc.Mk(path = "doc2.md", contentLines = [| "# Doc 2" |])
        let doc3 = FakeDoc.Mk(path = "doc3.md", contentLines = [| "# Doc 3" |])
        let folder = FakeFolder.Mk([ doc1; doc2; doc3 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 2))) [
            "(1,0)-(2,0): [[doc-2]] / [[Doc 2]]"
            "(1,0)-(2,0): [[doc-3]] / [[Doc 3]]"
        ]

    [<Fact>]
    let partialWikiHeading () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "[[#"; "## H2.1"; "## H2.2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 3))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 4))) [
            "(1,0)-(2,0): [[doc-2#H2]] / [[d#H2]]"
            "(1,0)-(2,0): [[doc-3#H3]] / [[d#H3]]"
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 4))) [
            "(1,0)-(2,0): [[sub2/doc2#H2]] / [[d#H2]]"
            "(1,0)-(2,0): [[sub3/this is doc 3#H3]] / [[d#H3]]"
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 4))) [
            "(1,0)-(2,0): [[doc2#H2]] / [[d#H2]]"
            "(1,0)-(2,0): [[this is doc 3#H3]] / [[d#H3]]"
        ]

    [<Fact>]
    let partialWikiDoc_FileStem_ArbitraryPath () =
        let doc1 =
            FakeDoc.Mk(path = "doc1.md", contentLines = [| "# Doc 1"; "[[sun" |])

        let doc2 =
            FakeDoc.Mk(path = "20221218.md", contentLines = [| "# Sun 18 Dec 2022" |])

        let folder = FakeFolder.Mk([ doc1; doc2 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 5))) [
            "(1,0)-(2,0): [[sun-18-dec-2022]] / [[Sun 18 Dec 2022]]"
        ]

    [<Fact>]
    let partialReferenceEmpty () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [| "# Doc 1"; "["; ""; "[link-1]: url1"; "[link-2]: url2" |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 1))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 8))) [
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

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 3))) [
            "(1,0)-(2,0): [](/doc2.md) / [](/doc2.md)"
            "(1,0)-(2,0): [](/doc3.md) / [](/doc3.md)"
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
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(0, 3)))

            [
                "(0,2)-(0,3): a-a-b-b / A A B B"
                "(0,2)-(0,3): a-a-c-c / A A C C"
                "(0,2)-(0,3): a-b-b-d / A B B D"
            ]

        [<Fact>]
        let test2 () =
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(1, 5)))
            [ "(1,2)-(1,5): a-a-b-b / A A B B"; "(1,2)-(1,5): a-a-c-c / A A C C" ]

        [<Fact>]
        let test3 () =
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(2, 5)))
            [ "(2,2)-(2,5): a-a-b-b / A A B B"; "(2,2)-(2,5): a-b-b-d / A B B D" ]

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
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(0, 4)))

            [
                "(0,2)-(0,4): another doc / Doc 3"
                "(0,2)-(0,4): doc one / Doc 1"
                "(0,2)-(0,4): doc two / Doc 2"
            ]

        [<Fact>]
        let test2 () =
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(1, 7))) [
                "(1,2)-(1,7): doc one / Doc 1"
            ]

        [<Fact>]
        let test3 () =
            checkSnapshot (findCandidatesInDoc folder doc4 (Position.Mk(2, 5))) [
                "(2,2)-(2,5): another doc / Doc 3"
            ]

    [<Fact>]
    let wiki_HeadingWithSpecialChars_NotEncoded () =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [|
                    "# Doc 1"
                    "## Foo / Bar"
                    "## Baz"
                    //1234
                    "[[#f"
                    ""
                |]
            )

        let folder = FakeFolder.Mk([ doc1 ])

        checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(3, 4))) [
            "(3,0)-(3,4): [[#Foo / Bar]] / [[#Foo / Bar]]"
        ]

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
            //                                              0123456789012345
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "[[blah%23blah#]]" |])

        let config = { Config.Config.Empty with complWikiStyle = Some Config.FileStem }

        let folder = FakeFolder.Mk([ doc1; doc2 ], config)

        checkSnapshot (findCandidatesInDoc folder doc2 (Position.Mk(0, 14))) []

    [<Fact>]
    let wiki_CrossHeading_TitleNameVsSlug () =
        let d1 =
            FakeDoc.Mk(path = "d1.md", contentLines = [| "# Doc Title"; "## Subtitle" |])
        //                                                     01234567890123
        let d2 = FakeDoc.Mk(path = "d2.md", contentLines = [| "[[Doc Title#]]" |])

        let folder = FakeFolder.Mk([ d1; d2 ])

        checkSnapshot (findCandidatesInDoc folder d2 (Position.Mk(0, 12))) [
            "(0,2)-(0,12): doc-title#Subtitle / Doc Title#Subtitle"
        ]

    module Tags =
        let doc1 =
            FakeDoc.Mk(
                path = "doc1.md",
                contentLines = [|
                    "We have #tag and #anotherTag"
                    //12345678901234567
                    "And an opening # "
                    //12345678901234567
                    "And partial #ta "
                |]
            )

        let doc2 =
            FakeDoc.Mk(path = "doc2.md", contentLines = [| "And #somethingElse #otherDocTag" |])

        let folder = FakeFolder.Mk([ doc1; doc2 ])

        [<Fact>]
        let tagOpening () =
            checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(1, 16)))

            [
                "(1,16)-(1,16): tag / <no-filter>"
                "(1,16)-(1,16): anotherTag / <no-filter>"
                "(1,16)-(1,16): ta / <no-filter>"
                "(1,16)-(1,16): somethingElse / <no-filter>"
                "(1,16)-(1,16): otherDocTag / <no-filter>"
            ]

        [<Fact>]
        let tagWithName () =
            checkSnapshot (findCandidatesInDoc folder doc1 (Position.Mk(2, 15)))

            [
                "(2,13)-(2,15): tag / <no-filter>"
                "(2,13)-(2,15): anotherTag / <no-filter>"
                "(2,13)-(2,15): otherDocTag / <no-filter>"
            ]
