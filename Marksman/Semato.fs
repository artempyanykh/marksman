/// SEMAntic TOkens
module Marksman.Semato

open Ionide.LanguageServerProtocol.Types

open Marksman.Misc
open Marksman.Cst

[<Struct>]
type TokenType =
    | WikiLink
    | RefLink
    | Tag

module TokenType =
    let toLspName =
        function
        | WikiLink -> "class"
        | RefLink -> "class"
        | Tag -> "enumMember"

    let toNum =
        function
        | WikiLink -> 0u
        | RefLink -> 1u
        | Tag -> 2u

    let mapping = [| WikiLink; RefLink; Tag |] |> Array.map toLspName

type Token = {
    range: Range
    typ: TokenType
} with

    override this.ToString() = $"{this.typ}@{this.range.Display}"

module Token =
    // We don't use modifiers in the encoding currently
    [<Literal>]
    let private Modifiers = 0u

    let private isSingleLine tok = tok.range.Start.Line = tok.range.End.Line
    let private lenSingleLine tok = int tok.range.End.Character - int tok.range.Start.Character

    let private deltaEncode prevTok curTok =
        assert (isSingleLine curTok)

        let deltaLine, deltaChar =
            match prevTok with
            | None -> int curTok.range.Start.Line, int curTok.range.Start.Character
            | Some prevTok ->
                let deltaLine = int curTok.range.Start.Line - int prevTok.range.Start.Line
                assert (deltaLine >= 0)

                let deltaChar =
                    if deltaLine = 0 then
                        int curTok.range.Start.Character - int prevTok.range.Start.Character
                    else
                        int curTok.range.Start.Character

                assert (deltaChar >= 0)

                deltaLine, deltaChar

        [|
            uint32 deltaLine
            uint32 deltaChar
            uint32 (lenSingleLine curTok)
            TokenType.toNum curTok.typ
            Modifiers
        |]

    let encodeAll (tokens: seq<Token>) : array<uint32> =
        let tokens =
            tokens
            // Multiline tokens are messy to support. Let's filter them out
            |> Seq.filter isSingleLine
            // For further processing we need to sort tokens by their start pos
            |> Seq.sortBy (fun t -> t.range.Start)

        let encoded = ResizeArray()
        let mutable prevTok = None

        for curTok in tokens do
            encoded.AddRange(deltaEncode prevTok curTok)
            prevTok <- Some curTok

        encoded.ToArray()

    let ofCst (cst: Cst) : seq<Token> =
        seq {
            for el in Cst.elements cst do
                match el with
                | WL link ->
                    match WikiLink.contentRange link.data with
                    | Some range -> yield { range = range; typ = WikiLink }
                    | None -> ()
                | ML link ->
                    match MdLink.referenceLabel link.data with
                    | Some label -> yield { range = label.range; typ = RefLink }
                    | None -> ()
                | T tag -> yield { range = tag.range; typ = Tag }
                | H _
                | MLD _
                | YML _ -> ()
        }

    let isInRange (range: Range) token =
        token.range.Start >= range.Start && token.range.End <= range.End

    let inRange (range: Range) tokens = tokens |> Seq.filter (isInRange range)

    let ofCstEncoded = ofCst >> encodeAll

    let ofCstEncodedInRange cst range = ofCst cst |> inRange range |> encodeAll
