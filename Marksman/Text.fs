module Marksman.Text

open System
open System.IO
open System.Text
open Ionide.LanguageServerProtocol.Types

open Misc

type LineRange = int * int
type CharRange = int * int

type LineMap =
    | LineMap of array<LineRange>

    member this.Map =
        let (LineMap arr) = this
        arr

    member this.NumLines = this.Map.Length - 1

    member this.TryFindPosition(offset: int) : Option<Position> =
        let rec go l h =
            if l > h then
                None
            else
                let m = l + (h - l) / 2
                let start, end_ = this.Map[m]

                if start > offset then go l (m - 1)
                else if start <= offset && offset < end_ then Some m
                else if start = end_ && start = offset then Some m
                else if offset >= end_ then go (m + 1) h
                else None

        match go 0 (this.Map.Length - 1) with
        | Some lineIdx ->
            let start, _ = this.Map[lineIdx]

            Some(Position.Mk(lineIdx, offset - start))
        | _ -> None

    member this.FindPosition(offset: int) : Position =
        this.TryFindPosition(offset)
        |> Option.defaultWith (fun _ -> failwith $"Couldn't find offset's position: {offset}")

    member this.TryFindOffset(pos: Position) : option<int> =
        let line = int pos.Line

        if line >= this.Map.Length then
            None
        else
            let start, end_ = this.Map[line]
            let offset = start + int pos.Character

            if offset > end_ then None else Some(offset)

    member this.FindOffset(pos: Position) : int =
        this.TryFindOffset(pos)
        |> Option.defaultWith (fun _ -> failwith $"Position outside of line map: {pos.Display}")

    member this.TryFindRange(range: Range) : option<int> * option<int> =
        let start = this.TryFindOffset range.Start
        let end_ = this.TryFindOffset range.End
        start, end_

    member this.FindRange(range: Range) : CharRange =
        match this.TryFindRange range with
        | Some s, Some e -> s, e
        | None, _ -> failwith $"Range start outside of line map: {range.Display}"
        | _, None -> failwith $"Range end outside of line map: {range.Display}"


[<CustomEquality; CustomComparison>]
type Text = {
    content: string
    lineMap: LineMap
} with

    override this.Equals(other: obj) =
        match other with
        | :? Text as other -> this.content = other.content
        | _ -> false

    override this.GetHashCode() = this.content.GetHashCode()

    interface IEquatable<Text> with
        member this.Equals(other: Text) = this.content = other.content

    interface IComparable<Text> with
        member this.CompareTo(other: Text) = this.content.CompareTo(other.content)

    interface IComparable with
        member this.CompareTo(other: obj) =
            match other with
            | :? Text as other -> this.content.CompareTo(other.content)
            | _ -> failwith $"Cannot compare Text with other types: {other}"

    member this.Substring(range: Range) : string =
        if range.IsEmpty() then
            String.Empty
        else
            let s, e = this.lineMap.FindRange range
            this.content.Substring(s, e - s)

    member this.Cutout(range: Range) : string * string =
        let s, e = this.lineMap.FindRange range

        let before = this.content.Substring(0, s)
        let after = this.content.Substring(e, this.content.Length - e)

        (before, after)

    member this.CharAt(p: Position) : char =
        let off = this.lineMap.FindOffset(p)
        this.content[off]

    member this.CharAt(off: int) : char = this.content[off]

    member this.LineContentOffsets(line: int) : LineRange =
        let start, end_ = this.lineMap.Map[line]

        if start = end_ then
            start, end_
        else if start = end_ - 1 then
            if this.content[start] = '\n' then start, start else start, end_
        else if this.content[end_ - 2] = '\r' && this.content[end_ - 1] = '\n' then
            start, end_ - 2
        else if this.content[end_ - 1] = '\n' then
            start, end_ - 1
        else
            start, end_

    member this.LineContentRange(line: int) : Range =
        let start, end_ = this.LineContentOffsets(line)

        Range.Mk(line, 0, line, end_ - start)

    member this.LineContent(line: int) : string = this.Substring(this.LineContentRange(line))

    member this.FullRange() : Range =
        let lineNum = this.lineMap.Map.Length - 1
        Range.Mk(0, 0, lineNum, 0)

    member this.EndRange() : Range =
        let lineNum = this.lineMap.Map.Length - 1
        Range.Mk(lineNum, 0, lineNum, 0)

type internal TrackingTextReader(baseReader: TextReader) =
    inherit TextReader()

    interface IDisposable with
        member this.Dispose() =
            baseReader.Dispose()
            base.Dispose()

    member val Position: int = 0 with get, set

    override this.Read() : int =
        let char = baseReader.Read()

        if char <> -1 then
            this.Position <- this.Position + 1

        char


    override this.Peek() : int = baseReader.Peek()

let mkLineMap (str: string) : LineMap =
    use reader = new TrackingTextReader(new StringReader(str))

    let lineMap = ResizeArray<int * int>()
    let mutable start = 0

    let processLine line =
        match line with
        | null -> false
        | _ ->
            let finish = reader.Position
            let range = start, finish
            lineMap.Add(range)
            start <- finish
            true

    while processLine (reader.ReadLine()) do
        ()

    // Add an empty new line for text insertion at the end
    lineMap.Add(start, start)

    LineMap(lineMap.ToArray())

let documentBeginning = Range.Mk(0, 0, 0, 0)

let mkText (content: string) : Text =
    let lineMap = mkLineMap content
    { content = content; lineMap = lineMap }

let private applyChangeOne (text: Text) (change: TextDocumentContentChangeEvent) : Text =
    match change with
    | U2.C1 { Range = range; Text = replacement } ->
        let lineMap = text.lineMap
        let start = range.Start |> lineMap.FindOffset
        let end_ = range.End |> lineMap.FindOffset
        // Since End points to the position AFTER the last char we don't need +1 here
        let length = end_ - start

        let newContent =
            StringBuilder(text.content)
                .Remove(start, length)
                .Insert(start, replacement)
                .ToString()

        mkText newContent
    | U2.C2 { Text = fullContent } -> mkText fullContent

let applyTextChange (changeEvents: array<TextDocumentContentChangeEvent>) (text: Text) : Text =
    Array.fold applyChangeOne text changeEvents

type Span = {
    text: Text
    /// Inclusive
    start: int
    /// Exclusive
    end_: int
} with

    override this.ToString() =
        let substr =
            if
                this.start < this.end_
                && this.start < this.text.content.Length
                && this.end_ <= this.text.content.Length
            then
                this.text.content.Substring(this.start, this.end_ - this.start)
            else
                "<malformed>"

        $"start={this.start}; end={this.end_}; substr={substr}"

type Cursor = {
    span: Span
    pos: int
} with

    override this.ToString() = $"{this.span.text.content[this.pos]} @ {this.pos} : {this.span}"

module Cursor =
    let char c = c.span.text.content[c.pos]

    let pos c = c.span.text.lineMap.FindPosition(c.pos)

    let isBeforeOrAt before after = before.pos <= after.pos

    let forward c : option<Cursor> =
        if c.pos < c.span.end_ - 1 then
            Some { c with pos = c.pos + 1 }
        else
            None

    let backward c : option<Cursor> =
        if c.pos > c.span.start then Some { c with pos = c.pos - 1 } else None

    let backwardChar c = backward c |> Option.map char

    let forwardChar c = forward c |> Option.map char

    let forwardChar2 c =
        let char1 = char c
        let char2 = forward c |> Option.map char
        char2 |> Option.map (fun x -> char1, x)

    let backwardChar2 c =
        let char1 = char c
        let char2 = backward c |> Option.map char
        char2 |> Option.map (fun x -> x, char1)

    let forwardCharN n c =
        let rec loop acc n cursor : option<list<char>> =
            if n = 0 then
                Some acc
            else
                match cursor with
                | None -> None
                | Some cursor -> loop ((char cursor) :: acc) (n - 1) (forward cursor)

        loop [] n c |> Option.map List.rev


    let backwardN n c =
        let mutable res = backward c
        let mutable i = 1

        while i < n && res.IsSome do
            res <- Option.bind backward res

        res

    let forwardN n c =
        let mutable res = forward c
        let mutable i = 1

        while i < n && res.IsSome do
            res <- Option.bind forward res

        res

    let toSpan c : Span = { c.span with start = c.pos }

    let tryFindCharMatching
        (move: Cursor -> option<Cursor>)
        (pred: char -> bool)
        (cursor: Cursor)
        : option<Cursor> =
        let rec loop curCursor =
            if pred (char curCursor) then
                Some curCursor
            else
                move curCursor |> Option.bind loop

        loop cursor

module Span =
    let range span : Range =
        let start = span.text.lineMap.FindPosition(span.start)

        let stop = span.text.lineMap.FindPosition(span.end_)

        Range.Mk(start, stop)

    let startCursor span : option<Cursor> =
        if span.start < span.end_ then
            Some { span = span; pos = span.start }
        else
            None

    let endCursor span =
        if span.start < span.end_ then
            Some { span = span; pos = span.end_ - 1 }
        else
            None

    let toCursorAt pos span =
        match span.text.lineMap.TryFindOffset pos with
        | None -> None
        | Some offset ->
            if span.start <= offset && offset < span.end_ then
                Some { span = span; pos = offset }
            else
                None

    let forward span : option<Span> =
        if span.start < span.end_ then
            Some { span with start = span.start + 1 }
        else
            None

    let startChar = startCursor >> (Option.map Cursor.char)

type Line = {
    text: Text
    line: int
} with

    override this.ToString() = $"Line {this.line}: {this.text}"

module Line =
    let ofPos (text: Text) (pos: Position) =
        if text.lineMap.TryFindOffset pos |> Option.isSome then
            Some { text = text; line = int pos.Line }
        else
            None

    let toSpan line : Span =
        let start, end_ = line.text.LineContentOffsets(line.line)

        { text = line.text; start = start; end_ = end_ }

    let toCursor = toSpan >> Span.startCursor

    let toCursorAt (pos: Position) (line: Line) = toSpan line |> Span.toCursorAt pos

    let startChar = toSpan >> Span.startChar

    /// The range of the line's content, without the line break.
    let range (line: Line) : Range = line.text.LineContentRange(line.line)

    let startCursor = toSpan >> Span.startCursor

    let endCursor = toSpan >> Span.endCursor

    let endsAt pos (line: Line) =
        let span = toSpan line

        match span.text.lineMap.TryFindOffset pos with
        | Some off -> span.end_ = off
        | None -> false

    /// The cursor on the character left of `pos`. `pos` may be the end of the line.
    let cursorBefore (pos: Position) (line: Line) : option<Cursor> =
        match toCursorAt pos line with
        | Some cursor -> Cursor.backward cursor
        | None when endsAt pos line -> endCursor line
        | None -> None
