module Marksman.Config

open FSharpPlus
open Ionide.LanguageServerProtocol.Logging
open System
open System.IO
open System.Text.Json
open Tomlyn

type ComplWikiStyle =
    /// Document title's slug, e.g. "A B C" -> "a-b-c"
    | TitleSlug
    /// File name without an extension, e.g. "path/to/doc.md" -> "doc"
    | FileStem
    /// File path without an extension, e.g. "path/to/doc.md" -> "path/to/doc"
    | FilePathStem

module ComplWikiStyle =
    let ofString (input: string) : Result<ComplWikiStyle, string> =
        match input.ToLower() with
        | "title-slug" -> Ok TitleSlug
        | "file-stem" -> Ok FileStem
        | "file-path-stem" -> Ok FilePathStem
        | other -> Error $"Unknown ComplWikiStyle: {other}"

    let ofStringOpt input = Option.ofResult (ofString input)

type TextSync =
    | Full
    | Incremental

module TextSync =
    let ofString (input: string) : Result<TextSync, string> =
        match input.ToLower() with
        | "full" -> Ok Full
        | "incremental" -> Ok Incremental
        | other -> Error $"Unknown text sync setting: {other}"

    let ofStringOpt input = Option.ofResult (ofString input)

    let ord =
        function
        | Full -> 0
        | Incremental -> 1

/// Configuration knobs for the Marksman LSP.
///
/// Note: all config options are laid out flat to make working with the config
/// without lenses manageable.
type Config = {
    caTocEnable: option<bool>
    caTocInclude: option<array<int>>
    caCreateMissingFileEnable: option<bool>
    coreMarkdownFileExtensions: option<array<string>>
    coreMarkdownGlfmHeadingIdsEnable: option<bool>
    coreTextSync: option<TextSync>
    coreTitleFromHeading: option<bool>
    coreIncrementalReferences: option<bool>
    coreParanoid: option<bool>
    complWikiStyle: option<ComplWikiStyle>
    complCandidates: option<int>
} with

    static member Default = {
        caTocEnable = Some true
        caTocInclude = Some [| 1; 2; 3; 4; 5; 6 |]
        caCreateMissingFileEnable = Some true
        coreMarkdownFileExtensions = Some [| "md"; "markdown" |]
        coreMarkdownGlfmHeadingIdsEnable = Some true
        coreTextSync = Some Full
        coreTitleFromHeading = Some true
        coreIncrementalReferences = Some false
        coreParanoid = Some false
        complWikiStyle = Some TitleSlug
        complCandidates = Some 50
    }

    static member Empty = {
        caTocEnable = None
        caTocInclude = None
        caCreateMissingFileEnable = None
        coreMarkdownFileExtensions = None
        coreMarkdownGlfmHeadingIdsEnable = None
        coreTextSync = None
        coreTitleFromHeading = None
        coreIncrementalReferences = None
        coreParanoid = None
        complWikiStyle = None
        complCandidates = None
    }

    member this.CaTocEnable() =
        this.caTocEnable
        |> Option.orElse Config.Default.caTocEnable
        |> Option.get

    member this.CaTocInclude() =
        this.caTocInclude
        |> Option.orElse Config.Default.caTocInclude
        |> Option.get

    member this.CaCreateMissingFileEnable() =
        this.caCreateMissingFileEnable
        |> Option.orElse Config.Default.caCreateMissingFileEnable
        |> Option.get

    member this.CoreMarkdownFileExtensions() =
        this.coreMarkdownFileExtensions
        |> Option.orElse Config.Default.coreMarkdownFileExtensions
        |> Option.get

    member this.CoreMarkdownGlfmHeadingIdsEnable() =
        this.coreMarkdownGlfmHeadingIdsEnable
        |> Option.orElse Config.Default.coreMarkdownGlfmHeadingIdsEnable
        |> Option.get

    member this.CoreTextSync() =
        this.coreTextSync
        |> Option.orElse Config.Default.coreTextSync
        |> Option.get

    member this.CoreTitleFromHeading() =
        this.coreTitleFromHeading
        |> Option.orElse Config.Default.coreTitleFromHeading
        |> Option.get

    member this.CoreIncrementalReferences() =
        this.coreIncrementalReferences
        |> Option.orElse Config.Default.coreIncrementalReferences
        |> Option.get

    member this.CoreParanoid() =
        this.coreParanoid
        |> Option.orElse Config.Default.coreParanoid
        |> Option.get

    member this.ComplWikiStyle() =
        match this.complWikiStyle with
        | Some x -> x
        | None ->
            if this.CoreTitleFromHeading() then
                Option.get Config.Default.complWikiStyle
            else
                ComplWikiStyle.FileStem

    member this.ComplCandidates() =
        this.complCandidates
        |> Option.orElse Config.Default.complCandidates
        |> Option.get

/// The configuration file as written: a class per table and a property per key,
/// named as the key is. Tomlyn fills these in; what a file doesn't mention stays null.
module ConfigFile =
    type Switch() =
        member val Enable = Nullable<bool>() with get, set

    type Toc() =
        member val Enable = Nullable<bool>() with get, set
        member val Include: array<int> = null with get, set

    type CodeAction() =
        member val Toc = Toc() with get, set
        member val CreateMissingFile = Switch() with get, set

    type Markdown() =
        member val FileExtensions: array<string> = null with get, set
        member val GlfmHeadingIds = Switch() with get, set

    type Core() =
        member val Markdown = Markdown() with get, set
        member val TextSync: string = null with get, set
        member val TitleFromHeading = Nullable<bool>() with get, set
        member val IncrementalReferences = Nullable<bool>() with get, set
        member val Paranoid = Nullable<bool>() with get, set

    type Wiki() =
        member val Style: string = null with get, set

    type Completion() =
        member val Wiki = Wiki() with get, set
        member val Candidates = Nullable<int>() with get, set

    type Root() =
        member val CodeAction = CodeAction() with get, set
        member val Core = Core() with get, set
        member val Completion = Completion() with get, set

    let private serializerOptions =
        TomlSerializerOptions(PropertyNamingPolicy = JsonNamingPolicy.SnakeCaseLower)

    /// Fails with a TomlException when the text is not TOML or a value has the wrong type.
    let parse (content: string) : Root =
        TomlSerializer.Deserialize<Root>(content, serializerOptions)

    let toConfig (file: Root) : Result<Config, string> =
        let caTocInclude = Option.ofObj file.CodeAction.Toc.Include
        let complCandidates = Option.ofNullable file.Completion.Candidates

        match caTocInclude, complCandidates with
        | Some levels, _ when Array.exists (fun level -> level < 0) levels ->
            Error "code_action.toc.include: expected non-negative integers"
        | _, Some candidates when candidates <= 0 ->
            Error "completion.candidates: expected a positive number"
        | _ ->
            Ok {
                caTocEnable = Option.ofNullable file.CodeAction.Toc.Enable
                caTocInclude = caTocInclude
                caCreateMissingFileEnable =
                    Option.ofNullable file.CodeAction.CreateMissingFile.Enable
                coreMarkdownFileExtensions = Option.ofObj file.Core.Markdown.FileExtensions
                coreMarkdownGlfmHeadingIdsEnable =
                    Option.ofNullable file.Core.Markdown.GlfmHeadingIds.Enable
                coreTextSync = Option.ofObj file.Core.TextSync |> Option.bind TextSync.ofStringOpt
                coreTitleFromHeading = Option.ofNullable file.Core.TitleFromHeading
                coreIncrementalReferences = Option.ofNullable file.Core.IncrementalReferences
                coreParanoid = Option.ofNullable file.Core.Paranoid
                complWikiStyle =
                    Option.ofObj file.Completion.Wiki.Style
                    |> Option.bind ComplWikiStyle.ofStringOpt
                complCandidates = complCandidates
            }

module Config =
    let logger = LogProvider.getLoggerByName "Config"

    let merge hi low = {
        caTocEnable = hi.caTocEnable |> Option.orElse low.caTocEnable
        caTocInclude = hi.caTocInclude |> Option.orElse low.caTocInclude
        caCreateMissingFileEnable =
            hi.caCreateMissingFileEnable
            |> Option.orElse low.caCreateMissingFileEnable
        coreMarkdownFileExtensions =
            hi.coreMarkdownFileExtensions
            |> Option.orElse low.coreMarkdownFileExtensions
        coreMarkdownGlfmHeadingIdsEnable =
            hi.coreMarkdownGlfmHeadingIdsEnable
            |> Option.orElse low.coreMarkdownGlfmHeadingIdsEnable
        coreTextSync = hi.coreTextSync |> Option.orElse low.coreTextSync
        coreTitleFromHeading = hi.coreTitleFromHeading |> Option.orElse low.coreTitleFromHeading
        coreIncrementalReferences =
            hi.coreIncrementalReferences
            |> Option.orElse low.coreIncrementalReferences
        coreParanoid = hi.coreParanoid |> Option.orElse low.coreParanoid
        complWikiStyle = hi.complWikiStyle |> Option.orElse low.complWikiStyle
        complCandidates = hi.complCandidates |> Option.orElse low.complCandidates
    }

    let mergeOpt hi low =
        match low with
        | None -> hi
        | Some low ->
            match hi with
            | None -> Some low
            | Some hi -> Some(merge hi low)

    let tryParse (content: string) : option<Config> =
        let parsed =
            try
                ConfigFile.parse content |> ConfigFile.toConfig
            with :? TomlException as exn ->
                Error exn.Message

        match parsed with
        | Ok config -> Some config
        | Error err ->
            logger.error (
                Log.setMessage "Failed to parse configuration"
                >> Log.addContext "error" err
            )

            None

    let read (filepath: string) =
        try
            let content = using (new StreamReader(filepath)) (fun f -> f.ReadToEnd())
            tryParse content
        with :? FileNotFoundException ->
            None

    let private marksman = "marksman"

    let userConfigDir =
        Path.Join(
            System.Environment.GetFolderPath(System.Environment.SpecialFolder.ApplicationData),
            marksman
        )

    let userConfigFile = Path.Join(userConfigDir, "config.toml")

    let orDefault configOpt = Option.defaultValue Config.Default configOpt

let defaultMarkdownExtensions =
    Config.Default.CoreMarkdownFileExtensions() |> Seq.ofArray

type ParserSettings = {
    mdFileExt: string[]
    titleFromHeading: bool
    glfmHeadingIds: bool
} with

    static member OfConfig(config: Config) = {
        mdFileExt = config.CoreMarkdownFileExtensions()
        titleFromHeading = config.CoreTitleFromHeading()
        glfmHeadingIds = config.CoreMarkdownGlfmHeadingIdsEnable()
    }

    static member Default = ParserSettings.OfConfig(Config.Default)
