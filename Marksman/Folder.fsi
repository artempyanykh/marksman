module Marksman.Folder

open Marksman.Misc
open Marksman.MMap
open Marksman.Config
open Marksman.Names
open Marksman.Syms
open Marksman.Paths
open Marksman.Doc

type Folder

type DocumentDifference = {
    added: Set<DocId>
    removed: Set<DocId>
    changed: Set<DocId>
    reopened: Set<DocId>
}

module Folder =
    val id: Folder -> FolderId
    val rootPath: Folder -> RootPath

    val config: Folder -> option<Config>
    val configOrDefault: Folder -> Config
    val withConfig: option<Config> -> Folder -> Folder

    val configuredMarkdownExts: Folder -> seq<string>
    val parserSettings: Folder -> ParserSettings

    val docs: Folder -> seq<Doc>
    val docCount: Folder -> int

    val checkWorkspaceFolderWithWarn: FolderId -> bool
    val tryLoad: userConfig: option<Config> -> name: string -> FolderId -> option<Folder>

    val singleFile: doc: Doc -> config: option<Config> -> Folder
    val multiFile: name: string -> FolderId -> docs: seq<Doc> -> config: option<Config> -> Folder
    val isSingleFile: Folder -> bool

    val withDoc: Doc -> Folder -> Folder
    val withoutDoc: DocId -> Folder -> option<Folder>
    val closeDoc: DocId -> Folder -> option<Folder>

    val tryFindDocByPath: AbsPath -> Folder -> option<Doc>
    /// An exact file path wins; a path without an exact match returns a document
    /// only when its canonical path identifies exactly one document.
    val tryFindDocByRelPath: RelPath -> Folder -> option<Doc>
    val tryFindDocByUrl: string -> Folder -> option<Doc>
    val findDocById: DocId -> Folder -> Doc
    val filterDocsBySlug: Slug -> Folder -> seq<Doc>
    /// The documents a reference by this name may mean: those with the title and those
    /// at the path, including documents that share a canonical path.
    val filterDocsByName: InternName -> Folder -> seq<Doc>

    val oracle: Folder -> Conn.Oracle
    val conn: Folder -> Conn.Conn
    val syms: Folder -> MMap<DocId, Sym>
    val docsDifference: Folder -> Folder -> DocumentDifference
