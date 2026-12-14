import VersoManual
import Verso2Shiroa.Config
import Verso2Shiroa.Adapters
import Verso2Shiroa.Render

namespace Verso2Shiroa

open Lean (Json Name FromJson)
open Verso.Doc (Part)
open Verso.Genre (Manual)
open Verso.Genre.Manual

private partial def collectTagsInFile (part : Part Manual) (filePath : String) (splitRemaining : Nat)
    (acc : Std.HashMap String (String × String) := {}) :
    Std.HashMap String (String × String) := Id.run do
  let mut m := acc
  if let some md := part.metadata then
    if let some t := md.tag then
      m := m.insert t (filePath, slugify t)
  if splitRemaining == 0 then
    for sub in part.subParts do
      m := collectTagsInFile sub filePath 0 m
  return m

/-- Recursively copy a directory tree in pure Lean. -/
partial def copyDirRecursive (src dst : System.FilePath) : IO Unit := do
  if !(← src.isDir) then return
  IO.FS.createDirAll dst
  for entry in ← src.readDir do
    let srcPath := entry.path
    let dstPath := dst / entry.fileName
    if ← srcPath.isDir then
      copyDirRecursive srcPath dstPath
    else
      let bytes ← IO.FS.readBinFile srcPath
      IO.FS.writeBinFile dstPath bytes

/-- Recursively copy book media assets (excluding Verso HTML theme `fonts/` and `.css`/`.js`). -/
partial def copyStaticAssets (src dst : System.FilePath) : IO Unit := do
  if !(← src.isDir) then return
  IO.FS.createDirAll dst
  for entry in ← src.readDir do
    let name := entry.fileName
    let srcPath := entry.path
    let dstPath := dst / name
    if ← srcPath.isDir then
      if name != "fonts" then
        copyStaticAssets srcPath dstPath
    else
      if !name.endsWith ".css" && !name.endsWith ".js" then
        let bytes ← IO.FS.readBinFile srcPath
        IO.FS.writeBinFile dstPath bytes

private def pad2 (n : Nat) : String :=
  if n < 10 then s!"0{n}" else s!"{n}"

private def findTemplatesDir : IO (Option System.FilePath) := do
  let appDir ← IO.appDir
  let candidates : List System.FilePath := [
    appDir / ".." / ".." / ".." / "templates",
    "convertor/verso2shiroa/templates",
    "templates"
  ]
  for c in candidates do
    if ← (c / "page.typ").pathExists then
      return some c
  return none

private structure ChapterEntry where
  relPath : String
  title : String
  numPrefix : Option String
  isPrefix : Bool
  indentLevel : Nat
  splitRemaining : Nat
  part : Part Manual

private partial def collectChapterEntries
    (parts : Array (Part Manual)) (dirPrefix : String)
    (indentLevel : Nat) (splitRemaining : Nat)
    (parentNum : Option String := none) (forcePrefix : Bool := false) : Array ChapterEntry := Id.run do
  let mut acc : Array ChapterEntry := #[]
  let mut numberedIdx : Nat := 0
  for (sub, idx) in parts.toList.zipIdx do
    let fileNum := idx + 1
    let tagOrTitle := (sub.metadata.bind (·.tag)).getD sub.titleString
    let slug := slugify tagOrTitle
    let stem := s!"{dirPrefix}/{pad2 fileNum}-{slug}"
    let relPath := s!"{stem}.typ"
    let isPrefix := forcePrefix || match sub.metadata with
      | some m => !m.number
      | none => false
    if !isPrefix then
      numberedIdx := numberedIdx + 1
    let myNum : Option String :=
      if isPrefix then none
      else match parentNum with
        | some p => some s!"{p}.{numberedIdx}"
        | none => some s!"{numberedIdx}"
    let childSplit := if splitRemaining > 0 then splitRemaining - 1 else 0
    acc := acc.push {
      relPath := relPath
      title := sub.titleString
      numPrefix := myNum.map (· ++ ".")
      isPrefix := isPrefix
      indentLevel := indentLevel
      splitRemaining := childSplit
      part := sub
    }
    if childSplit > 0 && !sub.subParts.isEmpty then
      acc := acc ++ collectChapterEntries sub.subParts stem (indentLevel + 1) childSplit myNum isPrefix
  return acc

/-- Export a `Part Manual` document to a complete Shiroa Typst book project. -/
def exportShiroaProject (config : ExportConfig) (doc : Part Manual) : IO Unit := do
  let chaptersDir := config.outputDir / "chapters"
  let templatesDir := config.outputDir / "templates"
  let assetsDir := config.outputDir / "assets"

  IO.FS.createDirAll chaptersDir
  IO.FS.createDirAll templatesDir

  if let some srcTmpl ← findTemplatesDir then
    copyDirRecursive srcTmpl templatesDir
  else
    throw <| .userError "Could not locate shiroa `templates/` directory."

  if let some staticDir := config.staticDir? then
    if ← staticDir.isDir then
      if ← assetsDir.isDir then
        IO.FS.removeDirAll assetsDir
      copyStaticAssets staticDir assetsDir

  let mut entries : Array ChapterEntry := #[]
  if !doc.content.isEmpty then
    let prefacePart : Part Manual := {
      title := #[.text "Preface"]
      titleString := "Preface"
      metadata := none
      content := doc.content
      subParts := #[]
    }
    entries := entries.push {
      relPath := "chapters/00-preface.typ"
      title := "Preface"
      numPrefix := none
      isPrefix := true
      indentLevel := 0
      splitRemaining := 0
      part := prefacePart
    }

  let depth := max 1 config.splitDepth
  entries := entries ++ collectChapterEntries doc.subParts "chapters" 0 depth

  let mut tagToTarget : Std.HashMap String (String × String) := {}
  if let some md := doc.metadata then
    if let some t := md.tag then
      tagToTarget := tagToTarget.insert t ("chapters/00-preface.typ", slugify t)
  for entry in entries do
    tagToTarget := collectTagsInFile entry.part entry.relPath entry.splitRemaining tagToTarget

  for entry in entries do
    let ctxt : RenderContext := {
      config := config
      currentFile := entry.relPath
      tagToTarget := tagToTarget
      adapters := defaultAdapters
    }
    let chapFile := config.outputDir / entry.relPath
    if let some parentDir := chapFile.parent then
      IO.FS.createDirAll parentDir
    let anchorLine := match entry.part.metadata.bind (·.tag) with
      | some t => s!"#metadata(none) <{slugify t}>\n\n"
      | none => ""
    let displayTitle := match entry.numPrefix with
      | some n => s!"{n} {entry.title}"
      | none => entry.title
    let body := renderPartBody ctxt entry.part (level := 2) (splitRemaining := entry.splitRemaining)
    let chapterArg := if entry.indentLevel == 0 then ", is-chapter: true" else ""
    let fileContent :=
      "#import \"/book.typ\": book-page, cross-link, lean-output, example-file, callout\n" ++
      s!"#show: book-page.with(title: \"{escapeTypstString displayTitle}\"{chapterArg})\n\n" ++
      anchorLine ++
      s!"{body}\n"
    IO.FS.writeFile chapFile fileContent

  let bookTitle := config.titleOverride?.getD doc.titleString
  let authors : List String := match doc.metadata with
    | some m => m.authors
    | none => []
  let authorsTyp :=
    let quoted := authors.map fun a => s!"\"{escapeTypstString a}\""
    match quoted with
    | [] => ""
    | [single] => single ++ ","
    | many => String.intercalate ", " many

  let summaryLines := entries.toList.map fun e =>
    let displayTitle := match e.numPrefix with
      | some n => s!"{n} {e.title}"
      | none => e.title
    let escapedTitle := escapeTypstText displayTitle
    let isGroupHeader := e.indentLevel == 0 && e.relPath != "chapters/00-preface.typ"
    let chapterLine :=
      if e.isPrefix then
        s!"    - #prefix-chapter(\"{e.relPath}\")[{escapedTitle}]"
      else
        s!"    - #chapter(\"{e.relPath}\")[{escapedTitle}]"
    if isGroupHeader then
      s!"    = {escapedTitle}\n{chapterLine}"
    else
      chapterLine

  let repoLine := match config.repository? with
    | some r => s!"  repository: \"{escapeTypstString r}\",\n"
    | none => ""

  let bookTyp :=
    "#import \"@preview/shiroa:0.4.0\": *\n\n" ++
    "#show: book\n\n" ++
    "#book-meta(\n" ++
    s!"  title: \"{escapeTypstString bookTitle}\",\n" ++
    s!"  authors: ({authorsTyp}),\n" ++
    repoLine ++
    "  summary: [\n" ++
    String.intercalate "\n" summaryLines ++ "\n" ++
    "  ],\n" ++
    ")\n\n" ++
    "// re-export page template and helpers\n" ++
    "#import \"/templates/page.typ\": project\n" ++
    "#import \"/templates/helpers.typ\": lean-output, example-file, callout\n" ++
    "#let book-page = project\n" ++
    "#let cross-link = cross-link\n"
  IO.FS.writeFile (config.outputDir / "book.typ") bookTyp
  IO.println s!"[verso2shiroa] Wrote {entries.size} chapters + book.typ to {config.outputDir}"

end Verso2Shiroa
