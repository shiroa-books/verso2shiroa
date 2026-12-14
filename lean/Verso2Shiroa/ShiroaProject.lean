import VersoManual
import Verso2Shiroa.Config
import Verso2Shiroa.Adapters
import Verso2Shiroa.Render

namespace Verso2Shiroa

open Lean (Json Name FromJson)
open Verso.Doc (Part)
open Verso.Genre (Manual)
open Verso.Genre.Manual

private partial def collectTags (part : Part Manual) (acc : Std.HashMap String String := {}) :
    Std.HashMap String String := Id.run do
  let mut m := acc
  if let some md := part.metadata then
    if let some t := md.tag then
      m := m.insert t (slugify t)
  for sub in part.subParts do
    m := collectTags sub m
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

private def pad2 (n : Nat) : String :=
  if n < 10 then s!"0{n}" else s!"{n}"

private def pageTemplateContent : String :=
"#import \"@preview/shiroa:0.3.1\": *

#let page(title: \"\", body) = {
  set document(title: title)
  set text(size: 11pt)
  show heading: set block(above: 1.4em, below: 0.8em)
  body
}

#let lean-output(severity, body) = {
  let colors = (
    info: (bg: rgb(\"#f3f6fa\"), stroke: rgb(\"#4a7ab5\"), label: \"Output\"),
    warning: (bg: rgb(\"#fff8e6\"), stroke: rgb(\"#d99b26\"), label: \"Warning\"),
    error: (bg: rgb(\"#fdf2f2\"), stroke: rgb(\"#c94a4a\"), label: \"Error\"),
  )
  let style = colors.at(severity, default: colors.info)
  block(
    width: 100%,
    inset: 8pt,
    radius: 4pt,
    fill: style.bg,
    stroke: (left: 3pt + style.stroke),
  )[
    #text(size: 8.5pt, weight: \"bold\", fill: style.stroke)[#style.label]
    #v(2pt)
    #body
  ]
}

#let example-file(filename, body) = {
  block(width: 100%)[
    #text(size: 8.5pt, style: \"italic\", fill: luma(90))[File: `#filename`]
    #body
  ]
}

#let callout(title: none, body) = {
  block(
    width: 100%,
    inset: 10pt,
    radius: 4pt,
    fill: luma(246),
    stroke: (left: 3pt + luma(160)),
  )[
    #if title != none [
      #text(weight: \"bold\")[#title]
      #v(3pt)
    ]
    #body
  ]
}
"

private structure ChapterEntry where
  relPath : String
  title : String
  isPrefix : Bool
  indentLevel : Nat
  splitRemaining : Nat
  part : Part Manual

private partial def collectChapterEntries
    (parts : Array (Part Manual)) (dirPrefix : String)
    (indentLevel : Nat) (splitRemaining : Nat) : Array ChapterEntry := Id.run do
  let mut acc : Array ChapterEntry := #[]
  for (sub, idx) in parts.toList.zipIdx do
    let num := idx + 1
    let tagOrTitle := (sub.metadata.bind (·.tag)).getD sub.titleString
    let slug := slugify tagOrTitle
    let stem := s!"{dirPrefix}/{pad2 num}-{slug}"
    let relPath := s!"{stem}.typ"
    let isPrefix := match sub.metadata with
      | some m => !m.number
      | none => false
    let childSplit := if splitRemaining > 0 then splitRemaining - 1 else 0
    acc := acc.push {
      relPath := relPath
      title := sub.titleString
      isPrefix := isPrefix
      indentLevel := indentLevel
      splitRemaining := childSplit
      part := sub
    }
    if childSplit > 0 && !sub.subParts.isEmpty then
      acc := acc ++ collectChapterEntries sub.subParts stem (indentLevel + 1) childSplit
  return acc

/-- Export a `Part Manual` document to a complete Shiroa Typst book project. -/
def exportShiroaProject (config : ExportConfig) (doc : Part Manual) : IO Unit := do
  let chaptersDir := config.outputDir / "chapters"
  let templateDir := config.outputDir / "template"
  let assetsDir := config.outputDir / "assets"

  IO.FS.createDirAll chaptersDir
  IO.FS.createDirAll templateDir

  if let some staticDir := config.staticDir? then
    if ← staticDir.isDir then
      copyDirRecursive staticDir assetsDir

  let tagToLabel := collectTags doc
  let ctxt : RenderContext := {
    config := config
    tagToLabel := tagToLabel
    adapters := defaultAdapters
  }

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
      isPrefix := true
      indentLevel := 0
      splitRemaining := 0
      part := prefacePart
    }

  let depth := max 1 config.splitDepth
  entries := entries ++ collectChapterEntries doc.subParts "chapters" 0 depth

  IO.FS.writeFile (templateDir / "page.typ") pageTemplateContent

  for entry in entries do
    let chapFile := config.outputDir / entry.relPath
    if let some parentDir := chapFile.parent then
      IO.FS.createDirAll parentDir
    let labelStr := match entry.part.metadata.bind (·.tag) with
      | some t => s!" <{slugify t}>"
      | none => ""
    let heading := s!"= {escapeTypstText entry.title}{labelStr}"
    let body := renderPartBody ctxt entry.part (level := 2) (splitRemaining := entry.splitRemaining)
    let fileContent :=
      "#import \"/template/page.typ\": *\n" ++
      s!"#show: page.with(title: \"{escapeTypstString entry.title}\")\n\n" ++
      s!"{heading}\n\n{body}\n"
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
    let escapedTitle := escapeTypstText e.title
    let pad := String.ofList (List.replicate (e.indentLevel * 2) ' ')
    if e.isPrefix && e.indentLevel == 0 then
      s!"    #prefix-chapter(\"{e.relPath}\")[{escapedTitle}]"
    else
      s!"    {pad}- #chapter(\"{e.relPath}\")[{escapedTitle}]"

  let repoLine := match config.repository? with
    | some r => s!"  repository: \"{escapeTypstString r}\",\n"
    | none => ""

  let bookTyp :=
    "#import \"@preview/shiroa:0.3.1\": *\n\n" ++
    "#show: book\n\n" ++
    "#book-meta(\n" ++
    s!"  title: \"{escapeTypstString bookTitle}\",\n" ++
    s!"  authors: ({authorsTyp}),\n" ++
    repoLine ++
    "  summary: [\n" ++
    String.intercalate "\n" summaryLines ++ "\n" ++
    "  ],\n" ++
    ")\n"
  IO.FS.writeFile (config.outputDir / "book.typ") bookTyp
  IO.println s!"[verso2shiroa] Wrote {entries.size} chapters + book.typ to {config.outputDir}"

end Verso2Shiroa
