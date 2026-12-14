import VersoManual
import Verso2Shiroa.Config
import Verso2Shiroa.Adapter

namespace Verso2Shiroa

open Lean (Json Name FromJson)
open Verso.Doc
open Verso.Genre (Manual)
open Verso.Genre.Manual
open SubVerso.Highlighting

/-- Context passed down during Typst rendering. -/
structure RenderContext where
  config : ExportConfig
  currentFile : String := ""
  tagToTarget : Std.HashMap String (String × String) := {}
  adapters : List Adapter := []

private def repeatChar (c : Char) (n : Nat) : String :=
  String.ofList (List.replicate n c)

private structure RefInfo where
  canonicalName : String
  domain : Option Name := none
  remote : Option String := none
  resolvedDestination : Option Verso.Multi.Link := none
  deriving FromJson

private def severityName : Highlighted.Span.Kind → String
  | .error => "error"
  | .warning => "warning"
  | .info => "info"

private def rewriteAssetUrl (url : String) : String :=
  if url.startsWith "/static/" then
    "/assets/" ++ (url.drop "/static/".length).toString
  else if url.startsWith "static/" then
    "/assets/" ++ (url.drop "static/".length).toString
  else
    url

private def runInlineAdapters (adapters : List Adapter)
    (renderChildren : Array (Inline Manual) → String)
    (container : Manual.Inline) (xs : Array (Inline Manual)) : Option String :=
  match adapters with
  | [] => none
  | a :: rest =>
    match a.renderInline? renderChildren container xs with
    | some s => some s
    | none => runInlineAdapters rest renderChildren container xs

private def runBlockAdapters (adapters : List Adapter)
    (renderChildren : Array (Block Manual) → String)
    (container : Manual.Block) (xs : Array (Block Manual)) : Option String :=
  match adapters with
  | [] => none
  | a :: rest =>
    match a.renderBlock? renderChildren container xs with
    | some s => some s
    | none => runBlockAdapters rest renderChildren container xs

/-- Render an `Inline Manual` to Typst markup. -/
partial def renderInline (ctxt : RenderContext) : Inline Manual → String
  | .text s => escapeTypstText s
  | .emph xs => s!"_{String.join (xs.toList.map (renderInline ctxt))}_"
  | .bold xs => s!"*{String.join (xs.toList.map (renderInline ctxt))}*"
  | .code s => inlineCode s
  | .math .inline s => s!"${latexMathToTypst s}$"
  | .math .display s => s!"\n$ {latexMathToTypst s} $\n"
  | .linebreak _ => " "
  | .link xs url =>
    let label := String.join (xs.toList.map (renderInline ctxt))
    s!"#link(\"{escapeTypstString url}\")[{label}]"
  | .footnote _ xs =>
    let body := String.join (xs.toList.map (renderInline ctxt))
    s!"#footnote[{body}]"
  | .image alt url =>
    let u := rewriteAssetUrl url
    s!"#image(\"{escapeTypstString u}\", alt: \"{escapeTypstString alt}\")"
  | .concat xs =>
    String.join (xs.toList.map (renderInline ctxt))
  | .other container xs =>
    renderCustomInline ctxt container xs

where
  renderCustomInline (ctxt : RenderContext) (container : Manual.Inline) (xs : Array (Inline Manual)) : String :=
    let renderChildren := fun (children : Array (Inline Manual)) =>
      String.join (children.toList.map (renderInline ctxt))
    let fallback := renderChildren xs
    let n := container.name
    if n == `Verso.Genre.Manual.Inline.ref then
      match FromJson.fromJson? (α := RefInfo) container.data with
      | .ok info =>
        if let some _ := info.remote then
          match info.resolvedDestination with
          | some dest => s!"#link(\"{escapeTypstString dest.link}\")[{fallback}]"
          | none => fallback
        else if let some (targetFile, lbl) := ctxt.tagToTarget[info.canonicalName]? then
          if targetFile == ctxt.currentFile then
            s!"#link(<{lbl}>)[{fallback}]"
          else
            s!"#cross-link(\"/{escapeTypstString targetFile}\")[{fallback}]"
        else
          fallback
      | .error _ => fallback
    else if n == `Verso.Genre.Manual.Inline.lean
         || n == `Verso.Genre.Manual.ExternalLean.Inline.lean
         || n == `Verso.Genre.Manual.InlineLean.Inline.lean
         || n == `Verso.Genre.Manual.InlineLean.Inline.name
         || n == `Verso.Genre.Manual.Docstring.Inline.conv
         || n == `Verso.Genre.Manual.tacticInline then
      if !xs.isEmpty then
        fallback
      else
        match extractHighlightedCode container.data with
        | some code => inlineCode code.trimAscii.toString
        | none => fallback
    else if n == `Verso.Genre.Manual.Inline.leanOutput
         || n == `Verso.Genre.Manual.ExternalLean.Inline.leanOutput
         || n == `Verso.Genre.Manual.InlineLean.Inline.leanOutput then
      match extractLeanMessage container.data with
      | some (_, msg) => inlineCode msg.trimAscii.toString
      | none => fallback
    else if n == `Verso.Genre.Manual.deftech
         || n == `Verso.Genre.Manual.tech
         || n == `Verso.Genre.Manual.Inline.deftech
         || n == `Verso.Genre.Manual.Inline.tech then
      fallback
    else if n == `Verso.Genre.Manual.Inline.option
         || n == `Verso.Genre.Manual.Inline.tactic then
      inlineCode fallback
    else if n == `Verso.Genre.Manual.Inline.margin then
      s!"#footnote[{fallback}]"
    else if n == `Verso.Genre.Manual.Inline.draft then
      fallback
    else
      (runInlineAdapters ctxt.adapters renderChildren container xs).getD fallback

/-- Render a `Block Manual` to Typst markup. -/
partial def renderBlock (ctxt : RenderContext) : Block Manual → String
  | .para xs =>
    String.join (xs.toList.map (renderInline ctxt)) |>.trimAscii.toString
  | .code s =>
    formatCodeBlock s
  | .ul items =>
    let rendered := items.toList.map fun item =>
      let body := String.intercalate "\n\n" (item.contents.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      let lines := body.splitOn "\n"
      match lines with
      | [] => "- "
      | first :: rest =>
        let firstLine := s!"- {first}"
        let restLines := rest.map fun l => if l.isEmpty then "" else "  " ++ l
        String.intercalate "\n" (firstLine :: restLines)
    String.intercalate "\n" rendered
  | .ol _start items =>
    let rendered := items.toList.map fun item =>
      let body := String.intercalate "\n\n" (item.contents.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      let lines := body.splitOn "\n"
      match lines with
      | [] => "+ "
      | first :: rest =>
        let firstLine := s!"+ {first}"
        let restLines := rest.map fun l => if l.isEmpty then "" else "  " ++ l
        String.intercalate "\n" (firstLine :: restLines)
    String.intercalate "\n" rendered
  | .dl items =>
    let rendered := items.toList.map fun item =>
      let term := String.join (item.term.toList.map (renderInline ctxt))
      let desc := String.intercalate "\n\n" (item.desc.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      s!"/ {term}: {desc.replace "\n" "\n  "}"
    String.intercalate "\n" rendered
  | .blockquote items =>
    let body := String.intercalate "\n\n" (items.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
    s!"#quote(block: true)[\n{body}\n]"
  | .concat xs =>
    String.intercalate "\n\n" (xs.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
  | .other container xs =>
    renderCustomBlock ctxt container xs

where
  renderTable (ctxt : RenderContext) (data : Json) (xs : Array (Block Manual)) : String :=
    let cols : Nat := match data with
      | .arr items => match (items[0]? : Option Json) with
        | some (.num n) => if n.toFloat > 0 then n.toFloat.toUInt64.toNat else 1
        | _ => 1
      | _ => 1
    let hasHeader : Bool := match data with
      | .arr items => match (items[1]? : Option Json) with
        | some (.arr sub) => match (sub[0]? : Option Json) with
          | some (.bool b) => b
          | _ => false
        | _ => false
      | _ => false
    let cells : List String := match (xs[0]? : Option (Block Manual)) with
      | some (.ul listItems) =>
        listItems.toList.map fun item =>
          String.intercalate "\n\n" (item.contents.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
      | _ => []
    if cells.isEmpty then ""
    else
      let (headerLine, bodyCells) :=
        if hasHeader && cells.length >= cols then
          let hdr := String.intercalate ", " ((cells.take cols).map fun c => s!"[{c}]")
          ([s!"  table.header({hdr}),"], cells.drop cols)
        else
          ([], cells)
      let bodyLines := bodyCells.map fun c => s!"  [{c}],"
      String.intercalate "\n" (["#table(", s!"  columns: {cols},"] ++ headerLine ++ bodyLines ++ [")"])

  renderCustomBlock (ctxt : RenderContext) (container : Manual.Block) (xs : Array (Block Manual)) : String :=
    let renderChildren := fun (children : Array (Block Manual)) =>
      String.intercalate "\n\n" (children.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
    let n := container.name
    if n == `Verso.Genre.Manual.Block.paragraph then
      renderChildren xs
    else if n == `Verso.Genre.Manual.Block.lean
         || n == `Verso.Genre.Manual.ExternalLean.Block.lean
         || n == `Verso.Genre.Manual.InlineLean.Block.lean
         || n == `Verso.Genre.Manual.Block.signature then
      match extractHighlightedCode container.data with
      | some code => formatCodeBlock code "lean"
      | none => renderChildren xs
    else if n == `Verso.Genre.Manual.Block.leanOutput
         || n == `Verso.Genre.Manual.ExternalLean.Block.leanOutput
         || n == `Verso.Genre.Manual.InlineLean.Block.leanOutput
         || n == `Verso.Genre.Manual.Block.syntaxError then
      match extractLeanMessage container.data with
      | some (sev, msg) =>
        s!"#lean-output(\"{severityName sev}\")[\n{formatCodeBlock msg "text"}\n]"
      | none => renderChildren xs
    else if n == `Verso.Genre.Manual.InlineLean.Block.exampleFile then
      let filename : String := match container.data.getObjVal? "other" with
        | .ok o => (o.getObjValAs? String "file").toOption.getD ""
        | .error _ => ""
      let inner := match (xs[0]? : Option (Block Manual)) with
        | some (.code c) => formatCodeBlock c "lean"
        | _ => renderChildren xs
      if filename.isEmpty then inner
      else s!"#example-file(\"{escapeTypstString filename}\")[\n{inner}\n]"
    else if n == `Verso.Genre.Manual.Block.table then
      renderTable ctxt container.data xs
    else if n == `Verso.Genre.Manual.Block.margin then
      s!"#callout[\n{renderChildren xs}\n]"
    else if n == `Verso.Genre.Manual.Block.draft then
      renderChildren xs
    else
      (runBlockAdapters ctxt.adapters renderChildren container xs).getD (renderChildren xs)

/-- Recursively render a `Part Manual` body. When `splitRemaining > 0`, `subParts` are omitted because they are emitted as separate files. -/
partial def renderPartBody (ctxt : RenderContext) (part : Part Manual) (level : Nat := 2) (splitRemaining : Nat := 0) : String :=
  let body := String.intercalate "\n\n" (part.content.toList.map (renderBlock ctxt) |>.filter (!·.isEmpty))
  if splitRemaining > 0 then
    body
  else
    let subChunks := part.subParts.toList.map fun sub =>
      let titleStr :=
        let rendered := String.join (sub.title.toList.map (renderInline ctxt))
        if rendered.isEmpty then escapeTypstText sub.titleString else rendered
      let labelStr := match sub.metadata.bind (·.tag) with
        | some t => s!" <{slugify t}>"
        | none => ""
      let eqs := repeatChar '=' (min level 6)
      let subBody := renderPartBody ctxt sub (level + 1) 0
      if subBody.isEmpty then s!"{eqs} {titleStr}{labelStr}"
      else s!"{eqs} {titleStr}{labelStr}\n\n{subBody}"
    let all := ([body] ++ subChunks).filter (!·.isEmpty)
    String.intercalate "\n\n" all

end Verso2Shiroa
