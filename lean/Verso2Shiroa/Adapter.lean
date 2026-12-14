import VersoManual

namespace Verso2Shiroa

open Lean (Json Name FromJson)
open Verso.Doc
open Verso.Genre (Manual)
open Verso.Genre.Manual
open SubVerso.Highlighting

/-- Escape characters that have special meaning in Typst markup mode. -/
def escapeTypstText (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    match c with
    | '\\' => out := out ++ "\\\\"
    | '#'  => out := out ++ "\\#"
    | '$'  => out := out ++ "\\$"
    | '*'  => out := out ++ "\\*"
    | '_'  => out := out ++ "\\_"
    | '<'  => out := out ++ "\\<"
    | '>'  => out := out ++ "\\>"
    | '@'  => out := out ++ "\\@"
    | '['  => out := out ++ "\\["
    | ']'  => out := out ++ "\\]"
    | '`'  => out := out ++ "\\`"
    | '~'  => out := out ++ "\\~"
    | _    => out := out.push c
  return out

/-- Escape a string for use inside Typst double quotes. -/
def escapeTypstString (s : String) : String := Id.run do
  let mut out := ""
  for c in s.toList do
    match c with
    | '\\' => out := out ++ "\\\\"
    | '"'  => out := out ++ "\\\""
    | '\n' => out := out ++ "\\n"
    | '\r' => out := out ++ "\\r"
    | '\t' => out := out ++ "\\t"
    | _    => out := out.push c
  return out

/-- Convert an arbitrary title or tag into a Typst-safe, filesystem-safe slug. -/
def slugify (s : String) : String := Id.run do
  let mut parts : List String := []
  let mut cur := ""
  for c in s.toLower.toList do
    if c.isAlphanum then
      cur := cur.push c
    else if !cur.isEmpty then
      parts := parts ++ [cur]
      cur := ""
  if !cur.isEmpty then
    parts := parts ++ [cur]
  if parts.isEmpty then "section" else String.intercalate "-" parts

/-- Choose a backtick fence longer than any run of backticks in `code`. -/
def codeFence (code : String) : String := Id.run do
  let mut maxRun := 2
  let mut cur := 0
  for c in code.toList do
    if c == '`' then
      cur := cur + 1
      if cur > maxRun then maxRun := cur
    else
      cur := 0
  return String.ofList (List.replicate (maxRun + 1) '`')

/-- Format a fenced code block safely in Typst. -/
def formatCodeBlock (code : String) (lang : String := "") : String :=
  let trimmed := code.trimAscii.toString
  let fence := codeFence trimmed
  if lang.isEmpty then s!"{fence}\n{trimmed}\n{fence}"
  else s!"{fence}{lang}\n{trimmed}\n{fence}"

/-- Format inline code safely in Typst, falling back to `#raw("...")` if it contains backticks. -/
def inlineCode (code : String) : String :=
  if code.contains '`' then
    s!"#raw(\"{escapeTypstString code}\")"
  else
    s!"`{code}`"

/-- Lightweight LaTeX-to-Typst math translator for common Verso math expressions. -/
def latexMathToTypst (s : String) : String := Id.run do
  let mut out := s.trimAscii.toString
  -- Replace common LaTeX commands
  let pairs : List (String × String) := [
    ("\\left|", "|"), ("\\right|", "|"),
    ("\\left(", "("), ("\\right)", ")"),
    ("\\left[", "["), ("\\right]", "]"),
    ("\\left\\{", "\\{"), ("\\right\\}", "\\}"),
    ("\\rightarrow", "->"), ("\\to", "->"),
    ("\\mapsto", "|->"),
    ("\\times", "times"),
    ("\\leq", "<="), ("\\le", "<="),
    ("\\geq", ">="), ("\\ge", ">="),
    ("\\neq", "!="), ("\\ne", "!="),
    ("\\forall", "forall"), ("\\exists", "exists"),
    ("\\notin", "in.not"), ("\\in", "in"),
    ("\\cdot", "dot"), ("\\cdots", "..."),
    ("\\ldots", "..."), ("\\dots", "..."),
    ("\\land", "and"), ("\\lor", "or"), ("\\neg", "not"),
    ("\\ast", "ast"), ("\\vdash", "tack.r"), ("\\models", "tack.r.double"),
    ("\\alpha", "alpha"), ("\\beta", "beta"), ("\\gamma", "gamma"),
    ("\\delta", "delta"), ("\\epsilon", "epsilon"), ("\\lambda", "lambda"),
    ("\\mu", "mu"), ("\\pi", "pi"), ("\\rho", "rho"),
    ("\\sigma", "sigma"), ("\\tau", "tau"), ("\\phi", "phi"),
    ("\\psi", "psi"), ("\\omega", "omega"),
    ("\\Gamma", "Gamma"), ("\\Delta", "Delta"), ("\\Sigma", "Sigma"), ("\\Omega", "Omega"),
    ("\\mid", "|"),
    ("\\ ", " ")
  ]
  for (pat, rep) in pairs do
    out := out.replace pat rep
  -- Convert \begin{cases} ... \end{cases} -> cases(...)
  while true do
    let parts := out.splitOn "\\begin{cases}"
    if parts.length <= 1 then break
    let head := parts[0]!
    let tail := String.intercalate "\\begin{cases}" parts.tail!
    let endParts := tail.splitOn "\\end{cases}"
    if endParts.length <= 1 then break
    let body := endParts[0]!
    let after := String.intercalate "\\end{cases}" endParts.tail!
    let rows := (body.splitOn "\\\\").map (·.trimAscii.toString) |>.filter (!·.isEmpty)
    let typBody := String.intercalate ",\n" rows
    out := s!"{head}cases(\n{typBody}\n){after}"
  -- Convert \frac{a}{b} -> frac(a, b)
  while true do
    let parts := out.splitOn "\\frac{"
    if parts.length <= 1 then break
    let head := parts[0]!
    let tail := String.intercalate "\\frac{" parts.tail!
    let extractBrace (s : String) : Option (String × String) := Id.run do
      let mut depth : Nat := 1
      let mut inner := ""
      let mut restChars : List Char := []
      let mut done := false
      for c in s.toList do
        if done then
          restChars := restChars ++ [c]
        else if c == '{' then
          depth := depth + 1
          inner := inner.push c
        else if c == '}' then
          depth := depth - 1
          if depth == 0 then done := true
          else inner := inner.push c
        else
          inner := inner.push c
      if done then some (inner, String.ofList restChars) else none
    match extractBrace tail with
    | none => break
    | some (num, afterNum) =>
      if afterNum.startsWith "{" then
        match extractBrace (afterNum.drop 1).toString with
        | none => break
        | some (den, afterDen) =>
          out := s!"{head}frac({num}, {den}){afterDen}"
      else
        break
  -- Convert \mathrm{...}, \text{...}, \mathtt{...} -> "..."
  for mac in ["\\mathrm{", "\\text{", "\\mathtt{"] do
    while true do
      let parts := out.splitOn mac
      if parts.length <= 1 then break
      let head := parts[0]!
      let tail := String.intercalate mac parts.tail!
      let inner := (tail.takeWhile (· != '}')).toString
      let after := (tail.drop (inner.length + 1)).toString
      out := s!"{head}\"{inner}\"{after}"
  -- Convert ^{...} and _{...} to ^(...) and _(...)
  for op in ["^{", "_{"] do
    let typOp := if op == "^{" then "^(" else "_("
    while true do
      let parts := out.splitOn op
      if parts.length <= 1 then break
      let head := parts[0]!
      let tail := String.intercalate op parts.tail!
      let mut depth : Nat := 1
      let mut inner := ""
      let mut restChars : List Char := []
      let mut done := false
      for c in tail.toList do
        if done then
          restChars := restChars ++ [c]
        else if c == '{' then
          depth := depth + 1
          inner := inner.push c
        else if c == '}' then
          depth := depth - 1
          if depth == 0 then done := true
          else inner := inner.push c
        else
          inner := inner.push c
      let after := String.ofList restChars
      out := s!"{head}{typOp}{inner}){after}"
  return out

/-- Extract plain Lean source code from a `Highlighted` JSON payload `(cfg, hls, defines)`, `Array Highlighted`, or `Highlighted`. -/
def extractHighlightedCode (data : Json) : Option String :=
  match data with
  | .arr #[_cfgJson, hlJson, _definesJson] =>
    match FromJson.fromJson? (α := Highlighted) hlJson with
    | .ok hl => some (hl.deIndent hl.indentation).toString
    | .error _ => none
  | .arr items =>
    let decoded := items.toList.filterMap fun item =>
      match FromJson.fromJson? (α := Highlighted) item with
      | .ok hl => some (hl.deIndent hl.indentation).toString
      | .error _ => none
    if decoded.isEmpty then none
    else some (String.intercalate "\n" decoded)
  | _ =>
    match FromJson.fromJson? (α := Highlighted) data with
    | .ok hl => some (hl.deIndent hl.indentation).toString
    | .error _ => none

/-- Extract `(Highlighted.Span.Kind, String)` from a `Block.leanOutput` / `Inline.leanOutput` JSON payload. -/
def extractLeanMessage (data : Json) : Option (Highlighted.Span.Kind × String) :=
  match FromJson.fromJson? (α := Highlighted.Message × Bool × List Name) data with
  | .ok (msg, _summarize, expandTraces) =>
    some (msg.severity, msg.toString expandTraces)
  | .error _ =>
    match FromJson.fromJson? (α := Highlighted.Message × Bool) data with
    | .ok (msg, _) => some (msg.severity, msg.toString)
    | .error _ =>
      match FromJson.fromJson? (α := Highlighted.Message) data with
      | .ok msg => some (msg.severity, msg.toString)
      | .error _ => none

/--
Pluggable adapter interface for rendering book-specific `Verso.Genre.Manual` extensions to Typst.
-/
structure Adapter where
  name : String
  renderBlock? :
    (renderChildren : Array (Block Manual) → String) →
    Manual.Block →
    Array (Block Manual) →
    Option String := fun _ _ _ => none
  renderInline? :
    (renderChildren : Array (Inline Manual) → String) →
    Manual.Inline →
    Array (Inline Manual) →
    Option String := fun _ _ _ => none

/--
Generic structural fallback adapter: inspects `container.data` by JSON shape
(`Highlighted`, `Highlighted.Goal`, `Highlighted.Message`) when no named adapter matches.
-/
def genericStructuralAdapter : Adapter where
  name := "generic-structural"
  renderBlock? _ container _ :=
    match extractHighlightedCode container.data with
    | some code =>
      let code := code.trimAsciiEnd.toString
      if code.isEmpty then none
      else some (formatCodeBlock code "lean")
    | none =>
      match FromJson.fromJson? (α := Array (Highlighted.Goal Highlighted)) container.data with
      | .ok goals =>
        if goals.isEmpty then none
        else
          let txt := String.intercalate "\n\n" (goals.toList.map (·.toString.trimAsciiEnd.toString))
          some (formatCodeBlock txt "lean")
      | .error _ => none
  renderInline? _ container _ :=
    match extractHighlightedCode container.data with
    | some code =>
      let trimmed := code.trimAscii.toString
      if trimmed.isEmpty then none else some (inlineCode trimmed)
    | none =>
      match FromJson.fromJson? (α := Highlighted.Goal Highlighted) container.data with
      | .ok g => some (inlineCode g.toString.trimAscii.toString)
      | .error _ => none

end Verso2Shiroa
