import Verso2Shiroa.Config
import Verso2Shiroa.ShiroaProject

namespace Verso2Shiroa

open Lean (Json FromJson)
open Verso.Doc (Part)
open Verso.Genre (Manual)

/-- Load `Part Manual` resiliently from a Verso `--delay-html-multi` `SavedState` JSON file. -/
def loadStateResilient (file : System.FilePath) : IO (Part Manual) := do
  let raw ← IO.FS.readFile file
  let json ← match Json.parse raw with
    | .ok j => pure j
    | .error e => throw <| .userError s!"Error parsing {file}: {e}"
  let textJson ← match json.getObjVal? "text" with
    | .ok j => pure j
    | .error e => throw <| .userError s!"Missing 'text' in {file}: {e}"
  match FromJson.fromJson? (α := Part Manual) textJson with
  | .ok t => pure t
  | .error e => throw <| .userError s!"Error deserializing 'text' from {file}: {e}"

private def trimIdentToken (s : String) : String :=
  let s := s.trimAscii.toString
  if s.startsWith "«" then
    let rest := (s.drop 1).toString
    (rest.takeWhile (· != '»')).toString
  else
    (s.takeWhile fun c => c.isAlphanum || c == '_' || c == '\'' || c == '-').toString

/-- Best-effort detection of the primary `lean_exe` target in a Verso book directory. -/
def detectLakeExe (bookDir : System.FilePath) : IO (Option String) := do
  let lakefileLean := bookDir / "lakefile.lean"
  if ← lakefileLean.pathExists then
    let text ← IO.FS.readFile lakefileLean
    for line in text.splitOn "\n" do
      let parts := line.splitOn "lean_exe "
      if parts.length > 1 then
        let tok := trimIdentToken parts[1]!
        if !tok.isEmpty then return some tok
    for line in text.splitOn "\n" do
      let parts := line.splitOn "package "
      if parts.length > 1 then
        let tok := trimIdentToken parts[1]!
        if !tok.isEmpty && (← (bookDir / "Main.lean").pathExists) then
          return some tok

  let lakefileToml := bookDir / "lakefile.toml"
  if ← lakefileToml.pathExists then
    let text ← IO.FS.readFile lakefileToml
    let mut inExe := false
    for line in text.splitOn "\n" do
      let t := line.trimAscii.toString
      if t.startsWith "[[" then
        inExe := t == "[[lean_exe]]"
      else if inExe && t.startsWith "name" then
        let parts := t.splitOn "\""
        if parts.length >= 2 then
          return some parts[1]!
  return none

/-- Run `lake exe <exe> --delay-html-multi <stateFile>` inside `bookDir`. -/
def runVersoDelayState (bookDir : System.FilePath) (exeName : String)
    (stateFile tmpOutDir : System.FilePath) : IO Unit := do
  let args := #[
    "exe", exeName,
    "--delay-html-multi", stateFile.toString,
    "--without-html-single",
    "--without-tex",
    "--output", tmpOutDir.toString
  ]
  IO.println s!"[verso2shiroa] Running in {bookDir}: lake {String.intercalate " " args.toList}"
  let out ← IO.Process.output {
    cmd := "lake"
    args := args
    cwd := some bookDir
  }
  if out.exitCode != 0 then
    throw <| .userError s!"`lake exe {exeName}` failed (exit {out.exitCode}):\n{out.stdout}\n{out.stderr}"

end Verso2Shiroa
