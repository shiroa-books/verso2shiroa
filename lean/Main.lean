import Verso2Shiroa

open Verso2Shiroa

private def printUsage : IO Unit := do
  IO.println "verso2shiroa - Convert Lean 4 Verso (VersoManual) projects to Shiroa Typst books"
  IO.println ""
  IO.println "Usage:"
  IO.println "  verso2shiroa convert <book-dir> -o <output-dir> [--depth N] [--exe NAME] [--keep-state FILE] [--repository URL] [--title TITLE]"
  IO.println "  verso2shiroa from-state <state.json> -o <output-dir> [--depth N] [--static DIR] [--repository URL] [--title TITLE]"

private structure CliOpts where
  outputDir? : Option System.FilePath := none
  exeName? : Option String := none
  keepState? : Option System.FilePath := none
  staticDir? : Option System.FilePath := none
  splitDepth : Nat := 2
  repository? : Option String := none
  title? : Option String := none
  positionals : Array String := #[]

private partial def parseOpts (args : List String) (opts : CliOpts := {}) : Except String CliOpts :=
  match args with
  | [] => .ok opts
  | "-o" :: v :: rest | "--output" :: v :: rest =>
    parseOpts rest { opts with outputDir? := some v }
  | "--exe" :: v :: rest =>
    parseOpts rest { opts with exeName? := some v }
  | "--keep-state" :: v :: rest =>
    parseOpts rest { opts with keepState? := some v }
  | "--static" :: v :: rest =>
    parseOpts rest { opts with staticDir? := some v }
  | "--depth" :: nStr :: rest =>
    match nStr.toNat? with
    | some n => parseOpts rest { opts with splitDepth := n }
    | none => .error s!"Invalid --depth value: {nStr}"
  | "--repository" :: v :: rest =>
    parseOpts rest { opts with repository? := some v }
  | "--title" :: v :: rest =>
    parseOpts rest { opts with title? := some v }
  | arg :: rest =>
    if arg.startsWith "-" then
      .error s!"Unknown option: {arg}"
    else
      parseOpts rest { opts with positionals := opts.positionals.push arg }

def main (args : List String) : IO UInt32 := do
  if args.isEmpty || args.contains "-h" || args.contains "--help" then
    printUsage
    return 0

  let subcmd :: rest := args | unreachable!
  match parseOpts rest with
  | .error err =>
    IO.eprintln s!"Error: {err}"
    printUsage
    return 1
  | .ok opts =>
    let some outputDir := opts.outputDir?
      | IO.eprintln "Error: Missing required -o / --output <output-dir>"
        return 1
    let some (inputArg : String) := opts.positionals[0]?
      | IO.eprintln "Error: Missing positional input path"
        return 1

    if subcmd == "from-state" then
      let doc ← loadStateResilient inputArg
      exportShiroaProject {
        outputDir := outputDir
        splitDepth := opts.splitDepth
        repository? := opts.repository?
        titleOverride? := opts.title?
        staticDir? := opts.staticDir?
      } doc
      return 0
    else if subcmd == "convert" then
      let bookDir : System.FilePath := inputArg
      let exeName ← match opts.exeName? with
        | some e => pure e
        | none =>
          match ← detectLakeExe bookDir with
          | some e => pure e
          | none => throw <| .userError s!"Could not detect `lean_exe` in {bookDir}; pass --exe <name>."
      let stateFile := opts.keepState?.getD (outputDir / ".verso-state.json")
      let tmpOut := outputDir / ".verso-tmp"
      IO.FS.createDirAll outputDir
      if let some p := stateFile.parent then
        IO.FS.createDirAll p
      let absStateFile ← IO.FS.realPath (stateFile.parent.getD ".")
      let absStatePath := absStateFile / (stateFile.fileName.getD "verso-state.json")
      let absOutDir ← IO.FS.realPath outputDir
      let absTmpOut := absOutDir / ".verso-tmp"
      runVersoDelayState bookDir exeName absStatePath absTmpOut
      let doc ← loadStateResilient absStatePath
      let staticCandidate := bookDir / "static"
      let staticDir? := if ← staticCandidate.isDir then some staticCandidate else none
      exportShiroaProject {
        outputDir := outputDir
        splitDepth := opts.splitDepth
        repository? := opts.repository?
        titleOverride? := opts.title?
        staticDir? := staticDir?
      } doc
      if ← absTmpOut.isDir then
        IO.FS.removeDirAll absTmpOut
      return 0
    else
      IO.eprintln s!"Error: Unknown subcommand '{subcmd}'"
      printUsage
      return 1
