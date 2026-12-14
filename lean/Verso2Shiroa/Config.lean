namespace Verso2Shiroa

/-- Configuration for exporting a Verso `Manual` document to a Shiroa Typst book project. -/
structure ExportConfig where
  outputDir : System.FilePath
  /-- How many levels of `Part` to split into separate `.typ` chapter files (1 = one file per top-level chapter). -/
  splitDepth : Nat := 2
  /-- Optional source repository URL for `#book-meta`. -/
  repository? : Option String := none
  /-- Optional book title override. -/
  titleOverride? : Option String := none
  /-- Optional static assets directory to copy into `assets/`. -/
  staticDir? : Option System.FilePath := none
  deriving Repr, Inhabited

end Verso2Shiroa
