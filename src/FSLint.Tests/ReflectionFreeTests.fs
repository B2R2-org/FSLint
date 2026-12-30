namespace B2R2.FSLint.Tests

open System.IO
open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FSLint

/// What `fslint_reflection_free` in an `.editorconfig` does to the Native AOT
/// rules, from the text of the file to the reports.
[<TestClass>]
type ReflectionFreeTests() =

  let structRecord = "\n[<Struct>]\ntype P = { X: int }\n"

  let structUnion = "\n[<Struct>]\ntype P =\n  | P of int\n"

  /// The settings read from a directory holding the given `.editorconfig`.
  let settingsOf (config: string) =
    let dir = Directory.CreateTempSubdirectory "fslint"
    try
      File.WriteAllText(Path.Combine(dir.FullName, ".editorconfig"), config)
      Configuration.getSettings dir.FullName
    finally
      dir.Delete true

  /// What the Native AOT rules said of the source under such a file.
  let messagesUnder config source =
    lintErrorsWith (settingsOf config) true source
    |> List.map (fun (e: LintError) -> e.Message)
    |> List.filter isAotReport

  let assertMessages (expected: string list) (actual: string list) =
    Assert.AreEqual<string list>(expected, actual)

  [<TestMethod>]
  [<DataRow("[*.fs]\nmax_line_length = 80\n")>]
  [<DataRow("[*.fs]\nfslint_reflection_free = false\n")>]
  [<DataRow("[*.fs]\nfslint_reflection_free = yes\n")>]
  [<DataRow("[*.fs]\nfslint_reflection_free =\n")>]
  [<DataRow("[*.md]\nfslint_reflection_free = true\n")>]
  [<DataRow("[*]\nfslint_reflection_free = true\n"
            + "[*.fs]\nfslint_reflection_free = yes\n")>]
  member _.``[ReflectionFree] Struct Is Reported Unless True``(config) =
    assertMessages [ structMsg "P" ] (messagesUnder config structRecord)
    assertMessages [ structMsg "P" ] (messagesUnder config structUnion)

  [<TestMethod>]
  [<DataRow("[*]\nfslint_reflection_free = true\n")>]
  [<DataRow("[*.fs]\nfslint_reflection_free = true\n")>]
  [<DataRow("[*.{fs,fsi,fsx}]\nfslint_reflection_free = True\n")>]
  member _.``[ReflectionFree] Struct Is Not Reported When True``(config) =
    assertMessages [] (messagesUnder config structRecord)
    assertMessages [] (messagesUnder config structUnion)

  /// The flag leaves printf as it is, so its rules hold regardless.
  [<TestMethod>]
  member _.``[ReflectionFree] Printf Is Reported When True``() =
    let config = "[*.fs]\nfslint_reflection_free = true\n"
    messagesUnder config "\nlet f n = sprintf \"%08x\" n\n"
    |> assertMessages [ printfMsg "sprintf" ]
    messagesUnder config "\nlet f n = $\"%08x{n}\"\n"
    |> assertMessages [ specifierMsg "%08x" ]

  [<TestMethod>]
  member _.``[ReflectionFree] Other Settings Are Kept``() =
    let config = "[*.fs]\nmax_line_length = 100\nfslint_reflection_free = true"
    Assert.AreEqual<int>(100, (settingsOf config).MaxLineLength)
