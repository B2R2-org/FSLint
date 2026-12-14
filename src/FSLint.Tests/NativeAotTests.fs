namespace B2R2.FSLint.Tests

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FSLint

[<TestClass>]
type NativeAotTests() =

  /// What the Native AOT rules said of the source, leaving out whatever the
  /// other rules found in it.
  let aotErrors source =
    lintErrors source
    |> List.filter (fun (e: LintError) -> e.Message.EndsWith "for Native AOT")

  let assertOne (expected: string) (line: int) (column: int) source =
    match aotErrors source with
    | [ error ] ->
      Assert.AreEqual<string>(expected, error.Message)
      Assert.AreEqual<int>(line, error.Range.StartLine)
      Assert.AreEqual<int>(column, error.Range.StartColumn)
    | errors ->
      Assert.Fail $"Expected one Native AOT report, got {errors.Length}"

  let assertNone source =
    Assert.AreEqual<int>(0, (aotErrors source).Length)

  let structMsg name = $"Override ToString in struct '{name}' for Native AOT"

  let printfMsg name =
    $"Replace '{name}' with an interpolated string for Native AOT"

  let specifierMsg spec =
    $"Replace '{spec}' with a .NET format in the hole for Native AOT"

  let badStructUnionTest =
    """
[<Struct>]
type BinaryID =
  private
  | BinaryID of Guid
"""

  let badStructRecordTest =
    """
[<Struct; NoComparison>]
type Span =
  { Start: int
    Length: int }
"""

  let badStructAttributeTest =
    """
[<StructAttribute>]
type Span =
  { Start: int }
"""

  let badQualifiedStructTest =
    """
[<Microsoft.FSharp.Core.Struct>]
type Span =
  { Start: int }
"""

  let badRecursiveGroupTest =
    """
type Node =
  { Value: int }

and [<Struct>] Edge =
  | Edge of int
"""

  /// A display attribute does not help: the generated ToString still goes
  /// through printf.
  let badStructuredFormatDisplayTest =
    """
[<Struct; StructuredFormatDisplay("SFD {F}")>]
type Field =
  { F: int }
"""

  let goodOverrideTest =
    """
[<Struct>]
type BinaryID =
  private
  | BinaryID of Guid
  override this.ToString() =
    let (BinaryID guid) = this
    guid.ToString()
"""

  let goodDefaultTest =
    """
[<Struct>]
type Span =
  { Start: int }
  default _.ToString() = "span"
"""

  let goodExtensionTest =
    """
[<Struct>]
type Span =
  { Start: int }

type Span with
  override this.ToString() = string this.Start
"""

  let goodStructClassTest =
    """
[<Struct>]
type Pair(a: int, b: int) =
  member _.A = a
"""

  let goodEnumTest =
    """
type Color =
  | Red = 0
  | Green = 1
"""

  let goodReferenceUnionTest =
    """
type Shape =
  | Circle of float
  | Square of float
"""

  let badSprintfTest =
    """
let qualify ns name = sprintf "%s.%s" ns name
"""

  let badFailwithfTest =
    """
let check size = failwithf "Invalid size %d" size
"""

  let badPrintfAsValueTest =
    """
let toHex bytes = Array.map (sprintf "%02x") bytes
"""

  let badQualifiedPrintfTest =
    """
let report f n = Printf.kprintf f "%d" n
"""

  let badSpecifierTest =
    """
let show addr = $"0x%08x{addr}"
"""

  let badWidthSpecifierTest =
    """
let show n = $"%5d{n}"
"""

  let badFlagSpecifierTest =
    """
let show s = $"%-6s{s}"
"""

  /// '%%' escapes one '%', so the third one opens a specifier.
  let badEscapedThenSpecifierTest =
    """
let show n = $"%%%x{n}"
"""

  let badSpecifierAfterHoleTest =
    """
let show a b = $"{a}%x{b}"
"""

  let badNestedModuleStructTest =
    """
module Inner =
  [<Struct>]
  type Span =
    { Start: int }
"""

  let badAttributeAfterTypeTest =
    """
type [<Struct>] Span =
  { Start: int }
"""

  let goodInterpolationTest =
    """
let show name addr count n =
  [ $"{name}"
    $"{addr:x16}"
    $"%s{name}"
    $"%d{count}"
    $"100%% of {n}"
    $"%%d{n}" ]
"""

  let goodFailwithTest =
    """
let check n = failwith $"bad {n}"
"""

  let goodStringFormatTest =
    """
let show n = String.Format("{0}", n)
"""

  [<TestMethod>]
  member _.``[NativeAot] Struct Without ToString Is Reported``() =
    assertOne (structMsg "BinaryID") 3 5 badStructUnionTest
    assertOne (structMsg "Span") 3 5 badStructRecordTest
    assertOne (structMsg "Span") 3 5 badStructAttributeTest
    assertOne (structMsg "Span") 3 5 badQualifiedStructTest
    assertOne (structMsg "Edge") 5 15 badRecursiveGroupTest
    assertOne (structMsg "Field") 3 5 badStructuredFormatDisplayTest
    assertOne (structMsg "Span") 4 7 badNestedModuleStructTest
    assertOne (structMsg "Span") 2 16 badAttributeAfterTypeTest

  [<TestMethod>]
  member _.``[NativeAot] Struct With ToString Is Not Reported``() =
    assertNone goodOverrideTest
    assertNone goodDefaultTest
    assertNone goodExtensionTest
    assertNone goodStructClassTest
    assertNone goodEnumTest
    assertNone goodReferenceUnionTest

  [<TestMethod>]
  member _.``[NativeAot] Printf Function Is Reported At Its Name``() =
    assertOne (printfMsg "sprintf") 2 22 badSprintfTest
    assertOne (printfMsg "failwithf") 2 17 badFailwithfTest
    assertOne (printfMsg "sprintf") 2 29 badPrintfAsValueTest
    assertOne (printfMsg "kprintf") 2 24 badQualifiedPrintfTest

  [<TestMethod>]
  member _.``[NativeAot] Printf Specifier In Interpolation Is Reported``() =
    assertOne (specifierMsg "%08x") 2 20 badSpecifierTest
    assertOne (specifierMsg "%5d") 2 15 badWidthSpecifierTest
    assertOne (specifierMsg "%-6s") 2 15 badFlagSpecifierTest
    assertOne (specifierMsg "%x") 2 17 badEscapedThenSpecifierTest
    assertOne (specifierMsg "%x") 2 20 badSpecifierAfterHoleTest

  [<TestMethod>]
  member _.``[NativeAot] Interpolation Without Printf Is Not Reported``() =
    assertNone goodInterpolationTest
    assertNone goodFailwithTest
    assertNone goodStringFormatTest

  /// Both rules hold outside strict mode too. `isStrict` is shared by every
  /// test, so this one runs apart from the parallel ones.
  [<TestMethod; DoNotParallelize>]
  member _.``[NativeAot] Rules Hold Outside Strict``() =
    isStrict <- false
    try
      for source in [ badSprintfTest
                      badFailwithfTest
                      badPrintfAsValueTest
                      badQualifiedPrintfTest
                      badSpecifierTest
                      badStructUnionTest
                      badStructRecordTest ] do
        let ex =
          Assert.ThrowsException<LintException>(fun () ->
            Program.linterForFs.Lint(FakeFsPath, source))
        match ex :> exn with
        | LintException msg -> StringAssert.EndsWith(msg, "for Native AOT")
        | _ -> Assert.Fail "Expected LintException"
    finally
      isStrict <- true
