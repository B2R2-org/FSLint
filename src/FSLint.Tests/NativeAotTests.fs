namespace B2R2.FSLint.Tests

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FSLint

[<TestClass>]
type NativeAotTests() =

  /// True for a report of the Native AOT rules. The specifier report does not
  /// name Native AOT, so it is told apart by its own opening words.
  let isAotReport (message: string) =
    message.Contains "Native AOT" || message.Contains "Format specifier '"

  /// What the Native AOT rules said of the source, leaving out whatever the
  /// other rules found in it.
  let aotErrors source =
    lintErrors source
    |> List.filter (fun (e: LintError) -> isAotReport e.Message)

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

  let structMsg name =
    $"Struct record or union '{name}' does not override ToString. "
    + "The ToString that F# generates formats the value with printf '%+A', "
    + "which throws under Native AOT for a value type; "
    + "define 'override this.ToString()'."

  let printfMsg name =
    $"'{name}' brings FSharp.Core's printf implementation in, "
    + "which Native AOT cannot fully support; "
    + "use an interpolated string, such as $\"0x{addr:x}\"."

  let specifierMsg spec =
    $"Format specifier '{spec}' in an interpolated string goes through "
    + "printf; use a .NET format in the hole instead, such as {addr:x}."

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

  /// Positions the other rules do not walk into still name printf.
  let badPrintfInHoleTest =
    "\nlet show n = $\"\"\"{sprintf \"%d\" n}\"\"\"\n"

  let badPrintfInMatchBangTest =
    """
let run x =
  async {
    match! x with
    | _ -> printfn "done"
  }
"""

  let badPrintfInAssertTest =
    """
let check s = assert (sprintf "%s" s = "")
"""

  let badPrintfInForBoundTest =
    """
let count n =
  for i = 0 to (sprintf "%d" n).Length do
    ignore i
"""

  let badPrintfInBaseCallTest =
    """
let make m =
  { new System.Exception(sprintf "%s" m) with
      override _.ToString() = m }
"""

  /// With two '$' a specifier takes two '%' and a hole opens with '{{'.
  let badExtendedSpecifierTest =
    "\nlet show addr = $$\"\"\"0x%%08x{{addr}}\"\"\"\n"

  let badTripleDollarSpecifierTest =
    "\nlet show n = $$$\"\"\"%%%x{{{n}}}\"\"\"\n"

  /// Past the '$' count, the leading '%' are text and the last ones make the
  /// specifier: `$$"""%%%x{{n}}"""` prints "%ff" for 255.
  let badLongRunTest =
    "\nlet show n = $$\"\"\"%%%x{{n}}\"\"\"\n"

  let badLongestRunTest =
    "\nlet show n = $$$\"\"\"%%%%%x{{{n}}}\"\"\"\n"

  /// A run short of the '$' count is text, and so is a single brace.
  let goodExtendedTest =
    "\nlet show n =\n"
    + "  [ $$\"\"\"%x{{n}}\"\"\"\n"
    + "    $$\"\"\"%%d{{n}}\"\"\"\n"
    + "    $$$\"\"\"%%x{{{n}}}\"\"\"\n"
    + "    $$\"\"\"{n} 100% {{n}}\"\"\" ]\n"

  let badHoleOnNextLineTest =
    "\nlet show n =\n  $\"\"\"%x{\n      n}\"\"\"\n"

  let badCommentInHoleTest =
    """
let show n = $"%x{(* c *) n}"
"""

  /// 'nameof' is settled at compile time and brings nothing in.
  let goodNameofTest =
    """
let names = [ nameof sprintf; nameof (printfn) ]
"""

  /// A literal of one element a row nests as deep as it has rows, as B2R2's
  /// instruction tables do. The walk reaches its last element all the same.
  let deepRows = 20000

  let badDeepArrayTest =
    "\nlet xs =\n  [|\n"
    + String.replicate deepRows "    \"a\"\n"
    + "    sprintf \"%d\" 1\n  |]\n"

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
  member _.``[NativeAot] Printf Is Reported Where Other Rules Do Not Walk``() =
    assertOne (printfMsg "sprintf") 2 18 badPrintfInHoleTest
    assertOne (printfMsg "printfn") 5 11 badPrintfInMatchBangTest
    assertOne (printfMsg "sprintf") 2 22 badPrintfInAssertTest
    assertOne (printfMsg "sprintf") 3 16 badPrintfInForBoundTest
    assertOne (printfMsg "sprintf") 3 25 badPrintfInBaseCallTest

  /// The full text of each report, written out once.
  [<TestMethod>]
  member _.``[NativeAot] Report Texts``() =
    "Struct record or union 'BinaryID' does not override ToString. The "
    + "ToString that F# generates formats the value with printf '%+A', which "
    + "throws under Native AOT for a value type; define "
    + "'override this.ToString()'."
    |> fun text -> assertOne text 3 5 badStructUnionTest
    "'sprintf' brings FSharp.Core's printf implementation in, which Native "
    + "AOT cannot fully support; use an interpolated string, such as "
    + "$\"0x{addr:x}\"."
    |> fun text -> assertOne text 2 22 badSprintfTest
    "Format specifier '%08x' in an interpolated string goes through printf; "
    + "use a .NET format in the hole instead, such as {addr:x}."
    |> fun text -> assertOne text 2 20 badSpecifierTest

  [<TestMethod>]
  member _.``[NativeAot] Printf Specifier In Interpolation Is Reported``() =
    assertOne (specifierMsg "%08x") 2 20 badSpecifierTest
    assertOne (specifierMsg "%5d") 2 15 badWidthSpecifierTest
    assertOne (specifierMsg "%-6s") 2 15 badFlagSpecifierTest
    assertOne (specifierMsg "%x") 2 17 badEscapedThenSpecifierTest
    assertOne (specifierMsg "%x") 2 20 badSpecifierAfterHoleTest

  [<TestMethod>]
  member _.``[NativeAot] Specifier Is Found Whatever Opens The Hole``() =
    assertOne (specifierMsg "%%08x") 2 23 badExtendedSpecifierTest
    assertOne (specifierMsg "%%%x") 2 19 badTripleDollarSpecifierTest
    assertOne (specifierMsg "%%x") 2 19 badLongRunTest
    assertOne (specifierMsg "%%%x") 2 21 badLongestRunTest
    assertOne (specifierMsg "%x") 3 6 badHoleOnNextLineTest
    assertOne (specifierMsg "%x") 2 15 badCommentInHoleTest
    assertNone goodExtendedTest

  [<TestMethod>]
  member _.``[NativeAot] Interpolation Without Printf Is Not Reported``() =
    assertNone goodInterpolationTest
    assertNone goodFailwithTest
    assertNone goodStringFormatTest
    assertNone goodNameofTest

  [<TestMethod>]
  member _.``[NativeAot] Walk Survives A Deeply Nested Literal``() =
    assertOne (printfMsg "sprintf") (deepRows + 4) 4 badDeepArrayTest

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
        | LintException msg -> Assert.IsTrue(isAotReport msg, msg)
        | _ -> Assert.Fail "Expected LintException"
    finally
      isStrict <- true
