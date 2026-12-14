namespace B2R2.FSLint.Tests

open Microsoft.VisualStudio.TestTools.UnitTesting
open B2R2.FSLint

/// The Native AOT rules over many shapes of code, one row each.
[<TestClass>]
type NativeAotCoverageTests() =

  /// The text before a hole, as the compiler reads it with n '$': where the
  /// printf specifier starts, and the specifier. -1 means there is none.
  [<TestMethod>]
  [<DataRow(1, "%x", 0, "%x")>]
  [<DataRow(1, "0x%08x", 2, "%08x")>]
  [<DataRow(1, "%%x", -1, "")>]
  [<DataRow(1, "%%%x", 2, "%x")>]
  [<DataRow(1, "%%%%x", -1, "")>]
  [<DataRow(1, "%%%%%x", 4, "%x")>]
  [<DataRow(1, "%s", -1, "")>]
  [<DataRow(1, "%d", -1, "")>]
  [<DataRow(1, "%5d", 0, "%5d")>]
  [<DataRow(1, "%-6s", 0, "%-6s")>]
  [<DataRow(1, "%+d", 0, "%+d")>]
  [<DataRow(1, "%.2f", 0, "%.2f")>]
  [<DataRow(1, "100% x", 3, "% x")>]
  [<DataRow(1, "%A", 0, "%A")>]
  [<DataRow(1, "", -1, "")>]
  [<DataRow(1, "abc", -1, "")>]
  [<DataRow(1, "x%", -1, "")>]
  [<DataRow(1, "%x ", -1, "")>]
  [<DataRow(2, "%x", -1, "")>]
  [<DataRow(2, "%%x", 0, "%%x")>]
  [<DataRow(2, "%%%x", 1, "%%x")>]
  [<DataRow(2, "0x%%08x", 2, "%%08x")>]
  [<DataRow(2, "%%d", -1, "")>]
  [<DataRow(2, "%%s", -1, "")>]
  [<DataRow(3, "%%x", -1, "")>]
  [<DataRow(3, "%%%x", 0, "%%%x")>]
  [<DataRow(3, "%%%%x", 1, "%%%x")>]
  [<DataRow(3, "%%%%%x", 2, "%%%x")>]
  member _.``[NativeAot] Specifier Before A Hole``(n, text, at, spec) =
    let expected = if at < 0 then None else Some(at, spec)
    Assert.AreEqual(expected, NativeAotConvention.printfSpecifier n text)

  [<TestMethod>]
  [<DataRow("sprintf")>]
  [<DataRow("printf")>]
  [<DataRow("printfn")>]
  [<DataRow("eprintf")>]
  [<DataRow("eprintfn")>]
  [<DataRow("fprintf")>]
  [<DataRow("fprintfn")>]
  [<DataRow("failwithf")>]
  [<DataRow("bprintf")>]
  [<DataRow("kprintf")>]
  [<DataRow("ksprintf")>]
  [<DataRow("kbprintf")>]
  [<DataRow("kfprintf")>]
  member _.``[NativeAot] Every Printf Name Is Reported``(name: string) =
    assertOne (printfMsg name) 2 10 $"\nlet f x = {name} x\n"

  [<TestMethod>]
  [<DataRow("\ntype C() =\n  member _.Show fmt = sprintf fmt\n",
            "sprintf", 3, 22)>]
  [<DataRow("\ntype C() =\n  member _.P with get () = sprintf fmt\n",
            "sprintf", 3, 27)>]
  [<DataRow("\ntype C() =\n  let s = sprintf fmt\n  member _.S = s\n",
            "sprintf", 3, 10)>]
  [<DataRow("\ntype C() =\n  member val P = sprintf fmt with get\n",
            "sprintf", 3, 17)>]
  [<DataRow("\ntype C =\n  static member S g = fprintfn g\n",
            "fprintfn", 3, 22)>]
  [<DataRow("\ntype System.String with\n  member s.Show = sprintf s\n",
            "sprintf", 3, 18)>]
  [<DataRow("\nmodule M =\n  let f g = kprintf id g\n", "kprintf", 3, 12)>]
  [<DataRow("\nlet f = fun fmt -> sprintf fmt\n", "sprintf", 2, 19)>]
  [<DataRow("\nlet f fmt = fmt |> sprintf\n", "sprintf", 2, 19)>]
  [<DataRow("\nlet f xs = [ for x in xs -> sprintf x ]\n", "sprintf", 2, 28)>]
  [<DataRow("\nlet f g = seq { yield sprintf g }\n", "sprintf", 2, 22)>]
  [<DataRow("\nlet f g = (1, sprintf g)\n", "sprintf", 2, 14)>]
  [<DataRow("\nlet f g = (sprintf g).Length\n", "sprintf", 2, 11)>]
  [<DataRow("\nlet f g = if sprintf g = g then 1 else 0\n", "sprintf", 2, 13)>]
  [<DataRow("\nlet f g = lazy (sprintf g)\n", "sprintf", 2, 16)>]
  [<DataRow("\nlet f g = { Name = sprintf g }\n", "sprintf", 2, 19)>]
  [<DataRow("\nlet f g = {| Name = sprintf g |}\n", "sprintf", 2, 20)>]
  [<DataRow("\nlet f g = <@ sprintf g @>\n", "sprintf", 2, 13)>]
  [<DataRow("\nlet f g =\n  try g ()\n  with _ -> failwithf g\n",
            "failwithf", 4, 12)>]
  [<DataRow("\nlet f g =\n  try g ()\n  finally printfn g\n",
            "printfn", 4, 10)>]
  [<DataRow("\nlet f g =\n  while g () do printf g\n", "printf", 3, 16)>]
  [<DataRow("\nlet f g =\n  use d = eprintfn g\n  ()\n", "eprintfn", 3, 10)>]
  [<DataRow("\nlet f g =\n  match g with\n"
            + "  | x when sprintf x = x -> 1\n  | _ -> 0\n",
            "sprintf", 4, 11)>]
  [<DataRow("\nlet f g =\n  async {\n    let! x = g\n"
            + "    return sprintf x\n  }\n",
            "sprintf", 5, 11)>]
  [<DataRow("\nlet f g =\n  { new System.Object() with\n"
            + "      override _.ToString() = sprintf g }\n",
            "sprintf", 4, 30)>]
  [<DataRow("\nexception E of string with\n"
            + "  override this.Message = sprintf this.Data0\n",
            "sprintf", 3, 26)>]
  [<DataRow("\ntype C() =\n  interface System.IFormattable with\n"
            + "    member _.ToString(f, _) = sprintf f\n",
            "sprintf", 4, 30)>]
  member _.``[NativeAot] Printf Anywhere``(src, name: string, line, col) =
    assertOne (printfMsg name) line col src

  [<TestMethod>]
  [<DataRow("x")>]
  [<DataRow("X")>]
  [<DataRow("o")>]
  [<DataRow("e")>]
  [<DataRow("E")>]
  [<DataRow("f")>]
  [<DataRow("F")>]
  [<DataRow("g")>]
  [<DataRow("G")>]
  [<DataRow("c")>]
  [<DataRow("b")>]
  [<DataRow("i")>]
  [<DataRow("u")>]
  [<DataRow("B")>]
  [<DataRow("M")>]
  [<DataRow("O")>]
  [<DataRow("A")>]
  member _.``[NativeAot] Specifier Other Than s Or d``(letter: string) =
    let source = "\nlet f v = $\"%" + letter + "{v}\"\n"
    assertOne (specifierMsg ("%" + letter)) 2 12 source

  [<TestMethod>]
  [<DataRow("\nlet f v = $\"%s{v}\"\n")>]
  [<DataRow("\nlet f v = $\"%d{v}\"\n")>]
  [<DataRow("\nlet f v = $\"{v:x}\"\n")>]
  [<DataRow("\nlet f v = $\"{v,8}\"\n")>]
  [<DataRow("\nlet f v = $\"{v}%\"\n")>]
  [<DataRow("\nlet f v = $\"100%% {v}\"\n")>]
  [<DataRow("\nlet f v = $\"%%x{v}\"\n")>]
  [<DataRow("\nlet f v = @$\"{v}\"\n")>]
  [<DataRow("\nlet f () = \"%x\"\n")>]
  [<DataRow("\nlet f v = failwith $\"bad {v}\"\n")>]
  member _.``[NativeAot] Format Without Printf Is Silent``(source: string) =
    assertNone source

  [<TestMethod>]
  [<DataRow("\n[<NoEquality; NoComparison; Struct>]\ntype P =\n  | P of int\n",
            3, 5)>]
  [<DataRow("\n[<Struct>]\n[<NoComparison>]\ntype P = { X: int }\n", 4, 5)>]
  [<DataRow("\nnamespace N\n\n[<Struct>]\ntype P = { X: int }\n", 5, 5)>]
  [<DataRow("\n[<Struct>]\ntype private P = { X: int }\n", 3, 13)>]
  [<DataRow("\n[<Struct>]\ntype P<'T> = { X: 'T }\n", 3, 5)>]
  [<DataRow("\n[<Struct>]\ntype P =\n  { X: int }\n"
            + "  member p.Show() = string p.X\n",
            3, 5)>]
  member _.``[NativeAot] Struct Shape Is Reported``(source, line, column) =
    assertOne (structMsg "P") line column source

  [<TestMethod>]
  [<DataRow("\ntype P = { X: int }\n")>]
  [<DataRow("\ntype P =\n  | A\n  | B of int\n")>]
  [<DataRow("\n[<Struct>]\ntype P =\n  val X: int\n")>]
  [<DataRow("\n[<Struct>]\ntype P =\n  { X: int }\n"
            + "  override p.ToString () = string p.X\n")>]
  member _.``[NativeAot] Struct Shape Is Not Reported``(source: string) =
    assertNone source

  /// Neither rule speaks outside strict mode, wherever the code stands.
  [<TestMethod; DoNotParallelize>]
  [<DataRow("\nlet f x = printfn x\n")>]
  [<DataRow("\nlet f g = <@ sprintf g @>\n")>]
  [<DataRow("\nlet f v = $\"%b{v}\"\n")>]
  [<DataRow("\nlet f v = $$\"\"\"%%x{{v}}\"\"\"\n")>]
  [<DataRow("\n[<Struct>]\ntype P = { X: int }\n")>]
  member _.``[NativeAot] Silent Outside Strict``(source: string) =
    try
      Assert.IsTrue(List.isEmpty (aotErrorsAs false source))
    finally
      isStrict <- true
