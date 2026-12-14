namespace B2R2.FSLint.Tests

open Microsoft.VisualStudio.TestTools.UnitTesting

[<TestClass>]
type TryWithTests() =

  [<TestMethod>]
  member _.``[TryWith] Single case without bar - good``() =
    "let test () =\n" +
    "  Console.WriteLine \"start\"\n" +
    "  try riskyOp () with ex -> Console.WriteLine \"error\"\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Single specific exception without bar - good``() =
    "let test () =\n" +
    "  Console.WriteLine \"start\"\n" +
    "  try riskyOp () with :? System.IO.IOException as ex -> " +
    "Console.WriteLine \"IO\"\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Single wildcard without bar - good``() =
    "let test () =\n" +
    "  Console.WriteLine \"start\"\n" +
    "  try riskyOp () with _ -> Console.WriteLine \"error\"\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Multiple cases with bars - good``() =
    "let test () =\n" +
    "  try\n" +
    "    riskyOp ()\n" +
    "  with\n" +
    "  | System.IO.IOException as ex -> Console.WriteLine \"IO\"\n" +
    "  | System.TimeoutException as ex -> Console.WriteLine \"Timeout\"\n" +
    "  | _ -> Console.WriteLine \"Other\"\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Two cases with bars - good``() =
    "let test () =\n" +
    "  try\n" +
    "    riskyOp ()\n" +
    "  with\n" +
    "  | :? System.IO.IOException -> Console.WriteLine \"IO\"\n" +
    "  | _ -> Console.WriteLine \"Other\"\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Error - single case with bar``() =
    "let test () =\n" +
    "  try\n" +
    "    riskyOp ()\n" +
    "  with | ex ->\n" +
    "    Console.WriteLine \"error\"\n"
    |> lintAssert

  [<TestMethod>]
  member _.``[TryWith] Error - single specific exception with bar``() =
    "let test () =\n" +
    "  try\n" +
    "    riskyOp ()\n" +
    "  with\n" +
    "  | :? System.IO.IOException as ex ->\n" +
    "    Console.WriteLine \"IO error\"\n"
    |> lintAssert

  [<TestMethod>]
  member _.``[TryWith] Error - single wildcard with bar``() =
    "let test () =\n" +
    "  try\n" +
    "    riskyOp ()\n" +
    "  with | _ ->\n" +
    "    Console.WriteLine \"error\"\n"
    |> lintAssert

  [<TestMethod>]
  member _.``[TryWith] Nested try-with - good``() =
    "let test () =\n" +
    "  try\n" +
    "    try inner () with ex1 -> ()\n" +
    "  with ex2 ->\n" +
    "    cleanup ()\n" +
    "    report ()\n"
    |> lint

  [<TestMethod>]
  member _.``[TryWith] Try-with in expression - good``() =
    "let x = try compute () with ex -> 0\n" |> lint