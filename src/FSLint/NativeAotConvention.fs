/// What Native AOT cannot carry out. FSharp.Core's printf builds a formatter
/// per argument type at run time, which Native AOT cannot do for a value type,
/// and ILC's warnings about it name no call site of ours.
module B2R2.FSLint.NativeAotConvention

open System.Text.RegularExpressions
open FSharp.Compiler.Text
open FSharp.Compiler.Syntax
open Diagnostics

let private printfFunctions =
  set [ "sprintf"
        "printf"
        "printfn"
        "eprintf"
        "eprintfn"
        "fprintf"
        "fprintfn"
        "failwithf"
        "bprintf"
        "kprintf"
        "ksprintf"
        "kbprintf"
        "kfprintf" ]

/// A name of the printf family, wherever it stands: called, or handed on as a
/// value. Any one of them brings the whole of printf in. A function of the
/// project's own under such a name is reported too, as the name promises
/// printf behavior.
let checkIdent src (id: Ident) =
  if printfFunctions.Contains id.idText then
    $"Replace '{id.idText}' with an interpolated string for Native AOT"
    |> reportWarn src id.idRange
  else
    ()

/// A printf specifier ending the text before a hole: flags, width, precision,
/// and the letter.
let private trailingSpecifier = Regex @"%[-+0 ]*\d*(\.\d+)?[a-zA-Z]$"

/// The two specifiers that format without going through printf.
let private isPlainSpecifier spec = spec = "%s" || spec = "%d"

/// True when the '%' at the index is a '%%' escape's second half, which is the
/// case when an odd number of '%' run up to it.
let private isEscaped (text: string) index =
  let mutable count = 0
  let mutable i = index - 1
  while i >= 0 && text[i] = '%' do
    count <- count + 1
    i <- i - 1
  count % 2 = 1

/// The column of the '{' opening the hole whose expression starts at the
/// position, when it shares that expression's line.
let private braceColumn (line: string) (start: pos) =
  let mutable col = start.Column - 1
  while col >= 0 && line[col] = ' ' do
    col <- col - 1
  if col >= 0 && line[col] = '{' then Some col else None

let private checkHole (src: ISourceText) (expr: SynExpr) =
  let start = expr.Range.Start
  let line = src.GetLineString(start.Line - 1)
  match braceColumn line start with
  | Some brace ->
    let before = line.Substring(0, brace)
    let found = trailingSpecifier.Match before
    if found.Success
      && not (isEscaped before found.Index)
      && not (isPlainSpecifier found.Value)
    then
      let range =
        Range.mkRange expr.Range.FileName
          (Position.mkPos start.Line found.Index)
          (Position.mkPos start.Line brace)
      $"Replace '{found.Value}' with a .NET format in the hole for Native AOT"
      |> reportWarn src range
    else
      ()
  | None ->
    ()

/// A specifier written before a hole sends the whole string through printf.
/// Only a bare '%s' or '%d' is formatted without it.
let checkInterpolation src (parts: SynInterpolatedStringPart list) =
  for part in parts do
    match part with
    | SynInterpolatedStringPart.FillExpr(expr, _) -> checkHole src expr
    | SynInterpolatedStringPart.String _ -> ()

let rec private typeDefnsOf decls =
  decls
  |> List.collect (function
    | SynModuleDecl.Types(typeDefns, _) -> typeDefns
    | SynModuleDecl.NestedModule(decls = inner) -> typeDefnsOf inner
    | _ -> [])

let private isStructAttribute (attr: SynAttribute) =
  match List.tryLast attr.TypeName.LongIdent with
  | Some id -> id.idText = "Struct" || id.idText = "StructAttribute"
  | None -> false

let private hasStructAttribute (attrs: SynAttributeList list) =
  attrs
  |> List.exists (fun list -> List.exists isStructAttribute list.Attributes)

let private isToStringOverride = function
  | SynMemberDefn.Member(SynBinding(headPat = SynPat.LongIdent(longDotId = lid)
                                    trivia = trivia), _) ->
    let keyword = trivia.LeadingKeyword
    (keyword.IsOverride || keyword.IsDefault)
    && (List.last lid.LongIdent).idText = "ToString"
  | _ ->
    false

let private overridesToString members = List.exists isToStringOverride members

/// The names of the types given a ToString by an intrinsic extension.
let private extendedWithToString typeDefns =
  typeDefns
  |> List.choose (fun (SynTypeDefn(typeInfo = info
                                   typeRepr = repr
                                   members = members)) ->
    match repr with
    | SynTypeDefnRepr.ObjectModel(kind, _, _)
      when kind.IsAugmentation && overridesToString members ->
      List.tryLast info.LongIdent |> Option.map (fun id -> id.idText)
    | _ ->
      None)
  |> set

/// The name of a struct record or union that defines no ToString of its own.
let private bareStructName extended (SynTypeDefn(typeInfo = info
                                                 typeRepr = repr
                                                 members = members)) =
  let SynComponentInfo(attributes = attrs) = info
  match repr, List.tryLast info.LongIdent with
  | SynTypeDefnRepr.Simple((SynTypeDefnSimpleRepr.Union _
                          | SynTypeDefnSimpleRepr.Record _), _), Some id
    when hasStructAttribute attrs
      && not (overridesToString members)
      && not (Set.contains id.idText extended) ->
    Some id
  | _ ->
    None

/// A struct record or union is given a ToString that formats it with printf
/// '%+A', which throws under Native AOT for a value type. One that overrides
/// ToString, itself or in an intrinsic extension in the same file, is safe.
let checkStructToString src (modules: SynModuleOrNamespace list) =
  let typeDefns =
    modules
    |> List.collect (fun (SynModuleOrNamespace(decls = decls)) ->
      typeDefnsOf decls)
  let extended = extendedWithToString typeDefns
  for id in List.choose (bareStructName extended) typeDefns do
    $"Override ToString in struct '{id.idText}' for Native AOT"
    |> reportWarn src id.idRange
