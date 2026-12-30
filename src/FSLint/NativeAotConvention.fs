/// What Native AOT cannot carry out. FSharp.Core's printf builds a formatter
/// per argument type at run time, which Native AOT cannot do for a value type,
/// and ILC's warnings about it name no call site of ours.
module B2R2.FSLint.NativeAotConvention

open System
open System.Collections.Generic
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

let private printfMessage name =
  $"'{name}' brings FSharp.Core's printf implementation in, "
  + "which Native AOT cannot fully support; "
  + "use an interpolated string, such as $\"0x{addr:x}\"."

let private specifierMessage spec =
  $"Format specifier '{spec}' in an interpolated string goes through "
  + "printf; use a .NET format in the hole instead, such as {addr:x}."

let private structMessage name =
  $"Struct record or union '{name}' does not override ToString. "
  + "The ToString that F# generates formats the value with printf '%+A', "
  + "which throws under Native AOT for a value type; "
  + "define 'override this.ToString()'."

/// A name of the printf family: called, or handed on as a value. Any one of
/// them brings the whole of printf in. A function of the project's own under
/// such a name is reported too, as the name promises printf behavior.
let private checkIdent src (id: Ident) =
  if printfFunctions.Contains id.idText then
    printfMessage id.idText |> reportWarn src id.idRange
  else
    ()

/// A printf specifier ending the text before a hole: the run of '%', then
/// flags, width, precision, and the letter.
let private trailingSpecifier = Regex @"(%+)([-+0 ]*\d*(?:\.\d+)?[a-zA-Z])$"

/// How many '$' open the interpolated string. A specifier takes that many '%',
/// and a hole opens with that many '{'.
let private dollarCount (src: ISourceText) (range: range) =
  src.GetLineString(range.StartLine - 1).Substring(range.StartColumn)
  |> Seq.takeWhile (fun c -> c = '$' || c = '@')
  |> Seq.filter (fun c -> c = '$')
  |> Seq.length

/// Where a run of '%' ends in a specifier, and the specifier as written, as
/// the compiler reads it. With one '$', '%%' is an escape, so an odd run ends
/// in one. With N '$', a run shorter than N is text, and a longer one ends in
/// a specifier of the last N, the '%' before them being text; a run of 2N or
/// more does not compile.
let private specifierStart dollars (found: Match) =
  let run = found.Groups[1].Length
  if dollars = 1 && run % 2 = 1 then Some(found.Index + run - 1)
  elif dollars > 1 && run >= dollars then Some(found.Index + run - dollars)
  else None

/// The text of a string part on the row its hole opens on, up to the braces.
/// The part's range ends just past them, wherever the hole's expression
/// starts and whatever stands before it.
let private textBeforeHole (src: ISourceText) dollars (part: range) =
  let line = src.GetLineString(part.EndLine - 1)
  let first = if part.StartLine = part.EndLine then part.StartColumn else 0
  let braces = part.EndColumn - dollars
  if braces >= first && line.Substring(braces, dollars) = String('{', dollars)
  then Some(first, line.Substring(first, braces - first))
  else None

/// The specifier ending the text before a hole, when it sends the string
/// through printf: where it starts in the text, and the specifier as written.
/// Only a bare '%s' or '%d' is formatted without printf.
let printfSpecifier dollars (text: string) =
  let found = trailingSpecifier.Match text
  let letter = found.Groups[2].Value
  match specifierStart dollars found with
  | Some start when found.Success && letter <> "s" && letter <> "d" ->
    Some(start, text.Substring start)
  | _ ->
    None

let private checkTextBeforeHole src dollars (part: range) =
  match textBeforeHole src dollars part with
  | Some(first, text) ->
    match printfSpecifier dollars text with
    | Some(start, spec) ->
      let line = part.EndLine
      let range =
        Range.mkRange part.FileName
          (Position.mkPos line (first + start))
          (Position.mkPos line (first + text.Length))
      specifierMessage spec |> reportWarn src range
    | None ->
      ()
  | None ->
    ()

/// Each string part followed by a hole: the text before the hole.
let private checkSpecifiers src (range: range) parts =
  let dollars = dollarCount src range
  parts
  |> List.pairwise
  |> List.iter (function
    | SynInterpolatedStringPart.String(_, part),
      SynInterpolatedStringPart.FillExpr _ ->
      checkTextBeforeHole src dollars part
    | _ ->
      ())

let private bindingExpr (SynBinding(expr = expr)) = expr

let private clauseExprs (SynMatchClause(whenExpr = whenExpr
                                        resultExpr = resultExpr)) =
  Option.toList whenExpr @ [ resultExpr ]

let private fillExprs parts =
  parts
  |> List.choose (function
    | SynInterpolatedStringPart.FillExpr(expr, _) -> Some expr
    | SynInterpolatedStringPart.String _ -> None)

/// The expressions a member holds.
let rec private memberExprs = function
  | SynMemberDefn.Member(binding, _) ->
    [ bindingExpr binding ]
  | SynMemberDefn.GetSetMember(get, set, _, _) ->
    Option.toList get @ Option.toList set |> List.map bindingExpr
  | SynMemberDefn.LetBindings(bindings = bindings) ->
    List.map bindingExpr bindings
  | SynMemberDefn.AutoProperty(synExpr = expr)
  | SynMemberDefn.ImplicitInherit(inheritArgs = expr) ->
    [ expr ]
  | SynMemberDefn.Interface(members = Some members) ->
    List.collect memberExprs members
  | _ ->
    []

let private interfaceImplExprs (SynInterfaceImpl(bindings = bindings
                                                 members = members)) =
  List.map bindingExpr bindings @ List.collect memberExprs members

let private recordFieldExprs fields =
  fields
  |> List.choose (function
    | SynExprRecordFieldOrSpread.Field(SynExprRecordField(expr = expr), _) ->
      expr
    | SynExprRecordFieldOrSpread.Spread(SynExprSpread(expr = expr), _) ->
      Some expr)

let private anonFieldExprs fields =
  fields
  |> List.map (function
    | SynExprAnonRecordFieldOrSpread.Field(SynExprAnonRecordField(expr = e), _)
    | SynExprAnonRecordFieldOrSpread.Spread(SynExprSpread(expr = e), _) -> e)

/// The children of an expression that holds exactly one.
let private onlyChild = function
  | SynExpr.Paren(expr = e)
  | SynExpr.Typed(expr = e)
  | SynExpr.Do(expr = e)
  | SynExpr.DoBang(expr = e)
  | SynExpr.Assert(expr = e)
  | SynExpr.Lazy(expr = e)
  | SynExpr.Fixed(expr = e)
  | SynExpr.ArrayOrListComputed(expr = e)
  | SynExpr.ComputationExpr(expr = e)
  | SynExpr.IndexFromEnd(expr = e)
  | SynExpr.InferredUpcast(expr = e)
  | SynExpr.InferredDowncast(expr = e)
  | SynExpr.Upcast(expr = e)
  | SynExpr.Downcast(expr = e)
  | SynExpr.TypeTest(expr = e)
  | SynExpr.AddressOf(expr = e)
  | SynExpr.TraitCall(argExpr = e)
  | SynExpr.YieldOrReturn(expr = e)
  | SynExpr.YieldOrReturnFrom(expr = e)
  | SynExpr.New(expr = e)
  | SynExpr.TypeApp(expr = e)
  | SynExpr.DotGet(expr = e)
  | SynExpr.DotLambda(expr = e)
  | SynExpr.LongIdentSet(expr = e)
  | SynExpr.Lambda(body = e)
  | SynExpr.DebugPoint(innerExpr = e)
  | SynExpr.FromParseError(expr = e)
  | SynExpr.DiscardAfterMissingQualificationAfterDot(expr = e) -> Some e
  | _ -> None

/// The children of an expression that holds two or more, in no structure of
/// their own.
let private severalChildren = function
  | SynExpr.App(funcExpr = a; argExpr = b)
  | SynExpr.Sequential(expr1 = a; expr2 = b)
  | SynExpr.While(whileExpr = a; doExpr = b)
  | SynExpr.WhileBang(whileExpr = a; doExpr = b)
  | SynExpr.ForEach(enumExpr = a; bodyExpr = b)
  | SynExpr.DotSet(targetExpr = a; rhsExpr = b)
  | SynExpr.Set(targetExpr = a; rhsExpr = b)
  | SynExpr.DotIndexedGet(objectExpr = a; indexArgs = b)
  | SynExpr.NamedIndexedPropertySet(expr1 = a; expr2 = b)
  | SynExpr.JoinIn(lhsExpr = a; rhsExpr = b)
  | SynExpr.TryFinally(tryExpr = a; finallyExpr = b)
  | SynExpr.Quote(operator = a; quotedExpr = b)
  | SynExpr.Dynamic(funcExpr = a; argExpr = b)
  (* Its third part is the first two again, joined as one sequence. *)
  | SynExpr.SequentialOrImplicitYield(expr1 = a; expr2 = b) ->
    [ a; b ]
  | SynExpr.For(identBody = a; toBody = b; doBody = c)
  | SynExpr.DotIndexedSet(objectExpr = a; indexArgs = b; valueExpr = c)
  | SynExpr.DotNamedIndexedPropertySet(targetExpr = a
                                       argExpr = b
                                       rhsExpr = c) ->
    [ a; b; c ]
  | SynExpr.IfThenElse(ifExpr = a; thenExpr = b; elseExpr = c) ->
    a :: b :: Option.toList c
  | SynExpr.IndexRange(expr1 = a; expr2 = b) ->
    Option.toList a @ Option.toList b
  | SynExpr.Tuple(exprs = exprs)
  | SynExpr.ArrayOrList(exprs = exprs) ->
    exprs
  | _ ->
    []

/// The children of an expression that holds bindings, clauses or fields.
let private structuredChildren = function
  | SynExpr.LetOrUse letOrUse ->
    List.map bindingExpr letOrUse.Bindings @ [ letOrUse.Body ]
  | SynExpr.Match(expr = expr; clauses = clauses)
  | SynExpr.MatchBang(expr = expr; clauses = clauses)
  | SynExpr.TryWith(tryExpr = expr; withCases = clauses) ->
    expr :: List.collect clauseExprs clauses
  | SynExpr.MatchLambda(matchClauses = clauses) ->
    List.collect clauseExprs clauses
  | SynExpr.ObjExpr(argOptions = args
                    bindings = bindings
                    members = members
                    extraImpls = impls) ->
    (args |> Option.map fst |> Option.toList)
    @ List.map bindingExpr bindings
    @ List.collect memberExprs members
    @ List.collect interfaceImplExprs impls
  | SynExpr.Record(baseInfo = baseInfo
                   copyInfo = copy
                   recordFields = fields) ->
    (baseInfo |> Option.map (fun (_, e, _, _, _) -> e) |> Option.toList)
    @ (copy |> Option.map fst |> Option.toList)
    @ recordFieldExprs fields
  | SynExpr.AnonRecd(copyInfo = copy; recordFields = fields) ->
    (copy |> Option.map fst |> Option.toList) @ anonFieldExprs fields
  | SynExpr.InterpolatedString(contents = parts) ->
    fillExprs parts
  | expr ->
    match onlyChild expr with
    | Some child -> [ child ]
    | None -> severalChildren expr

let private checkNode src = function
  | SynExpr.Ident id ->
    checkIdent src id
  | SynExpr.LongIdent(longDotId = lid) ->
    List.tryLast lid.LongIdent |> Option.iter (checkIdent src)
  | SynExpr.InterpolatedString(contents = parts; range = range) ->
    checkSpecifiers src range parts
  | _ ->
    ()

/// Every expression under this one, the rules above it walking only some of
/// them: a name of the printf family is reported wherever it stands. The walk
/// keeps its own stack rather than the call stack: a literal of one element a
/// row nests as deep as it has rows, and B2R2's tables run to thousands.
let private checkPrintfIn src root =
  let pending = Stack<SynExpr>()
  pending.Push root
  while pending.Count > 0 do
    match pending.Pop() with
    | SynExpr.App(funcExpr = SynExpr.Ident id) when id.idText = "nameof" ->
      () (* settled at compile time: what it names is not used *)
    | expr ->
      checkNode src expr
      for child in List.rev (structuredChildren expr) do pending.Push child

let rec private declExprs = function
  | SynModuleDecl.Let(bindings = bindings) ->
    List.map bindingExpr bindings
  | SynModuleDecl.Expr(expr = expr) ->
    [ expr ]
  | SynModuleDecl.Types(typeDefns, _) ->
    typeDefns
    |> List.collect (fun (SynTypeDefn(typeRepr = repr; members = members)) ->
      match repr with
      | SynTypeDefnRepr.ObjectModel(_, inner, _) -> inner @ members
      | _ -> members)
    |> List.collect memberExprs
  | SynModuleDecl.Exception(SynExceptionDefn(members = members), _) ->
    List.collect memberExprs members
  | SynModuleDecl.NestedModule(decls = decls) ->
    List.collect declExprs decls
  | _ ->
    []

/// Reports printf wherever the file uses it: a printf function, or a printf
/// specifier in an interpolated string.
/// Native AOT rules are a project's choice, so they hold in strict mode only.
let checkPrintf src (modules: SynModuleOrNamespace list) =
  if isStrict then
    for SynModuleOrNamespace(decls = decls) in modules do
      for expr in List.collect declExprs decls do checkPrintfIn src expr
  else
    ()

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
/// So is every one of them under `--reflectionfree`, which generates a ToString
/// without printf.
let checkStructToString src (modules: SynModuleOrNamespace list) =
  if isStrict && not (isReflectionFree ()) then
    let typeDefns =
      modules
      |> List.collect (fun (SynModuleOrNamespace(decls = decls)) ->
        typeDefnsOf decls)
    let extended = extendedWithToString typeDefns
    for id in List.choose (bareStructName extended) typeDefns do
      structMessage id.idText |> reportWarn src id.idRange
  else
    ()
