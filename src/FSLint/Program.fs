module B2R2.FSLint.Program

open System
open System.IO
open FSharp.Compiler.Text
open FSharp.Compiler.Syntax
open FSharp.Compiler.SyntaxTrivia
open B2R2.FsOptParse
open Diagnostics

type private Opts =
  { Strict: bool
    Verbose: bool }

let private spec =
  [ CmdOpt(descr = "Enforce strict linting rules.",
           short = "-s",
           long = "--strict",
           callback = fun opts _ -> { opts with Strict = true })
    CmdOpt(descr = "Enable verbose output.",
           short = "-v",
           long = "--verbose",
           callback = fun opts _ -> { opts with Verbose = true }) ]

let private defaultOpts = { Strict = false; Verbose = false }

let rec checkPattern src case isSubPat (trivia: SynBindingTrivia) = function
  | SynPat.Attrib _
  | SynPat.Const _
  | SynPat.Record _
  | SynPat.Wild _ ->
    () (* no need to check this *)
  | SynPat.Named(ident = SynIdent(ident = id); range = range) ->
    IdentifierConvention.check src case true id.idText range
  | SynPat.Typed(pat = pat; targetType = typ) ->
    checkPattern src case true trivia pat
    TypeAnnotation.checkPat src pat typ
  | SynPat.ListCons(lhsPat = lhs; rhsPat = rhs) ->
    checkPattern src case true trivia lhs
    checkPattern src case true trivia rhs
  | SynPat.LongIdent(longDotId = lid
                     extraId = extraId
                     typarDecls = typarDecls
                     argPats = SynArgPats.Pats args
                     range = range) as pat ->
    let SynLongIdent(id = lid; dotRanges = dotRanges; trivia = idTrivia) = lid
    let name = (List.last lid).idText
    let case = if not (List.isEmpty args) && isSubPat then PascalCase else case
    IdentifierConvention.check src case true name range
    if isSubPat then () else LineBreakConvention.checkParameters src args
    if trivia.LeadingKeyword.IsStaticMember then
      ClassMemberConvention.checkStaticMemberSpacing src
                                                     lid
                                                     typarDecls
                                                     args
                                                     idTrivia
    else
      ClassMemberConvention.checkMemberSpacing src
                                               lid
                                               typarDecls
                                               extraId
                                               dotRanges
                                               args
    PatternMatchingConvention.checkBody src pat
    for arg in args do checkPattern src LowerCamelCase true trivia arg
  | SynPat.LongIdent(longDotId = lid
                     argPats = SynArgPats.NamePatPairs(pats = pat)
                     range = range) ->
    let SynLongIdent(id = lid) = lid
    let name = (List.last lid).idText
    IdentifierConvention.check src PascalCase true name range
    AssignmentConvention.checkNamePatPairs src pat
  | SynPat.Paren(pat = pat) as synPat ->
    ParenConvention.checkPat src synPat
    checkPattern src case true trivia pat
  | SynPat.Tuple(isStruct = isStruct
                 elementPats = pats
                 commaRanges = commaRanges
                 range = range) ->
    if isStruct then
      pats
      |> List.map (fun (pat: SynPat) -> pat.Range)
      |> ParenConvention.checkStructSpacing src range
    else
      ()
    TupleConvention.checkPat src pats commaRanges
    for pat in pats do checkPattern src case true trivia pat
  | SynPat.OptionalVal(ident = id) ->
    IdentifierConvention.check src LowerCamelCase true id.idText id.idRange
  | SynPat.As(lhsPat = lhsPat; rhsPat = rhsPat) ->
    checkPattern src case true trivia lhsPat
    checkPattern src case true trivia rhsPat
  | pat ->
    failwith $"{nameof checkPattern} TODO: {pat}"

and checkSimplePattern src case = function
  | SynSimplePat.Id(ident = id) ->
    IdentifierConvention.check src case true id.idText id.idRange
  | SynSimplePat.Typed(pat = pat; targetType = targetType) ->
    TypeAnnotation.checkFunction src pat targetType
    checkSimplePattern src case pat
  | pat ->
    failwith $"{nameof checkSimplePattern} TODO: {pat}"

and checkMatchClause (src: ISourceText) clause =
  let SynMatchClause(pat = pat
                     whenExpr = whenExpr
                     resultExpr = expr
                     trivia = trivia) = clause
  if Option.isSome trivia.ArrowRange then
    PatternMatchingConvention.checkArrowSpacing
      src pat.Range whenExpr expr.Range trivia.ArrowRange.Value
  else
    ()
  PatternMatchingConvention.checkBody src pat
  PatternMatchingConvention.checkCommaLayout src pat
  TypeAnnotation.checkParamTypeSpacing src pat
  RecordConvention.checkRecordPat src pat
  match pat with
  | SynPat.LongIdent(argPats = SynArgPats.NamePatPairs(pats = pats)) ->
    FunctionCallConvention.checkMethodParenSpacing src expr
    AssignmentConvention.checkNamePatPairs src pats
  | SynPat.LongIdent(argPats = SynArgPats.Pats pats) ->
    PatternMatchingConvention.checkParenTupleSpacing src pats
  | _ ->
    ()
  if whenExpr.IsSome then
    FunctionCallConvention.checkMethodParenSpacing src whenExpr.Value
    IfThenElseConvention.checkGuardLayout src whenExpr.Value
    checkExpression src whenExpr.Value
  else
    ()
  checkExpression src expr

and checkExpression src = function
  | SynExpr.AnonRecd(copyInfo = info
                     recordFields = entries
                     range = range
                     trivia = trivia) ->
    let fields =
      entries
      |> List.choose (function
        | SynExprAnonRecordFieldOrSpread.Field(field, _) ->
          let SynExprAnonRecordField(fieldName = name
                                     equalsRange = equals
                                     expr = expr) = field
          Some(name, equals, expr)
        | SynExprAnonRecordFieldOrSpread.Spread _ ->
          None)
    RecordConvention.checkAnonymousRecord src info fields range trivia
    if Option.isSome info then info.Value |> fst |> checkExpression src else ()
    for entry in entries do
      match entry with
      | SynExprAnonRecordFieldOrSpread.Field(SynExprAnonRecordField(expr = e),
                                             _)
      | SynExprAnonRecordFieldOrSpread.Spread(SynExprSpread(expr = e), _) ->
        checkExpression src e
  | SynExpr.Paren(expr = SynExpr.Tuple(isStruct = isStruct
                                       exprs = exprs
                                       commaRanges = commas
                                       range = tupleRange)
                  range = parenRange) as expr ->
    (* A tuple fenced in by parentheses is judged with them, since a break
       landing just inside one is a break in the list. Without them it has
       only the gaps between its elements to answer for, so the two are not
       both put to it. *)
    ParenConvention.checkExpr src expr
    checkTuple src isStruct (Some parenRange) tupleRange exprs commas
  | SynExpr.Paren(expr = innerExpr) as expr ->
    ParenConvention.checkExpr src expr
    checkExpression src innerExpr
  | SynExpr.Typed(expr = expr) ->
    checkExpression src expr
  | SynExpr.Lambda(args = args
                   body = body
                   range = lambdaRange
                   parsedData = parsedData
                   trivia = trivia) as t ->
    let SynSimplePats.SimplePats(pats = pats; range = patRange) = args
    for pat in pats do checkSimplePattern src LowerCamelCase pat
    AppConvention.checkLambdaArrowSpacing src patRange body.Range trivia
    AppConvention.checkLambdaKeywordSpacing src lambdaRange args.Range
    if Option.isSome parsedData then
      let pats, expr = parsedData.Value
      for pat in pats do
        ParenConvention.checkPat src pat
        TypeAnnotation.checkFieldWidthByPat src pat
        TypeAnnotation.checkParamTypeSpacing src pat
      checkExpression src body
      checkExpression src expr
    else
      checkExpression src body
  | SynExpr.LetOrUse { Bindings = bindings; Body = body } ->
    checkBindings src LowerCamelCase bindings
    checkExpression src body
  | SynExpr.ForEach(pat = pat; enumExpr = enumExpr; bodyExpr = bodyExpr) ->
    PatternMatchingConvention.checkBody src pat
    checkExpression src enumExpr
    checkExpression src bodyExpr
  | SynExpr.Do(expr = expr)
  | SynExpr.DoBang(expr = expr)
  | SynExpr.For(doBody = expr) ->
    checkExpression src expr
  | SynExpr.While(whileExpr = whileExpr; doExpr = doExpr) ->
    checkExpression src whileExpr
    checkExpression src doExpr
  | SynExpr.IfThenElse(ifExpr = ifExpr
                       thenExpr = thenExpr
                       elseExpr = elseExpr
                       range = range
                       trivia = trivia) ->
    NegationSimplificationConvention.check src ifExpr
    IfThenElseConvention.check src ifExpr thenExpr elseExpr range trivia
    checkExpression src ifExpr
    checkExpression src thenExpr
    if Option.isSome elseExpr
    then checkExpression src (Option.get elseExpr)
    else ()
  | SynExpr.MatchBang(expr = expr; clauses = clauses) ->
    noteMatchScrutinee expr.Range
    checkExpression src expr
    PatternMatchingConvention.checkFormat src clauses
  | SynExpr.Match(expr = expr; clauses = clauses; trivia = trivia) ->
    noteMatchScrutinee expr.Range
    checkExpression src expr
    PatternMatchingConvention.checkBarIsSameColWithMatch src clauses trivia
    PatternMatchingConvention.checkFormat src clauses
    for clause in clauses do checkMatchClause src clause
  | SynExpr.MatchLambda(matchClauses = clauses) ->
    PatternMatchingConvention.checkUniformCaseBody src clauses
    for clause in clauses do checkMatchClause src clause
  | SynExpr.Tuple(isStruct = isStruct
                  exprs = exprs
                  commaRanges = commaRanges
                  range = range) ->
    checkTuple src isStruct None range exprs commaRanges
  | SynExpr.TryFinally(tryExpr = tryExpr
                       finallyExpr = finallyExpr
                       range = range
                       trivia = tryFinallyTrivia) ->
    TryWithConvention.checkFinallyLayout src
                                         tryExpr.Range
                                         finallyExpr.Range
                                         range
                                         tryFinallyTrivia
    checkExpression src tryExpr
    checkExpression src finallyExpr
  | SynExpr.TryWith(tryExpr = tryExpr
                    withCases = clauses
                    range = range
                    trivia = tryWithTrivia) ->
    checkExpression src tryExpr
    TryWithConvention.check src clauses
    TryWithConvention.checkLayout src tryExpr clauses range tryWithTrivia
    PatternMatchingConvention.checkUniformHandlerBody src clauses
    for clause in clauses do checkMatchClause src clause
  | SynExpr.ArrayOrListComputed(isArray, expr, range) ->
    ArrayOrListConvention.check src isArray range expr
    checkExpression src expr
  | SynExpr.ArrayOrList(isArray, exprs, range) ->
    let enclosureWidth = if isArray then 4 else 2
    ArrayOrListConvention.checkEmpty src enclosureWidth exprs range
    for expr in exprs do checkExpression src expr
  | SynExpr.App(flag = flag
                isInfix = isInfix
                funcExpr = funcExpr
                argExpr = argExpr) as expr ->
    NegationSimplificationConvention.check src expr
    match funcExpr, flag, argExpr.IsArrayOrListComputed with
    | _, ExprAtomicFlag.Atomic, true
    | SynExpr.Paren _, _, true
    | SynExpr.App(flag = ExprAtomicFlag.Atomic), _, true ->
      IndexedPropertyConvention.check src expr
    | _ ->
      TypeUseConvention.checkTypeAppParenSpacing src expr
      FunctionCallConvention.checkMethodParenSpacing src expr
      AppConvention.check src isInfix funcExpr argExpr
      AppConvention.checkBitwiseChain src expr
      AppConvention.checkArgumentPlacement src expr
      noteApplicationArg argExpr.Range
      checkExpression src funcExpr
      checkExpression src argExpr
  | SynExpr.Sequential(expr1 = expr1; expr2 = expr2) ->
    checkExpression src expr1
    checkExpression src expr2
  | SynExpr.DotSet(targetExpr = targetExpr; rhsExpr = rhsExpr) ->
    checkExpression src targetExpr
    checkExpression src rhsExpr
  | SynExpr.DotGet(expr, dotm, longDotId, _) ->
    FunctionCallConvention.checkDotGetSpacing src expr dotm longDotId
    FunctionCallConvention.checkMethodParenSpacing src expr
    checkExpression src expr
  | SynExpr.YieldOrReturn(expr = expr)
  | SynExpr.YieldOrReturnFrom(expr = expr) ->
    checkExpression src expr
  | SynExpr.Upcast(expr = expr; targetType = targetType) ->
    TypeCastConvention.check src expr targetType 2
    checkExpression src expr
  | SynExpr.Downcast(expr = expr; targetType = targetType) ->
    TypeCastConvention.check src expr targetType 3
    checkExpression src expr
  | SynExpr.TypeTest(expr = expr; targetType = targetType) ->
    TypeCastConvention.check src expr targetType 2
    checkExpression src expr
  | SynExpr.Const _ as expr ->
    ParenConvention.checkExpr src expr
  | SynExpr.TypeApp(expr = expr
                    lessRange = less
                    typeArgs = typeArgs
                    greaterRange = greater
                    typeArgsRange = range) ->
    TypeUseConvention.check src expr typeArgs (Some less) greater range
    checkExpression src expr
  | SynExpr.ObjExpr(bindings = bindings; members = members) ->
    checkBindings src LowerCamelCase bindings
    checkMemberDefns src members false
  | SynExpr.ComputationExpr(expr = expr) ->
    checkExpression src expr
  | SynExpr.New(targetType = targetType; expr = expr) ->
    TypeConstructor.checkConstructorSpacing src targetType expr
    checkExpression src expr
  | SynExpr.LongIdent(longDotId = lid) ->
    let SynLongIdent(id = lid; dotRanges = dotRanges) = lid
    FunctionCallConvention.checkDotsGetSpacing src lid dotRanges
    List.tryLast lid |> Option.iter (NativeAotConvention.checkIdent src)
  | SynExpr.Ident id ->
    NativeAotConvention.checkIdent src id
  | SynExpr.InterpolatedString(contents = parts) ->
    NativeAotConvention.checkInterpolation src parts
  | SynExpr.LongIdentSet(expr = expr) ->
    checkExpression src expr
  | SynExpr.DotIndexedSet(objectExpr = objectExpr
                          indexArgs = indexArgs
                          valueExpr = valueExpr) ->
    checkExpression src objectExpr
    checkExpression src indexArgs
    checkExpression src valueExpr
  | SynExpr.DotLambda(expr = expr) ->
    checkExpression src expr
  | SynExpr.Record(copyInfo = copyInfo
                   recordFields = recordFields
                   range = range) ->
    RecordConvention.checkConstructor src copyInfo recordFields range
    for entry in recordFields do
      match entry with
      | SynExprRecordFieldOrSpread.Field(SynExprRecordField(expr = Some e), _)
      | SynExprRecordFieldOrSpread.Spread(SynExprSpread(expr = e), _) ->
        checkExpression src e
      | SynExprRecordFieldOrSpread.Field _ ->
        ()
  | SynExpr.Lazy(expr = expr) ->
    checkExpression src expr
  | SynExpr.InferredUpcast(expr = expr)
  | SynExpr.InferredDowncast(expr = expr) ->
    checkExpression src expr
  | SynExpr.Quote(operator = operator; quotedExpr = quotedExpr) ->
    checkExpression src operator
    checkExpression src quotedExpr
  | SynExpr.Dynamic(funcExpr = funcExpr; argExpr = argExpr) ->
    checkExpression src funcExpr
    checkExpression src argExpr
  | SynExpr.TraitCall(argExpr = argExpr) ->
    checkExpression src argExpr
  | SynExpr.AddressOf _
  | SynExpr.Assert _
  | SynExpr.DotIndexedGet _
  | SynExpr.DotNamedIndexedPropertySet _
  | SynExpr.Fixed _
  | SynExpr.IndexRange _
  | SynExpr.NamedIndexedPropertySet _
  | SynExpr.Null _
  | SynExpr.ObjExpr _
  | SynExpr.Set _
  | SynExpr.YieldOrReturn _
  | SynExpr.YieldOrReturnFrom _
  | SynExpr.DiscardAfterMissingQualificationAfterDot _
  | SynExpr.FromParseError _
  | SynExpr.ArbitraryAfterError _ ->
    (* The parser could make nothing of this, so neither can any rule below
       it. The syntax error itself is the report the file needs. *)
    ()
  | expr ->
    failwith $"{nameof checkExpression} TODO: {expr}"

/// A tuple, with the parentheses fencing it in when it has any. The fence
/// belongs to the list it holds, so a fenced tuple is judged once, with it.
///
/// An operator applied infix carries its two operands as a tuple of its own,
/// with no fence around them, so what stands for a parameter list is looked
/// for whether or not there is one.
///
/// A struct tuple keeps its parentheses inside its own range rather than in a
/// `SynExpr.Paren` of its own. They fence it in all the same, so they are found
/// in the text and the tuple is judged with them, as any other fenced list is.
and checkTuple src isStruct fence tupleRange exprs commaRanges =
  let fence =
    if isStruct then
      exprs
      |> List.map (fun (expr: SynExpr) -> expr.Range)
      |> ParenConvention.checkStructSpacing src tupleRange
      ParenConvention.structFence src tupleRange
    else
      fence
  TupleConvention.check src exprs commaRanges
  match fence with
  | Some range ->
    (isApplicationArg range || isMatchScrutinee range)
    |> TupleConvention.checkFencedPlacement src range exprs
  | None ->
    (isApplicationArg tupleRange || isMatchScrutinee tupleRange)
    |> TupleConvention.checkPlacement src exprs
  for expr in exprs do
    FunctionCallConvention.checkMethodParenSpacing src expr
    checkExpression src expr

and checkIdOpt src case = function
  | Some(id: Ident) ->
    IdentifierConvention.check src case true id.idText id.idRange
  | None ->
    failwith "?"

and checkAbstractSlot src isDelegate slotSig =
  let SynValSig(ident = id; synType = synType; trivia = trivia) = slotSig
  let SynIdent(ident = id) = id
  if isDelegate then
    ()
  else
    TypeAnnotation.checkAbstractSpacing src
                                        id
                                        synType
                                        trivia.LeadingKeyword.Range
  TypeAnnotation.checkAbstractSlot src id synType
  TypeAnnotation.checkTypeAbbrevWithAnnotation src synType
  TypeAnnotation.checkAnonRecdType src synType
  IdentifierConvention.check src PascalCase true id.idText id.idRange

and checkAutoProperty src id typ expr trivia =
  TypeAnnotation.checkMember src id typ
  ClassMemberConvention.checkAutoPropertySpacing src id typ expr trivia
  IdentifierConvention.check src PascalCase true id.idText id.idRange
  checkExpression src expr

and checkMemberDefn src isDelegate memberDefn =
  match memberDefn with
  | SynMemberDefn.Member(binding, _) ->
    checkBinding src PascalCase binding
  | SynMemberDefn.GetSetMember(get, set, _, _) ->
    if get.IsSome then checkBinding src PascalCase get.Value else ()
    if set.IsSome then checkBinding src PascalCase set.Value else ()
  | SynMemberDefn.LetBindings(bindings = bindings) ->
    checkBindings src LowerCamelCase bindings
  | SynMemberDefn.AbstractSlot(slotSig = slotSig) ->
    checkAbstractSlot src isDelegate slotSig
  | SynMemberDefn.Interface(members = Some members) ->
    ClassMemberConvention.checkMemberOrder src members
    checkMemberDefns src members isDelegate
  | SynMemberDefn.ValField(SynField(idOpt = idOpt), _) ->
    checkIdOpt src PascalCase idOpt
  | SynMemberDefn.AutoProperty(ident = id
                               typeOpt = typ
                               synExpr = expr
                               trivia = trivia) ->
    checkAutoProperty src id typ expr trivia
  | SynMemberDefn.ImplicitInherit(inheritArgs = inheritArgs) ->
    checkExpression src inheritArgs
  | SynMemberDefn.ImplicitCtor _
  | SynMemberDefn.Inherit _ ->
    () (* no need to check this *)
  | _ ->
    failwith $"{nameof checkMemberDefn} TODO: {memberDefn}"

and checkMemberDefns src members isDelegate =
  for memberDefn in members do
    checkMemberDefn src isDelegate memberDefn

and checkTypeDefnSimpleRepr src trivia = function
  | SynTypeDefnSimpleRepr.Union(unionCases = cases; range = range) ->
    TypeAnnotation.checkUnionType src cases
    TypeUseConvention.checkUnionType src cases
    for case in cases do
      let SynUnionCase(ident = SynIdent(ident = id); range = range) = case
      IdentifierConvention.check src PascalCase false id.idText range
  | SynTypeDefnSimpleRepr.Enum(cases = cases) as t ->
    for case in cases do
      let SynEnumCase(ident = SynIdent(ident = id)
                      valueExpr = valueExpr
                      range = range
                      trivia = trivia) = case
      TypeConstructor.checkEqualSpacing src
        id.idRange
        valueExpr.Range
        (Some trivia.EqualsRange)
      TypeUseConvention.checkBarAlignment src id.idRange trivia.BarRange
      IdentifierConvention.check src PascalCase false id.idText range
  | SynTypeDefnSimpleRepr.Record(recordFieldsAndSpreads = entries
                                 range = range) ->
    let fields =
      entries
      |> List.choose (function
        | SynFieldOrSpread.Field field -> Some field
        | SynFieldOrSpread.Spread _ -> None)
    TypeAnnotation.checkRecordFields src fields
    RecordConvention.checkDefinition src fields range
    for field in fields do
      let SynField(idOpt = idOpt; fieldType = fieldType) = field
      TypeAnnotation.checkTypeAbbrevWithAnnotation src fieldType
      checkIdOpt src PascalCase idOpt
  | SynTypeDefnSimpleRepr.Exception repr ->
    checkExceptionDefnRepr src repr
  | SynTypeDefnSimpleRepr.TypeAbbrev(rhsType = rhsType) ->
    TypeAnnotation.checkTypeAbbrevWithAnnotation src rhsType
  | SynTypeDefnSimpleRepr.None _ ->
    () (* no need to check this *)
  | repr ->
    failwith $"{nameof checkTypeDefnSimpleRepr} TODO: {repr}"

and checkExceptionDefnRepr src repr =
  let SynExceptionDefnRepr(caseName = caseName) = repr
  let SynUnionCase(ident = SynIdent(ident = id); range = range) = caseName
  IdentifierConvention.check src PascalCase true id.idText range

and checkTypeDefnRepr src repr trivia =
  match repr with
  | SynTypeDefnRepr.ObjectModel(kind, members, _) ->
    ClassDefinition.checkIdentifierWithParen src members
    ClassMemberConvention.checkMemberOrder src members
    checkMemberDefns src members kind.IsDelegate
  | SynTypeDefnRepr.Simple(repr, _) ->
    checkTypeDefnSimpleRepr src trivia repr
  | SynTypeDefnRepr.Exception repr ->
    checkExceptionDefnRepr src repr

and checkImplicitCtor src repr trivia ctor =
  ClassDefinition.checkIdentifierWithParen src [ ctor ]
  match ctor with
  | SynMemberDefn.ImplicitCtor(ctorArgs = ctorArgs
                               selfIdentifier = selfIdentifier
                               trivia = innerTriv)
    when ctorArgs.IsParen ->
    ParenConvention.checkPat src ctorArgs
    if Option.isSome innerTriv.AsKeyword then
      TypeConstructor.checkAsSpacing src
        ctorArgs.Range
        innerTriv.AsKeyword.Value
        selfIdentifier.Value.idRange
      TypeConstructor.checkEqualSpacing src
        selfIdentifier.Value.idRange
        (repr: SynTypeDefnRepr).Range
        (trivia: SynTypeDefnTrivia).EqualsRange
    else
      TypeConstructor.checkEqualSpacing src
        ctorArgs.Range
        repr.Range
        trivia.EqualsRange
  | _ ->
    ()

/// What stands to the left of the `=` where the type has no constructor: the
/// type parameters where they were written postfix, and the name otherwise.
and checkTypeDefnEqual src info range repr trivia =
  match info with
  | SynComponentInfo(typeParams = Some typeParams)
    when typeParams.IsPostfixList ->
    TypeConstructor.checkEqualSpacing src
      typeParams.Range
      (repr: SynTypeDefnRepr).Range
      (trivia: SynTypeDefnTrivia).EqualsRange
  | _ ->
    TypeConstructor.checkEqualSpacing src range repr.Range trivia.EqualsRange

/// The name a type is known by. A parse recovered from a broken declaration
/// can leave it out altogether, and there is then no identifier to hold to the
/// convention. A unit of measure is not a type name either.
and checkTypeDefnName src (lid: LongIdent) range attrs =
  match List.tryLast lid with
  | Some last when not (hasAttr "Measure" attrs) ->
    IdentifierConvention.check src PascalCase true last.idText range
  | _ ->
    ()

and checkTypeDefn src defn =
  let SynTypeDefn(typeInfo = info
                  typeRepr = repr
                  members = members
                  implicitConstructor = implicitConstructor
                  trivia = trivia) = defn
  let SynComponentInfo(typeParams = typeParams
                       range = range
                       attributes = attrs) = info
  let lid = info.LongIdent
  if Option.isSome typeParams then
    ClassDefinition.checkSynTypar src range typeParams.Value
  else
    ()
  ClassDefinition.checkAttributesLineSpacing src attrs trivia
  checkTypeDefnName src lid range attrs
  match implicitConstructor with
  | Some ctor -> checkImplicitCtor src repr trivia ctor
  | None -> checkTypeDefnEqual src info range repr trivia
  DeclarationConvention.checkReprIndent src trivia repr
  checkTypeDefnRepr src repr trivia
  checkMemberDefns src members false

and hasAttr attrName attrs =
  attrs
  |> List.exists (fun (lst: SynAttributeList) ->
    lst.Attributes
    |> List.exists (fun attr ->
      let SynLongIdent(id = lid) = attr.TypeName
      lid |> List.exists (fun id -> id.idText = attrName)
    )
  )

and checkBinding src case binding =
  let SynBinding(headPat = pat
                 expr = body
                 attributes = attrs
                 returnInfo = returnInfo
                 trivia = trivia) = binding
  let case = if hasAttr "Literal" attrs then PascalCase else case
  TypeAnnotation.checkFieldWidthByPat src pat
  checkPattern src case false trivia pat
  if Option.isSome trivia.EqualsRange && trivia.LeadingKeyword.IsNew |> not then
    DeclarationConvention.checkEqualSpacing src
      pat.Range
      trivia.EqualsRange.Value
      body.Range
      returnInfo
  else
    ()
  DeclarationConvention.checkComputationExprPlacement src binding
  DeclarationConvention.checkBodyIndent src trivia body
  RowLengthConvention.check src binding
  TypeAnnotation.checkParamTypeSpacing src pat
  TypeAnnotation.checkReturnInfo src pat returnInfo
  PatternMatchingConvention.checkBody src pat
  ClassMemberConvention.checkSelfIdentifierUsage src pat body
  match trivia.LeadingKeyword with
  | SynLeadingKeyword.Extern _ ->
    (* `extern` declarations have a fully synthetic body, so body-based checks
       do not apply. *)
    ()
  | _ ->
    TypeAnnotation.checkExprAnnotation src body
    checkExpression src body

and checkBindings src case bindings =
  for binding in bindings do checkBinding src case binding

and checkTypeDefnWithContext src context typeDefn =
  let SynTypeDefn(typeInfo = componentInfo
                  typeRepr = repr
                  members = explicitMembers) = typeDefn
  let SynComponentInfo(accessibility = typeAccess) = componentInfo
  typeAccess |> Option.iter (fun _ ->
    let explicitAccess = getAccessLevel typeAccess
    if explicitAccess <= context.ModuleAccess then
      let ctx =
        { ScopeContext.ModuleAccess = context.ModuleAccess
          ScopeContext.TypeAccess = None }
      AccessModifierConvention.checkTypeModule src ctx typeAccess
    else
      ())
  let effectiveTypeAccess =
    match typeAccess with
    | Some _ -> getAccessLevel typeAccess
    | None -> context.ModuleAccess
  let memberScopeContext =
    { ScopeContext.ModuleAccess = context.ModuleAccess
      ScopeContext.TypeAccess = Some effectiveTypeAccess }
  (match repr with
   | SynTypeDefnRepr.ObjectModel(_, members, _) ->
     List.append members explicitMembers
   | _ ->
     explicitMembers)
  |> List.iter (AccessModifierConvention.checkTypeMember src memberScopeContext)
  checkTypeDefn src typeDefn

/// A nested module: its attributes, its name, the access it declares, and
/// then what it holds, read under the access it opened.
and checkNestedModule src context info dls rg trivia =
  let SynComponentInfo(attributes = attrs
                       accessibility = access) = info
  let lid = info.LongIdent
  match (trivia: SynModuleDeclNestedModuleTrivia).ModuleKeyword with
  | Some keyword ->
    DeclarationConvention.checkAttributesLineSpacing src attrs keyword
  | None ->
    ()
  for id in lid do
    IdentifierConvention.check src PascalCase true id.idText id.idRange
  match access with
  | Some _ when getAccessLevel access <= (context: CheckContext).ModuleAccess ->
    { ModuleAccess = context.ModuleAccess
      TypeAccess = None }
    |> AccessModifierConvention.checkNestModule src access rg
  | _ ->
    ()
  { ModuleAccess =
      match access with
      | Some _ -> getAccessLevel access
      | None -> context.ModuleAccess }
  |> checkDeclarationsWithContext src dls

and checkModuleLet src (context: CheckContext) bindings =
  let scopeContext =
    { ModuleAccess = context.ModuleAccess
      TypeAccess = None }
  for binding in bindings do
    AccessModifierConvention.checkLetBinding src binding scopeContext
  FunctionBodyConvention.checkBindings src bindings
  checkBindings src LowerCamelCase bindings

and checkModuleTypes src context typeDefns range =
  if List.length typeDefns > 1 then
    ClassDefinition.checkNestedTypeDefns src range typeDefns
  else
    ()
  ClassDefinition.checkLineBreak src range
  for typeDefn in typeDefns do
    checkTypeDefnWithContext src context typeDefn

and checkDeclaration src context decl =
  match decl with
  | SynModuleDecl.ModuleAbbrev(ident = id) ->
    IdentifierConvention.check src PascalCase true id.idText id.idRange
  | SynModuleDecl.NestedModule(moduleInfo = info
                               decls = dls
                               range = rg
                               trivia = trivia) ->
    checkNestedModule src context info dls rg trivia
  | SynModuleDecl.Let(bindings = bindings) ->
    checkModuleLet src context bindings
  | SynModuleDecl.Expr(expr = expr) ->
    checkExpression src expr
  | SynModuleDecl.Types(typeDefns, range) ->
    checkModuleTypes src context typeDefns range
  | SynModuleDecl.Open _
  | SynModuleDecl.HashDirective _
  | SynModuleDecl.Exception _
  | SynModuleDecl.Attributes _ ->
    () (* no need to check this *)
  | _ ->
    failwith $"{nameof checkDeclaration} TODO: {decl}"

and checkDeclarationsWithContext src decls (context: CheckContext) =
  DeclarationConvention.checkSingleBlankLine src decls
  for decl in decls do
    checkDeclaration src context decl

and checkDeclarations (src: ISourceText) (decls: SynModuleDecl list) =
  checkDeclarationsWithContext src decls { ModuleAccess = Public }

let checkWithAST (src: ISourceText) = function
  | ParsedInput.ImplFile(ParsedImplFileInput(contents = modules
                                             trivia = codeTrivia)) ->
    try
      setTrivia (src.GetLineCount()) codeTrivia
      NativeAotConvention.checkStructToString src modules
      modules
      |> List.iter (fun m ->
        let SynModuleOrNamespace(longId = lid
                                 decls = decls
                                 attribs = attribs
                                 accessibility = access
                                 trivia = trivia) = m
        match trivia.LeadingKeyword with
        | SynModuleOrNamespaceLeadingKeyword.Module range ->
          DeclarationConvention.checkAttributesLineSpacing src attribs range
        | _ ->
          ()
        for id in lid do
          IdentifierConvention.check src PascalCase true id.idText id.idRange
        { ModuleAccess = getAccessLevel access }
        |> checkDeclarationsWithContext src decls
      )
    finally
      clearTrivia ()
  | ParsedInput.SigFile _ ->
    () (* ignore fsi files *)

let checkBOM (src: ISourceText) (bs: byte[]) =
  if bs.Length > 3 && bs[0] = 0xEFuy && bs[1] = 0xBBuy && bs[2] = 0xBFuy then
    let firstLine = src.GetLineString(0)
    let range =
      Range.mkRange "" (Position.mkPos 1 0) (Position.mkPos 1 firstLine.Length)
    reportWarn src
      range
      "Byte Order Mark (BOM) should be removed from the file."
  else
    ()

let linterForFsWithContext context =
  { new ILintable with
      member _.Lint(path, txt) =
        setCurrentLintContext context
        setCurrentFile path
        let runCheck fn =
          try fn () with LintException _ when context.IsSome -> ()
        runCheck (fun () ->
          let src = CachingSourceText(SourceText.ofString txt) :> ISourceText
          if path = FakeFsPath then
            setCliEditorConfig Configuration.defaultSettings
          else
            checkBOM src (path |> File.ReadAllBytes)
          match LineConvention.check src txt with
          | Ok() ->
            setDirectiveLines (directiveLinesOf src)
            beginReadings ()
            parseFile src path |> List.iter (checkWithAST src)
          | _ ->
            ())
        setCurrentLintContext None }

let linterForFs = linterForFsWithContext None

/// Lints a single file, catching exceptions and returning a `LintOutcome`.
let tryOutputToBuffer (index: int) (path: string) editorConfig =
  try
    setCurrentFile path
    let bytes = File.ReadAllBytes path
    let txt = System.Text.Encoding.UTF8.GetString bytes
    let context =
      { Errors = []
        Source = SourceText.ofString txt
        FilePath = path
        EditorConfig = editorConfig }
    linterForFsWithContext(Some context).Lint(path, txt)
    setCurrentLintContext None
    { Index = index
      Path = path
      Ok = List.isEmpty context.Errors
      Log = ""
      Errors = context.Errors }
  with
    LintException msg ->
      { Index = index
        Path = path
        Ok = false
        Log = msg
        Errors = [] }

/// Runs linting jobs in parallel for all given files
let private runParallelByOrder editConfig opts (paths: string array) =
  let writeVerboseLine (message: string) =
    if opts.Verbose then Console.WriteLine message else ()
  paths
   |> Array.mapi (fun i p -> async { return tryOutputToBuffer i p editConfig })
  |> Async.Parallel
  |> Async.RunSynchronously
  |> Array.sortBy (fun r -> r.Index)
  |> fun results ->
    results
    |> Array.iter (fun result ->
    if not result.Ok then
      writeVerboseLine ""
      writeVerboseLine $"--- File: {result.Path}"
      writeVerboseLine $"Linting file: {result.Path}"
      if not (List.isEmpty result.Errors) then
        reportWarns result.Errors result.Path
        writeVerboseLine "Linting errors found"
        writeVerboseLine ""
      elif not (String.IsNullOrEmpty result.Log) then
        writeVerboseLine result.Log
        writeVerboseLine "Linting errors found"
        writeVerboseLine ""
      else
        ()
    else
      writeVerboseLine $"Linting file: {result.Path}"
    )
    results |> Array.exists (fun r -> not r.Ok)

let linterForProjSln =
  { new ILintable with
      member _.Lint(path, txt) =
        let src = SourceText.ofString txt
        if path = FakeFsPath then ()
        else checkBOM src (path |> File.ReadAllBytes)
        LineConvention.checkWindowsLineEndings src txt |> ignore }

/// Lints every project and solution file under the root, answering whether any
/// of them had something to say.
///
/// A finding is written out by the time it is raised, so catching it here loses
/// nothing and keeps it from standing in the way of everything after it: the
/// project files that follow, and the sources the run was actually asked about.
/// One file with the wrong line endings is no reason to leave every source
/// unread.
let private lintProjOrSln path =
  let mutable failed = false
  getProjOrSlnFiles path
  |> Array.iter (fun p ->
    setCurrentFile p
    let bytes = File.ReadAllBytes p
    let txt = System.Text.Encoding.UTF8.GetString bytes
    try
      linterForProjSln.Lint(p, txt)
    with LintException _ ->
      failed <- true
  )
  failed

/// Lints every source under the root, answering the same way.
///
/// One file is enough to settle the parsing options for all of them, and
/// settling them here keeps the parses below from each asking again.
let private lintSources editorConfig opts path =
  let files = getFsFiles path
  match Array.tryHead files with
  | Some first ->
    File.ReadAllText first |> SourceText.ofString |> prepareParsing <| first
  | None ->
    ()
  runParallelByOrder editorConfig opts files

/// Lints a whole tree: the project files, and then the sources. Each is read
/// whatever the other found.
let private lintDirectory editorConfig opts path =
  let projFailed = lintProjOrSln path
  let sourcesFailed = lintSources editorConfig opts path
  if projFailed || sourcesFailed then 1 else 0

[<EntryPoint>]
let main args =
  System.Diagnostics.Trace.Listeners.Clear()
  if args.Length < 1 then exitWithError "Usage: fslint <file|dir>" else ()
  let rest, opts = OptParse.Parse(spec, "fslint", args, defaultOpts)
  let path = List.head rest
  let editorConfig =
    Directory.GetCurrentDirectory()
    |> Configuration.getSettings
  editorConfig |> setCliEditorConfig
  isStrict <- opts.Strict
  if File.Exists path then
    setCurrentFile path
    let outcome = tryOutputToBuffer 0 path editorConfig
    if not outcome.Ok then
      Console.WriteLine $"--- File: {outcome.Path}"
      Console.Write outcome.Log
      if outcome.Errors.IsEmpty then ()
      else reportWarns outcome.Errors outcome.Path
      1
    else
      0
  elif Directory.Exists path then
    lintDirectory editorConfig opts path
  else
    exitWithError $"File or directory '{path}' not found"
