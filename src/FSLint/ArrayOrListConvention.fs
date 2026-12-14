module B2R2.FSLint.ArrayOrListConvention

open FSharp.Compiler.Text
open FSharp.Compiler.Syntax
open FSharp.Compiler.SyntaxTrivia
open Diagnostics

let rec private collectElemAndOptionalSeparatorRanges acc = function
  | SynExpr.Sequential(expr1 = expr1; expr2 = expr2; trivia = trivia) ->
    trivia.SeparatorRange
    |> Option.map (fun sep -> sep :: expr1.Range :: acc)
    |> Option.defaultValue (expr1.Range :: acc)
    |> fun acc -> collectElemAndOptionalSeparatorRanges acc expr2
  | expr ->
    expr.Range :: acc |> List.rev

/// The elements of a literal, without the separators between them. A literal
/// written over several lines holds its elements in a chain of sequential
/// expressions, one link per element.
///
/// The chain is as long as the literal, so it is followed in a loop rather
/// than down the call stack.
let private collectElementRanges expr =
  let rec loop acc = function
    | SynExpr.Sequential(expr1 = expr1; expr2 = expr2) ->
      loop ((expr1: SynExpr).Range :: acc) expr2
    | expr ->
      List.rev ((expr: SynExpr).Range :: acc)
  loop [] expr

/// Checks proper spacing after semicolons between list/array elements.
/// Ensures exactly one space after each semicolon (e.g., "1; 2; 3").
let checkElementSpacing src (elemAndSepRanges: Range list) =
  for i in 0 .. 2 .. elemAndSepRanges.Length - 3 do
    let elemRange = elemAndSepRanges[i]
    let separatorRange = elemAndSepRanges[i + 1]
    let nextElement = elemAndSepRanges[i + 2]
    if elemRange.EndColumn <> separatorRange.StartColumn
    then
      Range.mkRange "" separatorRange.Start elemRange.End
      |> reportSemiColonBeforeSpacing src
    elif separatorRange.EndColumn = nextElement.StartColumn
      || separatorRange.EndColumn + 1 <> nextElement.StartColumn
    then
      Range.mkRange "" separatorRange.End nextElement.Start
      |> reportSemiColonAfterSpacing src
    else
      ()

/// Calculate based on open bracket.
let checkSymmetry src (elemRange: range) (fullRange: range) hasCommentInFront =
  if isStrict then
    if hasCommentInFront then
      ()
    elif elemRange.StartLine = fullRange.StartLine then
      if elemRange.EndLine = fullRange.EndLine then
        ()
      else
        Range.mkRange "" elemRange.End fullRange.End
        |> fun range -> reportBracketSymmetry src range
    elif elemRange.StartLine <> fullRange.StartLine then
      if elemRange.EndLine = fullRange.EndLine then
        Range.mkRange "" elemRange.End fullRange.End
        |> fun range -> reportBracketSymmetry src range
      else
        ()
    else
      ()
  else
    ()

/// Checks proper spacing inside brackets for list/array literals.
/// Ensures single space after opening and before closing brackets.
let checkBracketSpacing src distFstElemToOpenBracket fRange (eRange: range) =
  if (fRange: range).StartColumn + distFstElemToOpenBracket <>
    eRange.StartColumn &&
    fRange.StartLine = eRange.StartLine &&
    fRange.EndLine = eRange.EndLine
  then
    Range.mkRange "" fRange.Start eRange.Start
    |> reportBracketSpacingError src
  elif (fRange: range).EndColumn - distFstElemToOpenBracket <> eRange.EndColumn
    && fRange.StartLine = eRange.StartLine &&
    fRange.EndLine = eRange.EndLine
  then
    Range.mkRange "" eRange.End fRange.End
    |> reportBracketSpacingError src
  else
    ()

/// Checks proper spacing around range operator (..) in list/array literals.
/// Ensures single space before and after '..' (e.g., "1 .. 10" not "1..10").
let checkRangeOpSpacing src fstElem (rangeOfSecondElem: range) (opm: range) =
  match fstElem with
  | SynExpr.Const(range = rangeOfFirstElem) ->
    if opm.StartColumn = rangeOfFirstElem.EndColumn then
      Range.mkRange "" rangeOfFirstElem.End opm.Start
      |> reportRangeOperatorError src
    elif opm.EndColumn = rangeOfSecondElem.StartColumn then
      Range.mkRange "" opm.End rangeOfSecondElem.Start
      |> reportRangeOperatorError src
    else
      ()
  | SynExpr.Ident ident ->
    if opm.StartColumn = ident.idRange.EndColumn then
      Range.mkRange "" ident.idRange.End opm.Start
      |> reportRangeOperatorError src
    elif opm.EndColumn = rangeOfSecondElem.StartColumn then
      Range.mkRange "" opm.End rangeOfSecondElem.Start
      |> reportRangeOperatorError src
    else
      ()
  | SynExpr.IndexRange(opm = stepOpm
                       range1 = rangeOfFirstElem
                       range2 = stepRange) ->
    if stepOpm.StartColumn = rangeOfFirstElem.EndColumn then
      Range.mkRange "" rangeOfFirstElem.End stepOpm.Start
      |> reportRangeOperatorError src
    elif stepOpm.EndColumn = stepRange.StartColumn then
      Range.mkRange "" stepOpm.End stepRange.Start
      |> reportRangeOperatorError src
    elif opm.StartColumn = stepRange.EndColumn then
      Range.mkRange "" stepRange.End opm.Start
      |> reportRangeOperatorError src
    elif opm.EndColumn = rangeOfSecondElem.StartColumn then
      Range.mkRange "" opm.End rangeOfSecondElem.Start
      |> reportRangeOperatorError src
    else
      ()
  | _ ->
    ()

/// Checks proper spacing in empty list/array literals.
/// Ensures no space inside empty brackets (e.g., "[]" or "[||]" not "[ ]").
let checkEmpty src enclosureWidth (expr: SynExpr list) (range: range) =
  let hasComment = findCommentsBetween range.StartRange range.EndRange
  if expr.IsEmpty &&
    range.EndColumn - range.StartColumn <> enclosureWidth
    && Option.isNone hasComment then
    Range.shiftStart 0 (enclosureWidth / 2) range
    |> Range.shiftEnd 0 (-enclosureWidth / 2)
    |> fun range -> reportWarn src range "Remove whitespace in empty arraylist"
  else
    ()

/// Checks proper placement of opening bracket after `let` keyword.
let checkOpeningBracketIsInlineWithLet (src: ISourceText) (range: range) =
  if isStrict &&
    src.GetLineString(range.StartLine - 1).TrimStart().StartsWith "let"
  then reportWarn src range "Move bracket to next line after binding"
  else ()

/// Every element of a literal spread down the page begins a line of its own.
/// Where several share a line it is the ones after the first that have to come
/// down, and it is those the report names: the first is already where it
/// belongs, and naming it would send the reader to the wrong element.
let checkSingleElementPerLine src (elemRanges: Range list) =
  if isStrict then
    elemRanges
    |> List.groupBy (fun (range: range) -> range.StartLine)
    |> List.iter (fun (_, ranges) ->
      ranges
      |> List.skip 1
      |> List.iter (reportSingleElementPerLineError src)
    )
  else
    ()

/// True where a position falls inside one of the literal's elements. A range
/// runs from its first character to one past its last, so an element's own
/// text falls inside it while the separator that closes it does not.
///
/// `Range.rangeContainsPos` will not do: it counts the end as inside, which
/// takes the `;` of `[ 1;` for part of the `1`.
let private standsInsideElement (elemRanges: range list) (pos: pos) =
  let startsBefore (r: range) =
    r.StartLine < pos.Line
    || (r.StartLine = pos.Line && r.StartColumn <= pos.Column)
  let endsAfter (r: range) =
    pos.Line < r.EndLine
    || (pos.Line = r.EndLine && pos.Column < r.EndColumn)
  elemRanges |> List.exists (fun r -> startsBefore r && endsAfter r)

/// Where a line of a literal ends in a separator the literal itself put
/// there. A line holding no separator has none, and neither has one whose
/// last separator stands inside an element: the lines a multiline string
/// spans are the string's own text, and a semicolon among them is a character
/// it spells rather than anything the literal wrote.
let private trailingSeparatorOf elemRanges (lineString: string) lineNo =
  let idx = lineString.LastIndexOf ";"
  let isOwn () =
    Position.mkPos lineNo idx |> standsInsideElement elemRanges |> not
  if idx >= 0 && idx + 1 = lineString.Length && isOwn () then Some idx
  else None

/// In single-line, the last element must not be followed by a semicolon.
/// In multi-line, semicolons must not appear at all.
///
/// Every line the literal spans is read but the last, which is where the
/// closing bracket sits and so cannot end in a separator. A range counts its
/// lines from one and `GetLineString` counts from zero, so the first of them
/// is `StartLine - 1`: reading from `StartLine` would step past the line the
/// literal opens on and miss a separator left at the end of it.
let checkTrailingSeparator src elemRanges fRange eRange =
  if (fRange: range).StartLine <> fRange.EndLine then
    for line in fRange.StartLine - 1 .. fRange.EndLine - 2 do
      let lineString = (src: ISourceText).GetLineString line
      match trailingSeparatorOf elemRanges lineString (line + 1) with
      | Some idx ->
        (Position.mkPos (line + 1) idx,
         Position.mkPos (line + 1) lineString.Length)
        ||> Range.mkRange ""
        |> reportTrailingSeparator src
      | None ->
        ()
  else
    let gap = Range.mkRange "" (eRange: range).End fRange.End
    let lastToClosingBracket = gap |> src.GetSubTextFromRange
    if lastToClosingBracket.Contains ';' then reportTrailingSeparator src gap
    else ()

/// Adjusts the range to exclude comments (e.g., (* ... *)) inside brackets.
/// Useful for spacing checks when comments are present.
let adjustRangeByComment (outerRange: range) (expr: SynExpr) =
  (match findCommentsBetween outerRange.StartRange expr.Range.StartRange
   with
   | Some range -> Range.unionRanges range expr.Range, true
   | None -> expr.Range, false)
  |> fun (exprRange, hasCommentInFront) ->
    match findCommentsBetween exprRange.EndRange outerRange.EndRange with
    | Some range -> Range.unionRanges exprRange range, hasCommentInFront
    | None -> exprRange, hasCommentInFront

let checkCommon src isArray elemRanges full elem =
  let distFstElemToOpeningBracket = if isArray then 3 else 2
  checkTrailingSeparator src elemRanges full elem
  checkBracketSpacing src distFstElemToOpeningBracket full elem

let rec checkSingleLine src = function
  | SynExpr.Sequential _ as expr ->
    collectElemAndOptionalSeparatorRanges [] expr |> checkElementSpacing src
  | SynExpr.IndexRange(expr1 = expr1; opm = opm; range2 = range2) ->
    checkRangeOpSpacing src expr1.Value range2 opm
  | SynExpr.Paren(expr = innerExpr) ->
    checkSingleLine src innerExpr
  | SynExpr.Tuple(exprs = exprs) ->
    exprs |> List.iter (checkSingleLine src)
  | SynExpr.DotGet(expr, dotm, longDotId, _) ->
    FunctionCallConvention.checkDotGetSpacing src expr dotm longDotId
    checkSingleLine src expr
  | SynExpr.App(funcExpr = funcExpr; argExpr = argExpr) ->
    checkSingleLine src funcExpr
    checkSingleLine src argExpr
  | SynExpr.TypeApp(expr = expr) ->
    checkSingleLine src expr
  | SynExpr.Typed(expr = expr) ->
    (* An annotation fences nothing off: what stands inside it is an element
       like any other and is read on the same terms. *)
    checkSingleLine src expr
  | SynExpr.YieldOrReturn _
  | SynExpr.YieldOrReturnFrom _
  | SynExpr.Upcast _
  | SynExpr.ArrayOrList _
  | SynExpr.ArrayOrListComputed _
  | SynExpr.InterpolatedString _
  | SynExpr.IfThenElse _
  | SynExpr.Record _
  | SynExpr.LongIdent _
  | SynExpr.ForEach _
  | SynExpr.Const _
  | SynExpr.Ident _
  | SynExpr.App _ ->
    () (* No need to check string here *)
  | expr ->
    warn $"[checkSingleLine]TODO: {expr}"

let checkMultiLine src range = function
  | SynExpr.Sequential _ as expr ->
    checkOpeningBracketIsInlineWithLet src range
    collectElementRanges expr |> checkSingleElementPerLine src
  | _ ->
    ()

let check src isArray (fRange: Range) expr =
  let elemRangeAdjusted, hasCommentInFront = adjustRangeByComment fRange expr
  let elemRanges = collectElementRanges expr
  checkCommon src isArray elemRanges fRange elemRangeAdjusted
  checkSymmetry src elemRangeAdjusted fRange hasCommentInFront
  if fRange.StartLine = fRange.EndLine then checkSingleLine src expr
  else checkMultiLine src fRange expr