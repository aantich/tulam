/// Target-independent Unicode text contracts.
///
/// Textual indexes Unicode scalar values. UTF-8 byte counts are exposed only
/// through the explicitly named utf8ByteLength operation.
module String;
import Core;
import Algebra;
import Repr;

/// A scalar-indexed immutable text item.
///
/// Providers implement the seven scalar primitives below. The remaining
/// operations are portable defaults so every representation observes the same
/// semantics; a target may refine any default with an equivalent fast path.
algebra Textual(text:Type) = {
    function concat(left:text, right:text) : text;
    function length(item:text) : Int;
    function utf8ByteLength(item:text) : Int;
    function charAt(item:text, index:Int) : Maybe(Char);
    function slice(item:text, start:Int, end:Int) : Maybe(text);
    function indexOf(item:text, needle:text) : Maybe(Int);
    function fromChar(item:Char) : text;

    function trimAscii(item:text) : text = textualTrimAscii(item);
    function toAsciiUpper(item:text) : text = textualMapChars(item, asciiCharToUpper);
    function toAsciiLower(item:text) : text = textualMapChars(item, asciiCharToLower);
    function startsWith(item:text, prefix:text) : Bool = textualStartsWith(item, prefix);
    function endsWith(item:text, suffix:text) : Bool = textualEndsWith(item, suffix);
    function replace(item:text, old:text, replacement:text) : text =
        textualReplace(item, old, replacement);
    function split(item:text, delimiter:text) : List(text) =
        textualSplit(item, delimiter);
    function join(parts:List(text), separator:text) : text =
        textualJoin(parts, separator);
    function toChars(item:text) : List(Char) = textualToChars(item);

    law concat_associativity(x:text, y:text, z:text) =
        concat(concat(x, y), z) === concat(x, concat(y, z));
    law concat_scalar_length(x:text, y:text) =
        length(concat(x, y)) === length(x) + length(y);
    law concat_utf8_length(x:text, y:text) =
        utf8ByteLength(concat(x, y)) === utf8ByteLength(x) + utf8ByteLength(y)
};

/// Expected-type conversion for source string literals.
/// The input is already a validated semantic String.
algebra FromString(result:Type) = {
    function fromStringLiteral(text:String) : result
};

instance FromString(String) = {
    function fromStringLiteral(text:String) : String = text
};

/// Return the Unicode code point of a scalar item.
function codePoint(item:Char) : Int = intrinsic;

/// Provider-only conversion after the portable scalar checks below.
private function charFromScalarUnchecked(item:Int) : Char = intrinsic;

/// Construct a scalar item, rejecting surrogates and out-of-range integers.
function charFromCodePoint(item:Int) : Maybe(Char) =
    if item < 0 then Nothing
    else if item > 1114111 then Nothing
    else if item >= 55296 then
        if item <= 57343 then Nothing
        else Just(charFromScalarUnchecked(item))
    else Just(charFromScalarUnchecked(item));

/// Checked scalar successor. The surrogate range is skipped.
function nextChar(item:Char) : Maybe(Char) =
    let point = codePoint(item) in
    if point == 1114111 then Nothing
    else if point == 55295 then charFromCodePoint(57344)
    else charFromCodePoint(point + 1);

/// Checked scalar predecessor. The surrogate range is skipped.
function previousChar(item:Char) : Maybe(Char) =
    let point = codePoint(item) in
    if point == 0 then Nothing
    else if point == 57344 then charFromCodePoint(55295)
    else charFromCodePoint(point - 1);

/// ASCII whitespace is HT, LF, VT, FF, CR, or space.
function isAsciiWhitespace(item:Char) : Bool =
    let point = codePoint(item) in
    if point == 32 then True
    else if point >= 9 then point <= 13
    else False;

function isAsciiUpper(item:Char) : Bool =
    let point = codePoint(item) in
    if point >= 65 then point <= 90 else False;

function isAsciiLower(item:Char) : Bool =
    let point = codePoint(item) in
    if point >= 97 then point <= 122 else False;

function asciiCharToUpper(item:Char) : Char =
    if isAsciiLower(item)
    then fromMaybe(item, charFromCodePoint(codePoint(item) - 32))
    else item;

function asciiCharToLower(item:Char) : Char =
    if isAsciiUpper(item)
    then fromMaybe(item, charFromCodePoint(codePoint(item) + 32))
    else item;

private function textualEmpty[text:Type](item:text) : text
    requires Textual(text) =
    match slice(item, 0, 0)
    | Just(empty) -> empty
    | Nothing -> item;

private function textualSliceOrEmpty[text:Type](item:text, start:Int, end:Int) : text
    requires Textual(text) =
    match slice(item, start, end)
    | Just(part) -> part
    | Nothing -> textualEmpty(item);

private function textualSame[text:Type](left:text, right:text) : Bool
    requires Textual(text) =
    if length(left) != length(right) then False
    else match indexOf(left, right)
        | Just(position) -> position == 0
        | Nothing -> False;

private function textualStartsWith[text:Type](item:text, prefix:text) : Bool
    requires Textual(text) =
    match indexOf(item, prefix)
    | Just(position) -> position == 0
    | Nothing -> False;

private function textualEndsWith[text:Type](item:text, suffix:text) : Bool
    requires Textual(text) =
    let { itemLength = length(item); suffixLength = length(suffix) } in
    if suffixLength > itemLength then False
    else textualSame(
        textualSliceOrEmpty(item, itemLength - suffixLength, itemLength), suffix);

private function textualTrimStart[text:Type](item:text, index:Int, fuel:Nat) : Int
    requires Textual(text) = match fuel
    | Z -> index
    | Succ(rest) -> match charAt(item, index)
        | Nothing -> index
        | Just(character) ->
            if isAsciiWhitespace(character)
            then textualTrimStart(item, index + 1, rest)
            else index;

private function textualTrimEnd[text:Type](item:text, end:Int, fuel:Nat) : Int
    requires Textual(text) = match fuel
    | Z -> end
    | Succ(rest) ->
        if end <= 0 then 0
        else match charAt(item, end - 1)
            | Nothing -> end
            | Just(character) ->
                if isAsciiWhitespace(character)
                then textualTrimEnd(item, end - 1, rest)
                else end;

private function textualTrimAscii[text:Type](item:text) : text requires Textual(text) =
    let {
        itemLength = length(item);
        fuel = itemLength as Nat;
        start = textualTrimStart(item, 0, fuel);
        end = textualTrimEnd(item, itemLength, fuel)
    } in
    if start >= end then textualEmpty(item)
    else textualSliceOrEmpty(item, start, end);

private function textualMapCharsFrom[text:Type](item:text, transform:Char -> Char,
                                                index:Int, fuel:Nat) : text
    requires Textual(text) = match fuel
    | Z -> textualEmpty(item)
    | Succ(rest) -> match charAt(item, index)
        | Nothing -> textualEmpty(item)
        | Just(character) -> concat(
            fromChar(transform(character)),
            textualMapCharsFrom(item, transform, index + 1, rest));

private function textualMapChars[text:Type](item:text, transform:Char -> Char) : text
    requires Textual(text) = textualMapCharsFrom(item, transform, 0, length(item) as Nat);

private function textualReplace[text:Type](item:text, old:text, replacement:text) : text
    requires Textual(text) =
    if length(old) == 0 then item
    else textualReplaceWithFuel(item, old, replacement, length(item) as Nat);

private function textualReplaceWithFuel[text:Type](item:text, old:text, replacement:text,
                                                   fuel:Nat) : text
    requires Textual(text) = match fuel
    | Z -> item
    | Succ(restFuel) -> match indexOf(item, old)
        | Nothing -> item
        | Just(position) ->
            let {
                before = textualSliceOrEmpty(item, 0, position);
                rest = textualSliceOrEmpty(item, position + length(old), length(item))
            } in concat(before, concat(replacement,
                textualReplaceWithFuel(rest, old, replacement, restFuel)));

private function textualSplit[text:Type](item:text, delimiter:text) : List(text)
    requires Textual(text) =
    if length(delimiter) == 0 then Cons(item, Nil)
    else textualSplitWithFuel(item, delimiter, length(item) as Nat);

private function textualSplitWithFuel[text:Type](item:text, delimiter:text, fuel:Nat)
    : List(text)
    requires Textual(text) = match fuel
    | Z -> Cons(item, Nil)
    | Succ(restFuel) -> match indexOf(item, delimiter)
        | Nothing -> Cons(item, Nil)
        | Just(position) ->
            let {
                before = textualSliceOrEmpty(item, 0, position);
                rest = textualSliceOrEmpty(item, position + length(delimiter), length(item))
            } in Cons(before, textualSplitWithFuel(rest, delimiter, restFuel));

private function textualJoin[text:Type](parts:List(text), separator:text) : text
    requires Textual(text) = match parts
    | Nil -> textualEmpty(separator)
    | Cons(head, Nil) -> head
    | Cons(head, tail) -> concat(head, concat(separator, textualJoin(tail, separator)));

private function textualToCharsFrom[text:Type](item:text, index:Int, fuel:Nat) : List(Char)
    requires Textual(text) = match fuel
    | Z -> Nil
    | Succ(rest) -> match charAt(item, index)
        | Nothing -> Nil
        | Just(character) ->
            Cons(character, textualToCharsFrom(item, index + 1, rest));

private function textualToChars[text:Type](item:text) : List(Char)
    requires Textual(text) = textualToCharsFrom(item, 0, length(item) as Nat);
