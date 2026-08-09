/// Portable validated canonical UTF-8 text.
module Utf8;
import Core;
import Byte;
import Algebra;
import String;
import Morphism;
import Repr;
import Instances;
import Collection;

/// The representation is hidden; only validation and String encoding can
/// construct a item through the public API.
opaque type Utf8 = Array(Byte);

type Utf8ErrorKind =
      Utf8InvalidLeadingByte
    + Utf8UnexpectedContinuation
    + Utf8TruncatedSequence
    + Utf8OverlongEncoding
    + Utf8SurrogateScalar
    + Utf8ScalarOutOfRange;

type Utf8Error = Utf8Error * byteOffset:Int * kind:Utf8ErrorKind;

/// Copy the canonical bytes out of a validated item.
function utf8Bytes(item:Utf8) : Array(Byte) = intrinsic;

/// Encode semantic text as canonical UTF-8.
function encodeUtf8(item:String) : Utf8 = intrinsic;

/// Decode validated UTF-8 into semantic text.
function decodeUtf8(item:Utf8) : String = intrinsic;

/// Provider primitive used only after the portable validator succeeds.
private function utf8AssumeValid(bytes:Array(Byte)) : Utf8 = intrinsic;

private function utf8ByteAt(bytes:Array(Byte), position:Int) : Int =
    byteToInt(index(bytes, position));

private function utf8IsContinuation(item:Int) : Bool =
    if item >= 128 then item <= 191 else False;

private function utf8Failure(position:Int, kind:Utf8ErrorKind) : Maybe(Utf8Error) =
    Just(Utf8Error(position, kind));

private function utf8CheckContinuation(bytes:Array(Byte), position:Int, next:Int, fuel:Nat)
    : Maybe(Utf8Error) =
    if utf8IsContinuation(utf8ByteAt(bytes, position))
    then utf8ValidateFrom(bytes, next, fuel)
    else utf8Failure(position, Utf8UnexpectedContinuation);

private function utf8CheckTwo(bytes:Array(Byte), position:Int, fuel:Nat) : Maybe(Utf8Error) =
    if position + 1 >= size(bytes)
    then utf8Failure(position, Utf8TruncatedSequence)
    else utf8CheckContinuation(bytes, position + 1, position + 2, fuel);

private function utf8CheckThree(bytes:Array(Byte), position:Int, secondMin:Int, secondMax:Int,
                        failure:Utf8ErrorKind, fuel:Nat) : Maybe(Utf8Error) =
    if position + 2 >= size(bytes)
    then utf8Failure(position, Utf8TruncatedSequence)
    else
        let second = utf8ByteAt(bytes, position + 1) in
        if second < secondMin then match failure
            | Utf8UnexpectedContinuation -> utf8Failure(position + 1, failure)
            | _ -> utf8Failure(position, failure)
        else if second > secondMax then match failure
            | Utf8UnexpectedContinuation -> utf8Failure(position + 1, failure)
            | _ -> utf8Failure(position, failure)
        else if not(utf8IsContinuation(utf8ByteAt(bytes, position + 2)))
            then utf8Failure(position + 2, Utf8UnexpectedContinuation)
            else utf8ValidateFrom(bytes, position + 3, fuel);

private function utf8CheckFour(bytes:Array(Byte), position:Int, secondMin:Int, secondMax:Int,
                       failure:Utf8ErrorKind, fuel:Nat) : Maybe(Utf8Error) =
    if position + 3 >= size(bytes)
    then utf8Failure(position, Utf8TruncatedSequence)
    else
        let second = utf8ByteAt(bytes, position + 1) in
        if second < secondMin then match failure
            | Utf8UnexpectedContinuation -> utf8Failure(position + 1, failure)
            | _ -> utf8Failure(position, failure)
        else if second > secondMax then match failure
            | Utf8UnexpectedContinuation -> utf8Failure(position + 1, failure)
            | _ -> utf8Failure(position, failure)
        else if not(utf8IsContinuation(utf8ByteAt(bytes, position + 2)))
            then utf8Failure(position + 2, Utf8UnexpectedContinuation)
        else if not(utf8IsContinuation(utf8ByteAt(bytes, position + 3)))
            then utf8Failure(position + 3, Utf8UnexpectedContinuation)
            else utf8ValidateFrom(bytes, position + 4, fuel);

private function utf8ValidateFrom(bytes:Array(Byte), position:Int, fuel:Nat) : Maybe(Utf8Error) =
    match fuel
    | Z -> if position >= size(bytes) then Nothing
        else utf8Failure(position, Utf8InvalidLeadingByte)
    | Succ(rest) ->
        if position >= size(bytes) then Nothing
        else
            let lead = utf8ByteAt(bytes, position) in
            if lead <= 127 then utf8ValidateFrom(bytes, position + 1, rest)
            else if lead >= 194 then
                if lead <= 223 then utf8CheckTwo(bytes, position, rest)
                else if lead == 224 then utf8CheckThree(bytes, position, 160, 191, Utf8OverlongEncoding, rest)
                else if lead <= 236 then utf8CheckThree(bytes, position, 128, 191, Utf8UnexpectedContinuation, rest)
                else if lead == 237 then utf8CheckThree(bytes, position, 128, 159, Utf8SurrogateScalar, rest)
                else if lead <= 239 then utf8CheckThree(bytes, position, 128, 191, Utf8UnexpectedContinuation, rest)
                else if lead == 240 then utf8CheckFour(bytes, position, 144, 191, Utf8OverlongEncoding, rest)
                else if lead <= 243 then utf8CheckFour(bytes, position, 128, 191, Utf8UnexpectedContinuation, rest)
                else if lead == 244 then utf8CheckFour(bytes, position, 128, 143, Utf8ScalarOutOfRange, rest)
                else if lead <= 247 then utf8Failure(position, Utf8ScalarOutOfRange)
                else utf8Failure(position, Utf8InvalidLeadingByte)
            else if lead >= 128 then
                if lead <= 191 then utf8Failure(position, Utf8UnexpectedContinuation)
                else utf8Failure(position, Utf8OverlongEncoding)
            else utf8Failure(position, Utf8InvalidLeadingByte);

/// Validate arbitrary bytes and retain their exact canonical encoding.
function utf8FromBytes(bytes:Array(Byte)) : Either(Utf8Error, Utf8) =
    match utf8ValidateFrom(bytes, 0, (size(bytes) + 1) as Nat)
    | Nothing -> Right(utf8AssumeValid(bytes))
    | Just(error) -> Left(error);

private function utf8MapText(item:Maybe(String)) : Maybe(Utf8) = match item
    | Nothing -> Nothing
    | Just(text) -> Just(encodeUtf8(text));

// Concrete String adapters keep overloaded Textual member names from
// recursively selecting the Utf8 member currently being defined.
private function utf8StringEquals(left:String, right:String) : Bool = left == right;
private function utf8StringConcat(left:String, right:String) : String = concat(left, right);
private function utf8StringLength(item:String) : Int = length(item);
private function utf8StringByteLength(item:String) : Int = utf8ByteLength(item);
private function utf8StringCharAt(item:String, position:Int) : Maybe(Char) =
    charAt(item, position);
private function utf8StringSlice(item:String, start:Int, end:Int) : Maybe(String) =
    slice(item, start, end);
private function utf8StringIndexOf(item:String, needle:String) : Maybe(Int) =
    indexOf(item, needle);
private function utf8StringFromChar(item:Char) : String = fromChar(item);
private function utf8StringCompare(left:String, right:String) : Ordering = compare(left, right);
private function utf8StringShow(item:String) : String = show(item);
private function utf8StringHash(item:String) : Int = hash(item);

instance Textual(Utf8) = {
    function concat(left:Utf8, right:Utf8) : Utf8 =
        encodeUtf8(utf8StringConcat(decodeUtf8(left), decodeUtf8(right)));
    function length(item:Utf8) : Int = utf8StringLength(decodeUtf8(item));
    function utf8ByteLength(item:Utf8) : Int = utf8StringByteLength(decodeUtf8(item));
    function charAt(item:Utf8, position:Int) : Maybe(Char) =
        utf8StringCharAt(decodeUtf8(item), position);
    function slice(item:Utf8, start:Int, end:Int) : Maybe(Utf8) =
        utf8MapText(utf8StringSlice(decodeUtf8(item), start, end));
    function indexOf(item:Utf8, needle:Utf8) : Maybe(Int) =
        utf8StringIndexOf(decodeUtf8(item), decodeUtf8(needle));
    function fromChar(item:Char) : Utf8 = encodeUtf8(utf8StringFromChar(item))
};

instance Eq(Utf8) = {
    function (==)(left:Utf8, right:Utf8) : Bool =
        utf8StringEquals(decodeUtf8(left), decodeUtf8(right))
};

instance Ord(Utf8) = {
    function compare(left:Utf8, right:Utf8) : Ordering =
        utf8StringCompare(decodeUtf8(left), decodeUtf8(right))
};

instance Show(Utf8) = {
    function show(item:Utf8) : String = utf8StringShow(decodeUtf8(item))
};

instance Hashable(Utf8) = {
    function hash(item:Utf8) : Int = utf8StringHash(decodeUtf8(item))
};

instance Semigroup(Utf8) = {
    function combine(left:Utf8, right:Utf8) : Utf8 = concat(left, right)
};

instance Monoid(Utf8) = {
    value empty : Utf8 = encodeUtf8("")
};

instance FromString(Utf8) = {
    function fromStringLiteral(text:String) : Utf8 = encodeUtf8(text)
};

repr String as Utf8 where {
    function toRepr(item:String) : Utf8 = encodeUtf8(item);
    function fromRepr(item:Utf8) : String = decodeUtf8(item)
};
