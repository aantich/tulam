// P13: Intrinsic Completeness Tests

// === Show tests ===
// Test 1: show Int
function showInt() : String = show(42);

// Test 2: show Float64
function showFloat() : String = show(3.14);

// Test 3: show String (with quotes)
function showString() : String = show("hi");

// Test 4: show Char
function showChar() : String = show('A');

// === Char tests ===
// Test 5: Char equality
function charEq() : Bool = 'A' == 'A';

// Test 6: Char inequality
function charNeq() : Bool = 'A' == 'B';

// Test 7: Char less-than
function charLt() : Bool = 'A' < 'B';

// Test 8: Char compare
function charCmp() : Ordering = compare('A', 'B');

// === Checked scalar and Enum(Int) tests ===
// Test 9: succ Int
function succInt() : Int = succ(42);

// Test 10: pred Int
function predInt() : Int = pred(42);

// Test 11: checked Char successor
function succChar() : Maybe(Char) = nextChar('A');

// Test 12: checked Char predecessor
function predChar() : Maybe(Char) = previousChar('B');

// Test 13: Char scalar value
function fromEnumChar() : Int = codePoint('A');

// Test 14: checked Char construction
function toEnumChar() : Maybe(Char) = charFromCodePoint(65);

// === Hashable tests ===
// Test 15: hash Int (identity)
function hashInt() : Int = hash(42);

// Test 16: hash Char
function hashChar() : Int = hash('A');

// === String extended ops ===
// Test 17: checked scalar indexing
function testCharAt() : Maybe(Char) = charAt("hello", 0);

// Test 18: checked scalar slicing
function testSubstring() : Maybe(String) = slice("hello world", 0, 5);

// Test 19: indexOf (found)
function testIndexOf() : Maybe(Int) = indexOf("hello world", "world");

// Test 20: indexOf (not found)
function testIndexOfNot() : Maybe(Int) = indexOf("hello", "xyz");

// Test 21: explicitly ASCII trimming
function testTrim() : String = trimAscii("  hello  ");

// Test 22: explicitly ASCII uppercasing
function testToUpper() : String = toAsciiUpper("hello");

// Test 23: explicitly ASCII lowercasing
function testToLower() : String = toAsciiLower("HELLO");

// Test 24: startsWith
function testStartsWith() : Bool = startsWith("hello world", "hello");

// Test 25: endsWith
function testEndsWith() : Bool = endsWith("hello world", "world");

// Test 26: replace
function testReplace() : String = replace("hello world", "world", "tulam");

// Test 27: scalar and byte lengths are distinct
function testScalarLength() : Int = length("A\u{E9}\u{1F600}");

// Test 28: canonical UTF-8 byte length
function testByteLength() : Int = utf8ByteLength("A\u{E9}\u{1F600}");

// === Array ops ===
// Test 29: array push
function testArrayPush() : Int = size(snoc([1, 2, 3], 4));

// Test 30: array reverse (check size preserved)
function testArrayReverse() : Int = size(reverse([1, 2, 3]));

// Test 31: array range
function testRange() : Int = size(range(0, 5));

// Test 32: error function
function testError() : Int = error("boom");
