// Scalar-indexed Unicode String demo.

function t1() : Int = utf8ByteLength("Hello");
function t2() : Int = utf8ByteLength(combine("Hello", " World"));
function t3() : Bool = "abc" == "abc";
function t4() : Bool = "abc" != "xyz";
function t5() : Int = length("A\u{E9}\u{1F600}");
function t6() : Bool = startsWith("Hello World", "Hello");
function t7() : Bool = endsWith("Hello World", "World");
function t8() : Maybe(Int) = indexOf("Hello World", "World");
function t9() : Maybe(String) = slice("Hello World", 0, 5);
function t10() : Bool = length("") == 0;
