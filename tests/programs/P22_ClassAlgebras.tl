// P22: Class Algebra (implements) Tests

// Class that implements Show with explicit method body
class Point(px:Int, py:Int) implements Show = {
    function show(self:Point) : String = "Point"
};

// Structural class evidence is an explicit derive instance. Sealing the leaf
// keeps the reflected field shape closed under future subclasses.
sealed class Color(cr:Int, cg:Int, cb:Int) = {
    function display(self:Color) : String = "Color"
};
instance Eq(Color) = derive;

sealed class Tag(tagLabel:String) = {
    function info(self:Tag) : String = self.tagLabel
};
instance Show(Tag) = derive;

// --- Test values ---

// T1: show(Point) via algebra dispatch
function t1() : String = show(Point.new(1, 2));

// T2: Point.show() direct method call
function t2() : String = Point.new(3, 4).show();

// T3: Color structural equality via explicit derive (same values)
function t3() : Bool = Color.new(1, 2, 3) == Color.new(1, 2, 3);

// T4: Color structural equality via explicit derive (different values)
function t4() : Bool = Color.new(1, 2, 3) == Color.new(4, 5, 6);

// T5: Color.display() own method still works
function t5() : String = Color.new(0, 0, 0).display();
