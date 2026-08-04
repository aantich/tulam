infix 4 (<=>);
function (<=>)(left:Int, right:Int) : Bool = left == right;
function n10_bad() : Bool = 1 <=> 2 <=> 3;
