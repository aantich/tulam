/// Phase 5: stable operation identity, row-label qualification, and lexical
/// field/method precedence over a same-spelled row label.

effect P55Left = {
    function p55_read() : Int
};

effect P55Right = {
    function p55_read() : Int
};

handler P55LeftValue : P55Left = {
    function p55_read() = resume(4)
};

handler P55RightValue : P55Right = {
    function p55_read() = resume(2)
};

class P55Reader(stored:Int) = {
    function p55_read(self:Self) : Int = self.stored
};

function p55_both() : Eff { left:P55Left, right:P55Right } Int = action {
    tens <- left.p55_read();
    units <- right.p55_read();
    tens * 10 + units
};

function p55_lexical(left:P55Reader) : Eff { left:P55Left } Int =
    left.p55_read();

function p55_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    p55_assert("qualified same-name operations keep stable identities",
        (handle (handle p55_both() with P55LeftValue)
            with P55RightValue) == 42);
    p55_assert("lexical method lookup precedes row-label lookup",
        (handle p55_lexical(P55Reader.new(42)) with P55LeftValue) == 42);
};
