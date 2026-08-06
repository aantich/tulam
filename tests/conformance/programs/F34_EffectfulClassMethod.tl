/// Class methods and first-class closures retain latent effect rows. A lexical
/// handler observes operations reached through either dispatch path.

effect F34Read = {
    function f34_read() : Int
};

handler F34Constant(constant:Int) : F34Read = {
    function f34_read() = resume(constant)
};

class F34Counter(offset:Int) = {
    function current(self:Self) : Eff { read:F34Read } Int =
        f34_read() + self.offset
};

function f34_apply(reader:Unit -> Eff { | e } Int) : Eff { | e } Int =
    reader(Unit);

function f34_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    counter = F34Counter.new(2);
    f34_assert("effectful class method",
        (handle counter.current() with F34Constant(40)) == 42);
    f34_assert("effectful method through closure",
        (handle f34_apply(fn(ignored:Unit) : Eff { read:F34Read } Int =
            counter.current()) with F34Constant(40)) == 42);
};
