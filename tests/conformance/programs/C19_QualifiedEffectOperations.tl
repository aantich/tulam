/// Same-spelled operations are selected by row label and remain distinct under
/// nested handlers. Lexical object lookup takes precedence over row labels.

effect C19Local = {
    function c19_read() : Int
};

effect C19Remote = {
    function c19_read() : Int
};

handler C19LocalValue : C19Local = {
    function c19_read() = resume(4)
};

handler C19RemoteValue : C19Remote = {
    function c19_read() = resume(2)
};

class C19Source(stored:Int) = {
    function c19_read(self:Self) : Int = self.stored
};

function c19_pair() : Eff { local:C19Local, remote:C19Remote } Int = action {
    left <- local.c19_read();
    right <- remote.c19_read();
    left * 10 + right
};

function c19_lexical(local:C19Source) : Eff { local:C19Local } Int =
    local.c19_read();

function c19_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c19_assert("row labels select same-name operations",
        (handle (handle c19_pair() with C19LocalValue)
            with C19RemoteValue) == 42);
    c19_assert("lexical receiver shadows row label",
        (handle c19_lexical(C19Source.new(42)) with C19LocalValue) == 42);
};
