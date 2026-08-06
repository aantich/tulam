/// An abortive handler may change the handled computation's result type. The
/// operation result type still determines the type expected by its continuation.

effect F36Raise(err:Type) requires Resumption(Abort) = {
    function f36_raise[a:Type](error:err) : a
};

handler F36ToEither : F36Raise(Int) = {
    return(item) = Right(item);
    function f36_raise[a:Type](error:Int) = Left(error)
};

function f36_fail() : Eff { raise:F36Raise(Int) } Int = f36_raise(7);

function f36_after_fail() : Eff { raise:F36Raise(Int) } Int =
    f36_raise(7) + 100;

function f36_transformed() : Either(Int, Int) =
    handle f36_fail() with F36ToEither;

function f36_after_transformed() : Either(Int, Int) =
    handle f36_after_fail() with F36ToEither;

function f36_is_left_seven(candidate:Either(Int, Int)) : Bool = match candidate
    | Left * error -> error == 7
    | Right * item -> False;

function f36_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f36_assert("abortive handler transforms result",
        f36_is_left_seven(f36_transformed()));
    f36_assert("transformed abort skips continuation",
        f36_is_left_seven(f36_after_transformed()));
};
