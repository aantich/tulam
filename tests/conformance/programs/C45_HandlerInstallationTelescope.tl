/// Installation telescopes are ordered outermost-to-innermost. Later
/// handlers may use earlier installations, and one installation retains its
/// local state across every request in the enclosed computation.

effect C45Outer = {
    function c45_outer(item:Int) : Int
};

effect C45Inner = {
    function c45_inner(item:Int) : Int
};

handler C45OuterAdd : C45Outer = {
    function c45_outer(item) = resume(item + 1);
    return(item) = item + 2
};

handler C45InnerUsesOuter : C45Inner = {
    function c45_inner(item) = action {
        prepared <- c45_outer(item);
        resume(prepared * 2)
    };
    return(item) = item * 2
};

function c45_ordered()
    : Eff { c45Outer:C45Outer, c45Inner:C45Inner } Int =
    c45_inner(9);

effect C45Counter = {
    function c45_next() : Int
};

handler C45LocalCounter(initial:Int) : C45Counter = {
    let cell = newRef(initial);
    function c45_next() = action {
        current <- readRef(cell);
        writeRef(cell, current + 1);
        resume(current + 1)
    }
};

function c45_two_requests() : Eff { counter:C45Counter } Int = action {
    first <- counter.c45_next();
    second <- counter.c45_next();
    first * 10 + second
};

function c45_effectful_arguments()
    : Eff { mutableRef:MutableRef(Int) } Int =
    (handle counter.c45_next() with {
        counter = C45LocalCounter(40)
    }) + (handle counter.c45_next() with {
        counter = C45LocalCounter(0)
    });

function c45_assert(name:String, condition:Bool)
    : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all()
    : Eff { console:Console, mutableRef:MutableRef(Int) } Unit = action {
    c45_assert("later handler uses earlier installation",
        (handle c45_ordered() with {
            c45Outer = C45OuterAdd,
            c45Inner = C45InnerUsesOuter
        }) == 42);
    c45_assert("one installation persists across requests",
        (handle c45_two_requests() with {
            counter = C45LocalCounter(0)
        }) == 12);
    firstInstallation <- handle counter.c45_next() with {
        counter = C45LocalCounter(40)
    };
    secondInstallation <- handle counter.c45_next() with {
        counter = C45LocalCounter(0)
    };
    c45_assert("separate installations own separate state",
        firstInstallation + secondInstallation == 42);
    effectfulArguments <- c45_effectful_arguments();
    c45_assert("effectful arguments preserve installation order",
        effectfulArguments == 42);
};
