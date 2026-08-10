/// Standard Raise acceptance across independent error types and nested
/// recovery. One AsEither declaration must instantiate from each handled row.

type C42ParseError = C42ParseError * input:String;
type C42RangeError = C42RangeError * number:Int;

function c42_parse_failure()
    : Eff { raise:Raise(C42ParseError) } Int =
    raise(C42ParseError("not-an-int"));

function c42_range_failure()
    : Eff { raise:Raise(C42RangeError) } String =
    raise(C42RangeError(99));

function c42_nested()
    : Eff { outer:Raise(C42RangeError) } Int = action {
    parsed = handle c42_parse_failure() with AsEither;
    match parsed
    | Left(C42ParseError(input)) ->
        if input == "not-an-int" then 7 else raise(C42RangeError(1))
    | Right(result) -> result
};

function run_all() : Eff { console:Console } Unit = action {
    parseResult = handle c42_parse_failure() with AsEither;
    if match parseResult
       | Left(C42ParseError(input)) -> input == "not-an-int"
       | Right(_) -> False
    then putStrLn("  PASS: generic Raise catches parse error")
    else putStrLn("  FAIL: generic Raise catches parse error");

    rangeResult = handle c42_range_failure() with AsEither;
    if match rangeResult
       | Left(C42RangeError(number)) -> number == 99
       | Right(_) -> False
    then putStrLn("  PASS: generic Raise catches range error")
    else putStrLn("  FAIL: generic Raise catches range error");

    nestedResult = handle c42_nested() with AsEither;
    if match nestedResult | Right(result) -> result == 7 | Left(_) -> False
    then putStrLn("  PASS: nested recovery preserves distinct rows")
    else putStrLn("  FAIL: nested recovery preserves distinct rows")
};
