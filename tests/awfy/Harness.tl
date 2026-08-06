module Harness;

/// Helper: show an Int as a String (avoids implicit-param dispatch issues).
function showInt(n:Int) : String = show(n);

/// Run a single iteration of a benchmark, printing the result in AWFY format.
/// Returns elapsed time in microseconds.
function benchOnce(name:String, result:a, elapsed:Int, iter:Int)
    : Eff { console:Console } Int =
    let {
        u = putStrLn(concat(name, concat(": iterations=1 runtime: ", concat(showInt(elapsed), "us"))))
    } in elapsed;

/// Print the summary line after all iterations.
function benchSummary(name:String, totalUs:Int, numIters:Int)
    : Eff { console:Console } Unit =
    let {
        avg = if numIters > 0 then div(totalUs, numIters) else 0;
        u1 = putStrLn(concat(name,
            concat(": iterations=",
            concat(showInt(numIters),
            concat(" average: ",
            concat(showInt(avg),
            concat("us total: ",
            concat(showInt(totalUs), "us"))))))));
        u2 = putStrLn("");
        u3 = putStrLn(concat("Total Runtime: ", concat(showInt(totalUs), "us")))
    } in Unit;
