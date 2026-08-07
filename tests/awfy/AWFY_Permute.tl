module AWFY_Permute;
import Harness;

// AWFY Permute — Recursive Permutation Generation
// Generates all permutations of n elements, counting via a mutable counter.

function swap(v:MutArray(Int), i:Int, j:Int)
    : Eff { mutableArray:MutableArray(Int) } Unit =
    let { a = mutRead(v, i); b = mutRead(v, j); u = mutWrite(v, i, b) } in
    mutWrite(v, j, a);

function permuteInner(v:MutArray(Int), n:Int, count:Ref(Int))
    : Eff { mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Unit =
    let u0 = modifyRef(count, fn(c) = c + 1) in
    if n == 0 then Unit
    else
        let { n1 = n - 1; u1 = permuteInner(v, n1, count) } in
        permuteLoop(v, n1, n1, count);

function permuteLoop(v:MutArray(Int), n:Int, i:Int, count:Ref(Int))
    : Eff { mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Unit =
    if i < 0 then Unit
    else
        let { u1 = swap(v, n, i); u2 = permuteInner(v, n, count); u3 = swap(v, n, i) } in
        permuteLoop(v, n, i - 1, count);

function benchPermute()
    : Eff { mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Int =
    let { n = 6; v = newMutArray(n, 0); count = newRef(0); u = initPermuteArr(v, 0, n); u2 = permuteInner(v, n, count) } in
    readRef(count);

function initPermuteArr(v:MutArray(Int), i:Int, n:Int)
    : Eff { mutableArray:MutableArray(Int) } Unit =
    if i >= n then Unit
    else
        let u = mutWrite(v, i, i) in
        initPermuteArr(v, i + 1, n);

function verifyPermute()
    : Eff { mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Bool =
    benchPermute() == 8660;

function benchIter(name:String, n:Int, i:Int, total:Ref(Int))
    : Eff { console:Console, clock:Clock,
            mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Unit =
    if i >= n then Unit
    else
        let {
            start = clockNanos();
            result = benchPermute();
            end = clockNanos();
            elapsed = div(end - start, 1000);
            ok = result == 8660;
            u1 = if ok then Unit else putStrLn("ERROR: verification failed");
            u2 = benchOnce(name, result, elapsed, i);
            u3 = modifyRef(total, fn(t) = t + elapsed)
        } in benchIter(name, n, i + 1, total);

function main()
    : Eff { console:Console, clock:Clock,
            mutableArray:MutableArray(Int), mutableRef:MutableRef(Int) } Unit =
    let {
        u1 = putStrLn("Starting Permute benchmark ...");
        total = newRef(0);
        u2 = benchIter("Permute", 1000, 0, total);
        t = readRef(total)
    } in benchSummary("Permute", t, 1000);
