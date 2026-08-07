module AWFY_List;
import Harness;

// AWFY List — Linked List Recursion Benchmark
// Purely functional benchmark using tulam's native List type.
// Builds 3 lists, repeatedly applies tail operation, checks result length.

function makeList(n:Int) : List(Int) =
    if n == 0 then Nil
    else Cons(n, makeList(n - 1));

function listLength(xs:List(Int)) : Int = match xs
    | Nil -> 0
    | Cons(h, t) -> 1 + listLength(t);

function listIsNil(xs:List(Int)) : Bool = match xs
    | Nil -> True
    | Cons(h, t) -> False;

function listTail(xs:List(Int)) : List(Int) = match xs
    | Nil -> Nil
    | Cons(h, t) -> t;

function isShorterThan(x:List(Int), y:List(Int)) : Bool =
    if listIsNil(y) then False
    else if listIsNil(x) then True
    else isShorterThan(listTail(x), listTail(y));

function tailFn(x:List(Int), y:List(Int), z:List(Int)) : List(Int) =
    if isShorterThan(y, x) then
        tailFn(tailFn(listTail(x), y, z), tailFn(listTail(y), z, x), tailFn(listTail(z), x, y))
    else z;

function benchList() : Int =
    let result = tailFn(makeList(15), makeList(10), makeList(6)) in
    listLength(result);

function verifyList() : Bool = benchList() == 10;

function benchIter(name:String, n:Int, i:Int, total:Ref(Int))
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    if i >= n then Unit
    else
        let {
            start = clockNanos();
            result = benchList();
            end = clockNanos();
            elapsed = div(end - start, 1000);
            ok = result == 10;
            u1 = if ok then Unit else putStrLn("ERROR: verification failed");
            u2 = benchOnce(name, result, elapsed, i);
            u3 = modifyRef(total, fn(t) = t + elapsed)
        } in benchIter(name, n, i + 1, total);

function main()
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    let {
        u1 = putStrLn("Starting List benchmark ...");
        total = newRef(0);
        u2 = benchIter("List", 1000, 0, total);
        t = readRef(total)
    } in benchSummary("List", t, 1000);
