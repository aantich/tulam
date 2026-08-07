module AWFY_Storage;
import AWFY_Random;
import Harness;

// AWFY Storage — Recursive Tree Building
// Builds a random tree and counts nodes using a mutable counter.

type StorageTree = SLeaf * sz:Int + SBranch * first:StorageTree * second:StorageTree * third:StorageTree * fourth:StorageTree;

function buildTreeDepth(depth:Int, seed:Ref(Int), count:Ref(Int))
    : Eff { mutableRef:MutableRef(Int) } StorageTree =
    let u = modifyRef(count, fn(c) = c + 1) in
    if depth == 1 then
        let r = randomNext(seed) in
        SLeaf(mod(r, 10) + 1)
    else
        let {
            first = buildTreeDepth(depth - 1, seed, count);
            second = buildTreeDepth(depth - 1, seed, count);
            third = buildTreeDepth(depth - 1, seed, count);
            fourth = buildTreeDepth(depth - 1, seed, count);
        } in SBranch(first, second, third, fourth);

function storageChecksum(tree:StorageTree) : Int = match tree
    | SLeaf(sz) -> sz
    | SBranch(first, second, third, fourth) ->
        storageChecksum(first) + storageChecksum(second)
        + storageChecksum(third) + storageChecksum(fourth);

function benchStorage() : Eff { mutableRef:MutableRef(Int) } Int =
    let {
        seed = newRef(74755);
        count = newRef(0);
        tree = buildTreeDepth(7, seed, count);
        checksum = storageChecksum(tree);
    } in if checksum > 0 then readRef(count) else 0;

function verifyStorage() : Eff { mutableRef:MutableRef(Int) } Bool =
    benchStorage() == 5461;

function benchIter(name:String, n:Int, i:Int, total:Ref(Int))
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    if i >= n then Unit
    else
        let {
            start = clockNanos();
            result = benchStorage();
            end = clockNanos();
            elapsed = div(end - start, 1000);
            ok = result == 5461;
            u1 = if ok then Unit else putStrLn("ERROR: verification failed");
            u2 = benchOnce(name, result, elapsed, i);
            u3 = modifyRef(total, fn(t) = t + elapsed)
        } in benchIter(name, n, i + 1, total);

function main()
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    let {
        u1 = putStrLn("Starting Storage benchmark ...");
        total = newRef(0);
        u2 = benchIter("Storage", 100, 0, total);
        t = readRef(total)
    } in benchSummary("Storage", t, 100);
