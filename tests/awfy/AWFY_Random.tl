module AWFY_Random;

// AWFY Random — LCG pseudo-random number generator
// Used by Bounce and Storage benchmarks.
// Linear congruential generator: (seed * 1309 + 13849) .&. 65535

function randomNext(seed:Ref(Int))
    : Eff { mutableRef:MutableRef(Int) } Int =
    let { s = readRef(seed); ns = (s * 1309 + 13849) .&. 65535; u = writeRef(seed, ns) } in
    ns;
