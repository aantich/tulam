module AWFY_Mandelbrot;
import Harness;

// AWFY Mandelbrot — Mandelbrot Set Computation
// Escape-time iteration over a grid with bit-packed checksum.

function toFloat(n:Int) : Float64 = (convert(n) : Float64);

function mandelbrotIter(cr:Float64, ci:Float64, zrzr:Float64, zi:Float64, zizi:Float64, i:Int, limit:Int) : Int =
    if i >= limit then 0
    else
        let {
            zr = zrzr - zizi + cr;
            nzi = 2.0 * zr * zi + ci;
            nzrzr = zr * zr;
            nzizi = nzi * nzi;
        } in
        if nzrzr + nzizi > 4.0 then 1
        else mandelbrotIter(cr, ci, nzrzr, nzi, nzizi, i + 1, limit);

function mandelbrotRow(x:Int, y:Int, sz:Int, sum:Ref(Int), byteAcc:Ref(Int), bitNum:Ref(Int))
    : Eff { mutableRef:MutableRef(Int) } Unit =
    if x >= sz then Unit
    else
        let {
            cr = 2.0 * toFloat(x) / toFloat(sz) - 1.5;
            ci = 2.0 * toFloat(y) / toFloat(sz) - 1.0;
            pixel = mandelbrotIter(cr, ci, 0.0, 0.0, 0.0, 0, 50);
            ba = readRef(byteAcc);
            newBa = shiftL(ba, 1) .|. pixel;
            u1 = writeRef(byteAcc, newBa);
            bn = readRef(bitNum) + 1;
            u2 = writeRef(bitNum, bn);
        } in
        let u3 = if bn == 8 then
            let { u4 = modifyRef(sum, fn(s) = xor(s, newBa)); u5 = writeRef(byteAcc, 0) } in
            writeRef(bitNum, 0)
        else Unit in
        mandelbrotRow(x + 1, y, sz, sum, byteAcc, bitNum);

function mandelbrotFlush(sz:Int, sum:Ref(Int), byteAcc:Ref(Int), bitNum:Ref(Int))
    : Eff { mutableRef:MutableRef(Int) } Unit =
    let bn = readRef(bitNum) in
    if bn == 0 then Unit
    else
        let {
            ba = readRef(byteAcc);
            shifted = shiftL(ba, 8 - bn);
            u1 = modifyRef(sum, fn(s) = xor(s, shifted));
            u2 = writeRef(byteAcc, 0);
        } in
        writeRef(bitNum, 0);

function mandelbrotRows(y:Int, sz:Int, sum:Ref(Int), byteAcc:Ref(Int), bitNum:Ref(Int))
    : Eff { mutableRef:MutableRef(Int) } Unit =
    if y >= sz then Unit
    else
        let { u1 = mandelbrotRow(0, y, sz, sum, byteAcc, bitNum); u2 = mandelbrotFlush(sz, sum, byteAcc, bitNum) } in
        mandelbrotRows(y + 1, sz, sum, byteAcc, bitNum);

function mandelbrot(sz:Int) : Eff { mutableRef:MutableRef(Int) } Int =
    let { sum = newRef(0); byteAcc = newRef(0); bitNum = newRef(0); u = mandelbrotRows(0, sz, sum, byteAcc, bitNum) } in
    readRef(sum);

function benchMandelbrot() : Eff { mutableRef:MutableRef(Int) } Int =
    mandelbrot(500);

function verifyMandelbrot() : Eff { mutableRef:MutableRef(Int) } Bool =
    mandelbrot(500) == 191;

function benchIter(name:String, n:Int, i:Int, total:Ref(Int))
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    if i >= n then Unit
    else
        let {
            start = clockNanos();
            result = benchMandelbrot();
            end = clockNanos();
            elapsed = div(end - start, 1000);
            ok = result == 191;
            u1 = if ok then Unit else putStrLn(concat(
                "ERROR: verification failed; expected 191, got ", showInt(result)));
            u2 = benchOnce(name, result, elapsed, i);
            u3 = modifyRef(total, fn(t) = t + elapsed)
        } in benchIter(name, n, i + 1, total);

function main()
    : Eff { console:Console, clock:Clock, mutableRef:MutableRef(Int) } Unit =
    let {
        u1 = putStrLn("Starting Mandelbrot benchmark ...");
        total = newRef(0);
        u2 = benchIter("Mandelbrot", 3, 0, total);
        t = readRef(total)
    } in benchSummary("Mandelbrot", t, 3);
