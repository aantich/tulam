/// Independent module header, import filtering, open, export, and privacy.

module C16.ModuleSurface;

import Core (Bool, True, False);
import Algebra hiding (Hashable);
open Repr;
export Core (Bool);

private function c16_hidden() : Int = 42;

function c16_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    c16_assert("module surface", if True then c16_hidden() == 42 else False);
};
