module F10.ModuleFilters;

import Core (Bool, True, False);
import Algebra hiding (Hashable);
open Repr;

function f10_public(item:Bool) : Bool = item;

function f10_assert(name:String, condition:Bool) : Eff { console:Console } Unit = action {
    if condition
    then putStrLn(concat("  PASS: ", name))
    else putStrLn(concat("  FAIL: ", name));
};

function run_all() : Eff { console:Console } Unit = action {
    f10_assert("filtered module import", f10_public(True));
};
