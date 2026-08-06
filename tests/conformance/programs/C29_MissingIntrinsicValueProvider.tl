/// This program is valid Tulam, but native artifact planning must reject it
/// because no native provider implements the reachable intrinsic value.

algebra C29Constant(a:Type) = {
    value c29_value : a
};

instance C29Constant(Int) = {
    value c29_value = intrinsic
};

function run_all() : Int = c29_value;
