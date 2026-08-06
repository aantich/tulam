/// Instance intrinsic values may inherit or restate their structure member
/// type. Both remain pure nullary provider obligations.

algebra C28Constants(a:Type) = {
    value c28_first : a;
    value c28_second : a
};

instance C28Constants(Int) = {
    value c28_first = intrinsic;
    value c28_second : Int = intrinsic
};

function run_all() : Unit = Unit;
