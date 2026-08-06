/// A handler installation has at most one finalizer.

effect N44Read = {
    function n44_read() : Int
};

handler N44DuplicateFinally : N44Read = {
    finally() = Unit;
    finally() = Unit;
    function n44_read() = resume(1)
};
