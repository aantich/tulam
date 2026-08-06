/// resume is scoped to resumable operation clauses, not return clauses.

effect N45Read = {
    function n45_read() : Int
};

handler N45BadReturn : N45Read = {
    return(item) = resume(item);
    function n45_read() = resume(1)
};
