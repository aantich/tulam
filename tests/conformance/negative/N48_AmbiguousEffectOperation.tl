/// An unqualified call cannot choose between same-spelled ambient operations.

effect N48Left = {
    function n48_read() : Int
};

effect N48Right = {
    function n48_read() : Int
};

function n48_ambiguous()
    : Eff { left:N48Left, right:N48Right } Int = n48_read();
