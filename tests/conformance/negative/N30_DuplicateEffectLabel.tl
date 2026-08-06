/// Effect rows are unordered maps by label, so a label cannot occur twice.

effect N30Read = {
    function n30_read() : Int
};

function n30_duplicate()
    : Eff { read:N30Read, read:N30Read } Int = n30_read();
