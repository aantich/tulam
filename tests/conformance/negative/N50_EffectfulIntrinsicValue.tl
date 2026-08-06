effect N50Read = {
    function n50_read() : Int
};

value n50_bad : Eff { read:N50Read } Int = intrinsic;
