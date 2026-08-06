/// Handler operation parameters are inherited from the effect declaration.

effect N32Convert = {
    function n32_convert(item:Int) : Int
};

handler N32WrongArgument : N32Convert = {
    function n32_convert(item:String) = resume(0)
};
