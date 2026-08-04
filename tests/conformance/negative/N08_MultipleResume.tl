effect N08Affine = {
    function choose() : Int
};

handler N08Bad : N08Affine = {
    function choose() = let first = resume(1) in resume(2)
};
