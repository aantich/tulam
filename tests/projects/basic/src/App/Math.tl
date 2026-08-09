module App.Math;

type ProjectEquiv(a:Type) =
    forward:(a -> a)
  * backward:(a -> a)
  * leftInverse:((x:a) -> PropEq(a, backward(forward(x)), x))
  * rightInverse:((x:a) -> PropEq(a, forward(backward(x)), x));

function projectForward(item:Int) : Int = item;
function projectBackward(item:Int) : Int = item;

function projectLeftInverse(item:Int)
    : PropEq(Int, projectBackward(projectForward(item)), item) = Refl;

function projectRightInverse(item:Int)
    : PropEq(Int, projectForward(projectBackward(item)), item) = Refl;

function projectEquivalence() : ProjectEquiv(Int) = ProjectEquiv(
    projectForward,
    projectBackward,
    projectLeftInverse,
    projectRightInverse
);

function projectApply(equivalence:ProjectEquiv(Int), item:Int) : Int =
    equivalence.forward(item);

function projectAnswer() : Int = projectApply(projectEquivalence(), 42);
