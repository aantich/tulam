/// Negative test: one function-negative edge makes the complete mutually
/// recursive component non-positive.

type MutualLeft = MutualLeftValue * next:(MutualRight -> Int);
type MutualRight = MutualRightValue * previous:MutualLeft;
