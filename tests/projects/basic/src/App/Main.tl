module App.Main;

import App.Math;

function importedProjectEquivalence() : ProjectEquiv(Int) = ProjectEquiv(
    projectForward,
    projectBackward,
    projectLeftInverse,
    projectRightInverse
);

function main() : Int = projectApply(importedProjectEquivalence(), projectAnswer());
