module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "project-math",
    products = [
        Library {
            name = "math",
            sourceRoots = ["src"],
            rootModules = ["Project.Math"],
            dependencies = []
        }
    ],
    dependencies = [],
    profiles = [
        Profile {
            name = "development",
            optimization = O0,
            debugInfo = None,
            fpContract = Off,
            targets = [TargetProfileId { id = "llvm.native" }]
        }
    ],
    defaultProduct = "math",
    defaultProfile = "development"
};
