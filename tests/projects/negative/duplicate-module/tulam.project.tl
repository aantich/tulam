module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "invalid-duplicate",
    products = [
        Library {
            name = "library",
            sourceRoots = ["src-a", "src-b"],
            rootModules = ["Shared"],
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
    defaultProduct = "library",
    defaultProfile = "development"
};
