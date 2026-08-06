module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "invalid-path",
    products = [
        Library {
            name = "library",
            sourceRoots = ["src"],
            rootModules = ["Expected"],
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
