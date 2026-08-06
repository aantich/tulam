module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "invalid-import",
    products = [
        Executable {
            name = "app",
            sourceRoots = ["src"],
            entry = Entry { moduleName = "Main", definition = "main" },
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
    defaultProduct = "app",
    defaultProfile = "development"
};
