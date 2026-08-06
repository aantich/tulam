module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "project-local-app",
    products = [
        Executable {
            name = "app",
            sourceRoots = ["src"],
            entry = Entry { moduleName = "App.Main", definition = "main" },
            dependencies = ["project-math"]
        }
    ],
    dependencies = [
        Local { name = "project-math", path = "../library" }
    ],
    profiles = [
        Profile {
            name = "development",
            optimization = O2,
            debugInfo = None,
            fpContract = Fast,
            targets = [TargetProfileId { id = "llvm.native" }]
        }
    ],
    defaultProduct = "app",
    defaultProfile = "development"
};
