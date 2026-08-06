module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "invalid-unpinned-git",
    products = [
        Executable {
            name = "app",
            sourceRoots = ["src"],
            entry = Entry { moduleName = "Main", definition = "main" },
            dependencies = ["some-library"]
        }
    ],
    dependencies = [
        GitPinned {
            name = "some-library",
            url = "../missing",
            revision = "main",
            subdirectory = Nothing
        }
    ],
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
