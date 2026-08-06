module Project;

import Tulam.Build.V1;

value project : Project = Project {
    name = "project-git-app",
    products = [
        Executable {
            name = "app",
            sourceRoots = ["src"],
            entry = Entry { moduleName = "App.Main", definition = "main" },
            dependencies = ["project-math"]
        }
    ],
    dependencies = [
        GitPinned {
            name = "project-math",
            url = "__GIT_URL__",
            revision = "__GIT_REVISION__",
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
