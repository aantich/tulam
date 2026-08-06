module Project;

import Tulam.Build.V1;

function targetId(targetName:String) : TargetProfileId =
    TargetProfileId { id = targetName };

value nativeProfile : Profile = Profile {
    name = "development",
    optimization = O2,
    debugInfo = LineTables,
    fpContract = Off,
    targets = [targetId("llvm.native")]
};

value project : Project = Project {
    name = "project-basic",
    products = [
        Executable {
            name = "app",
            sourceRoots = ["src"],
            entry = Entry { moduleName = "App.Main", definition = "main" },
            dependencies = []
        },
        TestSuite {
            name = "tests",
            sourceRoots = ["src", "test"],
            entry = Entry { moduleName = "Test.Main", definition = "main" },
            dependencies = []
        },
        Benchmark {
            name = "benchmark",
            sourceRoots = ["src", "test"],
            entry = Entry { moduleName = "Test.Main", definition = "main" },
            dependencies = []
        }
    ],
    dependencies = [],
    profiles = [nativeProfile],
    defaultProduct = "app",
    defaultProfile = "development"
};
