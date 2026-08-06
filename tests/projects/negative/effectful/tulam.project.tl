module Project;

import Tulam.Build.V1;

function forbidden() : Eff {} Int = action { 1 };

value project : Project = Project {
    name = "invalid-effectful",
    products = [],
    dependencies = [],
    profiles = [],
    defaultProduct = "",
    defaultProfile = ""
};
