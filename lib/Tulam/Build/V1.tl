module Tulam.Build.V1;

import Core;

/// Stable identifier of a compiler or execution target profile.
type TargetProfileId = TargetProfileId * id:String;

/// A product entry point is resolved only after the project module graph exists.
type Entry = Entry * moduleName:String * definition:String;

type Optimization = O0 + O1 + O2 + O3;
type DebugInfo = None + LineTables + Full;
type FPContract = Off + Fast;

type Profile =
    Profile
      * name:String
      * optimization:Optimization
      * debugInfo:DebugInfo
      * fpContract:FPContract
      * targets:Array(TargetProfileId);

type Product =
    Library
      * name:String
      * sourceRoots:Array(String)
      * rootModules:Array(String)
      * dependencies:Array(String)
  + Executable
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String)
  + TestSuite
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String)
  + Benchmark
      * name:String
      * sourceRoots:Array(String)
      * entry:Entry
      * dependencies:Array(String);

type Dependency =
    Local
      * name:String
      * path:String
  + GitPinned
      * name:String
      * url:String
      * revision:String
      * subdirectory:Maybe(String);

type Project =
    Project
      * name:String
      * products:Array(Product)
      * dependencies:Array(Dependency)
      * profiles:Array(Profile)
      * defaultProduct:String
      * defaultProfile:String;
