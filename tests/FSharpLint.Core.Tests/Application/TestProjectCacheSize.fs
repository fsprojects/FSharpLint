module FSharpLint.Core.Tests.TestProjectCacheSize

open FSharp.Compiler.CodeAnalysis
open FSharpLint.Application.Lint
open NUnit.Framework

let private checker = FSharpChecker.Create()

let private project name references =
    let options = checker.GetProjectOptionsFromCommandLineArgs(name + ".fsproj", [||])
    { options with ReferencedProjects = references }

let private reference (dependency: FSharpProjectOptions) =
    FSharpReferencedProject.FSharpReference(System.IO.Path.ChangeExtension(dependency.ProjectFileName, ".dll"), dependency)

[<Test>]
let ``A standalone project needs one builder`` () =
    Assert.AreEqual(1, projectCacheSize (project "Root" [||]))

[<Test>]
let ``Count transitive F# dependencies once and exclude binary references`` () =
    let branch name = project name [| reference (project "Shared" [||]) |]
    let reader = DelayedILModuleReader("Other.dll", fun _ -> None)
    let binary = FSharpReferencedProject.PEReference((fun () -> System.DateTime.MinValue), reader)
    let root = project "Root" [| reference (branch "Left"); reference (branch "Right"); binary |]
    Assert.AreEqual(4, projectCacheSize root)
