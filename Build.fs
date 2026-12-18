open Fake.Core
open Fake.IO
open Helpers

initializeContext ()

let serverPath = Path.getFullName "src/Server"
let clientPath = Path.getFullName "src/Client"
let deployPath = Path.getFullName "deploy"

Target.create "RestoreClientDependencies" (fun _ -> run npm [ "ci" ] clientPath)

Target.create "Build" (fun _ -> run dotnet [ "build"; "Application.sln" ] ".")

Target.create "Run" (fun _ ->
    [
        "server", dotnet [ "watch"; "run"; "--no-restore" ] serverPath
        "client", dotnet [ "fable"; "watch"; "-o"; "output"; "-s"; "--run"; "npx"; "vite" ] clientPath
    ]
    |> runParallel)

Target.create "Bundle" (fun _ ->
    Shell.cleanDir deployPath
    run dotnet [ "publish"; "-c"; "Release"; "-o"; deployPath ] serverPath
    run dotnet [ "fable"; "-o"; "output"; "-s"; "--run"; "npx"; "vite"; "build" ] clientPath)

Target.create "RunTestsHeadless" (fun _ -> run dotnet [ "test"; "Application.sln" ] ".")
Target.create "Format" (fun _ -> run dotnet [ "fantomas"; "." ] ".")

open Fake.Core.TargetOperators

let dependencies = [
    "RestoreClientDependencies" ==> "Build" ==> "Run"
    "RestoreClientDependencies" ==> "Bundle"
]

[<EntryPoint>]
let main args = runOrDefault args