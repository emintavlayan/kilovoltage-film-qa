module Server

open System
open System.IO
open SAFE
open Saturn
open Shared

let private dataLocation =
    match Environment.GetEnvironmentVariable("KVQA_DATA_DIR") with
    | null
    | "" ->
        Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData), "kilovoltage-film-qa")
    | path -> path

let private store = Repository.Store(Path.Combine(dataLocation, "qa.sqlite"))

// Seed the version-controlled catalog; preserve locally registered IDs and historical links.
do MachineConfiguration.seed store (Path.Combine(AppContext.BaseDirectory, "machines.json"))

/// Serializes storage mutations within the process and returns errors to the client.
let private gate = obj ()

/// Runs a workflow at the server boundary without exposing stack traces.
let private safely work = async {
    return
        lock gate (fun () ->
            try
                work ()
            with
            | :? FormatException -> Error "Invalid encoded file or numeric data."
            | e ->
                eprintfn "QA workflow failed: %s" e.Message
                Error "The server could not complete the operation. Check the server log and input.")
}

/// Exposes the application workflows through strongly typed SAFE remoting.
let qaApi _ : IQaApi = {
    load = fun () -> safely (fun () -> Ok(Workflow.workspace store))
    registerMachine = fun request -> safely (fun () -> Workflow.register store request)
    addBeam = fun request -> safely (fun () -> Workflow.addBeam store request)
    importFilm = fun request -> safely (fun () -> Workflow.importFilm store request)
    uploadReference = fun request -> safely (fun () -> Workflow.uploadReference store request)
    setReference = fun request -> safely (fun () -> Workflow.setReference store request)
    refineCenter = fun request -> safely (fun () -> Workflow.refineCenter store request)
    review = fun request -> safely (fun () -> Workflow.review store request)
    save = fun request -> safely (fun () -> Workflow.save store request)
    discard =
        fun id ->
            safely (fun () ->
                if store.Discard id then
                    Ok()
                else
                    Error "Only pending drafts can be discarded.")
    getScan = fun id -> safely (fun () -> Workflow.getScan store id)
    approveBaseline = fun request -> safely (fun () -> Workflow.approve store request)
    clearBaseline = fun id -> safely (fun () -> Workflow.clearBaseline store id)
    deleteField = fun id -> safely (fun () -> Workflow.deleteField store id)
}

let webApp = Api.make qaApi

let private listenUrl =
    match Environment.GetEnvironmentVariable("KVQA_LISTEN_URL") with
    | null
    | "" -> "http://127.0.0.1:5000"
    | configured -> configured

let app = application {
    url listenUrl
    use_router webApp
    memory_cache
    use_static "public"
    use_gzip
}

[<EntryPoint>]
let main _ =
    run app
    0