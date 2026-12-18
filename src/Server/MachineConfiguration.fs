module MachineConfiguration

open System
open System.IO
open System.Text.Json
open Shared
open Repository

/// Finds a configured machine while accepting the spellings used in earlier local registrations.
let private key (name: string) =
    let normalized = name.Trim().ToLowerInvariant().Replace(" ", "").Replace("-", "")

    if normalized = "xstrahl100" then
        "xsrathl100"
    else
        normalized

/// Preserves registered identifiers and adds missing configured combinations.
let merge (registered: Machine) (configured: Machine) =
    let beams =
        configured.Beams
        |> Array.fold
            (fun (beams: Beam array) beam ->
                match
                    beams
                    |> Array.tryFind (fun b ->
                        b.Kvp = beam.Kvp
                        && String.Equals(b.Filter, beam.Filter, StringComparison.OrdinalIgnoreCase))
                with
                | None -> Array.append beams [| beam |]
                | Some existing ->
                    let additions =
                        beam.Applicators
                        |> Array.filter (fun a ->
                            existing.Applicators
                            |> Array.forall (fun old -> abs (old.DiameterMm - a.DiameterMm) > 0.001))

                    beams
                    |> Array.map (fun b ->
                        if b.Id = existing.Id then
                            {
                                b with
                                    Applicators =
                                        Array.append b.Applicators additions |> Array.sortBy (fun a -> a.DiameterMm)
                            }
                        else
                            b))
            registered.Beams

    {
        registered with
            Beams = beams |> Array.sortBy (fun b -> b.Kvp, b.Filter)
    }

/// Loads version-controlled machine definitions into the persistent catalog without replacing IDs.
let seed (store: Store) (path: string) =
    let configured = JsonSerializer.Deserialize<Machine array>(File.ReadAllText path)

    for machine in configured do
        let existing =
            store.Machines()
            |> Array.tryFind (fun m -> m.Id = machine.Id || key m.Name = key machine.Name)

        match existing with
        | None -> store.PutMachine machine
        | Some m -> store.PutMachine(merge m machine)