module MachineView

open System
open Shared
open Feliz
open ClientState
open ViewComponents

/// Renders the append-only clinical machine catalog editor.
let machineView m dispatch =
    let c = m.Catalog
    let change next = dispatch (CatalogChanged next)

    Html.section [
        prop.className "panel"
        prop.children [
            Html.h2 "Machine configuration"
            Html.p
                "Register actual commissioned kilovoltage therapy equipment. Each energy/filter combination has its own applicator list."
            for machine in m.Workspace.Machines do
                Html.div [
                    prop.className "catalog"
                    prop.children [
                        Html.h3 machine.Name
                        for b in machine.Beams do
                            Html.p (
                                sprintf
                                    "%d kVp · %s — %s"
                                    b.Kvp
                                    b.Filter
                                    (b.Applicators |> Array.map (fun a -> a.Name) |> String.concat ", ")
                            )
                    ]
                ]
            select
                "Add beam to machine"
                c.MachineId
                (Array.append [| "", "New machine" |] (m.Workspace.Machines |> Array.map (fun a -> a.Id, a.Name)))
                (fun v -> change { c with MachineId = v })
            Html.div [
                prop.className "form-grid"
                prop.children [
                    if c.MachineId = "" then
                        input "Machine name / ID" "text" c.Name (fun v -> change { c with Name = v })
                    input "Energy (kVp)" "number" c.Kvp (fun v -> change { c with Kvp = v })
                    input "Filter / beam quality identifier" "text" c.Filter (fun v -> change { c with Filter = v })
                    input "Circular applicator diameters (mm)" "text" c.Diameters (fun v ->
                        change { c with Diameters = v })
                ]
            ]
            button
                "Register commissioned configuration"
                true
                (m.Busy || c.Filter = "" || c.Kvp = "" || (c.MachineId = "" && c.Name = ""))
                (fun () -> dispatch Register)
        ]
    ]