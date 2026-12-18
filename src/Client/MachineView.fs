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

    let field target label kind value change =
        validatedInput label kind value (feedback target m) change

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
                        field CatalogName "Machine name / ID" "text" c.Name (fun v -> change { c with Name = v })
                    field CatalogEnergy "Energy (kVp)" "number" c.Kvp (fun v -> change { c with Kvp = v })
                    field CatalogFilter "Filter / beam quality identifier" "text" c.Filter (fun v ->
                        change { c with Filter = v })
                    field CatalogDiameters "Circular applicator diameters (mm)" "text" c.Diameters (fun v ->
                        change { c with Diameters = v })
                ]
            ]
            actionButton "Register commissioned configuration" true m.Busy (feedback CatalogRegister m) (fun () ->
                dispatch Register)
            validationSlot (feedback CatalogRegister m)
        ]
    ]