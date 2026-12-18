module Index

open Feliz
open ClientState
open ImportView
open MachineView
open HistoryView
open MethodsView

/// Initializes the client model.
let init = ClientState.init

/// Updates the application model.
let update = ClientState.update

/// Renders the complete responsive SAFE application.
let view m dispatch =
    Html.div [
        prop.className "app"
        prop.children [
            Html.header [
                Html.div [
                    prop.className "brand"
                    prop.children [
                        Html.div [ prop.className "brand-mark"; prop.text "kV" ]
                        Html.div [
                            Html.h1 "Kilovoltage Therapy Film QA"
                            Html.p "Film profiles · circular applicators · longitudinal QA"
                        ]
                    ]
                ]
                Html.nav [
                    for page, label in
                        [
                            Import, "Import"
                            History, "History"
                            Machines, "Machines"
                            Methods, "Methods"
                        ] do
                        Html.button [
                            prop.className (if m.Page = page then "nav-active" else "")
                            prop.disabled m.Busy
                            prop.text label
                            prop.onClick (fun _ -> dispatch (Navigate page))
                        ]
                ]
            ]
            Html.main [
                Html.div [
                    prop.className "workspace-head"
                    prop.children [
                        Html.span [ prop.className "eyebrow"; prop.text "LOCAL MEDICAL PHYSICS WORKSPACE" ]
                        Html.span [
                            prop.className "muted"
                            prop.text (
                                $"{m.Workspace.Machines.Length} machines · {m.Workspace.History.Length} approved fields"
                            )
                        ]
                    ]
                ]
                Html.div [
                    prop.className "notice"
                    prop.text "Validation required before clinical use. Screening is not a clinical pass."
                ]
                if m.Busy then
                    Html.div [ prop.className "loading"; prop.text "Processing…" ]
                if m.Error <> "" then
                    Html.div [ prop.className "error"; prop.text m.Error ]
                if m.Notice <> "" then
                    Html.div [ prop.className "notice"; prop.text m.Notice ]
                match m.Page with
                | Import ->
                    match m.Draft with
                    | Some d -> reviewForm m dispatch d
                    | None -> importForm m dispatch
                | History -> historyView m dispatch
                | Machines -> machineView m dispatch
                | Methods -> methodsView ()
            ]
        ]
    ]