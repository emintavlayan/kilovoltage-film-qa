module HistoryView

open System
open Shared
open Feliz
open ClientState
open ViewComponents
open EvaluationView

/// Builds the history workspace with combination filters and persisted evaluations.
let historyView m dispatch =
    let matches =
        m.Workspace.History
        |> Array.filter (fun e ->
            let a = e.Field.Acquisition

            (m.HistoryMachine = "" || a.MachineId = m.HistoryMachine)
            && (m.HistoryBeam = "" || a.BeamId = m.HistoryBeam)
            && (m.HistoryApplicator = "" || e.Field.Applicator.Id = m.HistoryApplicator))

    Html.div [
        Html.section [
            prop.className "panel"
            prop.children [
                Html.div [
                    prop.className "section-head"
                    prop.children [
                        Html.h2 "Measurement history"
                        button "Export metrics" false (matches.Length = 0) (fun () -> exportMetrics matches)
                    ]
                ]
                Html.div [
                    prop.className "form-grid"
                    prop.children [
                        select
                            "Machine"
                            m.HistoryMachine
                            (Array.append
                                [| "", "All machines" |]
                                (m.Workspace.Machines |> Array.map (fun a -> a.Id, a.Name)))
                            (fun v -> dispatch (HistoryFilter(v, "", "")))
                        select
                            "Energy / filter"
                            m.HistoryBeam
                            (Array.append
                                [| "", "All beams" |]
                                (beams m m.HistoryMachine
                                 |> Array.map (fun b -> b.Id, sprintf "%d kVp · %s" b.Kvp b.Filter)))
                            (fun v -> dispatch (HistoryFilter(m.HistoryMachine, v, "")))
                        select
                            "Applicator"
                            m.HistoryApplicator
                            (Array.append
                                [| "", "All applicators" |]
                                (applicators m m.HistoryMachine m.HistoryBeam
                                 |> Array.map (fun a -> a.Id, a.Name)))
                            (fun v -> dispatch (HistoryFilter(m.HistoryMachine, m.HistoryBeam, v)))
                    ]
                ]
                if matches.Length = 0 then
                    Html.p [
                        prop.className "muted"
                        prop.text "No approved measurements match these filters."
                    ]
                else
                    Html.div [
                        prop.className "table-scroll"
                        prop.children [
                            Html.table [
                                Html.thead [
                                    Html.tr [
                                        for h in
                                            [
                                                "Date"
                                                "Machine"
                                                "Beam"
                                                "Applicator"
                                                "Scan format"
                                                "Uniformity LR / TG"
                                                "Field diameter LR / TG"
                                                "Baseline"
                                                "Δ baseline LR / TG (pp)"
                                                ""
                                            ] do
                                            Html.th h
                                    ]
                                ]
                                Html.tbody [
                                    for e in matches do
                                        let f = e.Field

                                        Html.tr [
                                            Html.td f.Acquisition.MeasurementDate
                                            Html.td f.MachineName
                                            Html.td f.BeamLabel
                                            Html.td f.Applicator.Name
                                            Html.td (
                                                if f.Format.LegacyReasons.Length > 0 then
                                                    "LEGACY"
                                                else
                                                    "Standard"
                                            )
                                            Html.td (
                                                fmt f.LR.HomogeneityPercent + " / " + fmt f.TG.HomogeneityPercent + " %"
                                            )
                                            Html.td (fmt f.LR.DiameterMm + " / " + fmt f.TG.DiameterMm + " mm")
                                            Html.td (
                                                match e.Baseline, e.Comparison with
                                                | Some _, _ ->
                                                    Html.div [
                                                        prop.className "history-baseline"
                                                        prop.children [
                                                            Html.div [
                                                                prop.className "history-actions"
                                                                prop.children [
                                                                    Html.span "Baseline"
                                                                    clearBaselineButton m f.Id dispatch
                                                                ]
                                                            ]
                                                            validationSlot (feedback (BaselineClear f.Id) m)
                                                        ]
                                                    ]
                                                | None, Some c -> Html.span c.ReferenceDate
                                                | _ -> Html.span "—"
                                            )
                                            Html.td (
                                                match e.Comparison with
                                                | Some c -> fmt c.LRMaxDifference + " / " + fmt c.TGMaxDifference
                                                | None -> "—"
                                            )
                                            Html.td [
                                                prop.children [
                                                    let openError = feedback (HistoryOpen f.Id) m
                                                    let deleteError = feedback (HistoryDelete f.Id) m

                                                    Html.div [
                                                        prop.className "history-actions"
                                                        prop.children [
                                                            actionButton "Open" false m.Busy openError (fun () ->
                                                                dispatch (OpenScan(f.ScanId, f.Id)))
                                                            actionButton "Delete" false m.Busy deleteError (fun () ->
                                                                let lastField =
                                                                    m.Workspace.History
                                                                    |> Array.filter (fun row ->
                                                                        row.Field.ScanId = f.ScanId)
                                                                    |> Array.length
                                                                    |> (=) 1

                                                                let identity =
                                                                    String.concat " · " [
                                                                        f.Acquisition.MeasurementDate
                                                                        f.MachineName
                                                                        f.BeamLabel
                                                                        f.Applicator.Name
                                                                    ]

                                                                let consequence =
                                                                    if lastField then
                                                                        "The saved TIFF and any dedicated reference TIFF will also be deleted."
                                                                    else
                                                                        "Other fields from this TIFF will be retained."

                                                                let baseline =
                                                                    if e.Baseline.IsSome then
                                                                        " Its baseline designation will also be cleared."
                                                                    else
                                                                        ""

                                                                confirmHistoryChange
                                                                    ("Permanently delete "
                                                                     + identity
                                                                     + "? "
                                                                     + consequence
                                                                     + baseline)
                                                                    (fun () -> dispatch (DeleteField f.Id)))
                                                        ]
                                                    ]

                                                    validationSlot (
                                                        if deleteError <> "" then deleteError else openError
                                                    )
                                                ]
                                            ]
                                        ]
                                ]
                            ]
                        ]
                    ]
            ]
        ]
        if m.Saved then
            match m.Review with
            | Some d -> evaluationView m dispatch d
            | None -> Html.none
    ]