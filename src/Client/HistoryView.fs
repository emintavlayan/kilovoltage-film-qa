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
                                                | Some _, _ -> "Baseline"
                                                | None, Some c -> c.ReferenceDate
                                                | _ -> "—"
                                            )
                                            Html.td (
                                                match e.Comparison with
                                                | Some c -> fmt c.LRMaxDifference + " / " + fmt c.TGMaxDifference
                                                | None -> "—"
                                            )
                                            Html.td [
                                                prop.children [
                                                    let message =
                                                        if m.ActiveField = f.Id then feedback HistoryOpen m else ""

                                                    actionButton "Open" false m.Busy message (fun () ->
                                                        dispatch (OpenScan(f.ScanId, f.Id)))
                                                ]
                                            ]
                                        ]
                                ]
                            ]
                        ]
                    ]
                validationSlot (feedback HistoryOpen m)
            ]
        ]
        if m.Saved then
            match m.Review with
            | Some d -> evaluationView m dispatch d
            | None -> Html.none
    ]