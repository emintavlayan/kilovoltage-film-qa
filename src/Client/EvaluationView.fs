module EvaluationView

open System
open Shared
open Feliz
open ClientState
open ViewComponents

/// Renders a saved or provisional scan evaluation.
let evaluationView m dispatch (detail: ScanDetail) =
    match
        detail.Fields
        |> Array.tryFind (fun e -> e.Field.Id = m.ActiveField)
        |> Option.orElse (Array.tryHead detail.Fields)
    with
    | None -> Html.none
    | Some e ->
        let f = e.Field
        let referenceLR = e.Comparison |> Option.map (fun c -> c.ReferenceLR)
        let referenceTG = e.Comparison |> Option.map (fun c -> c.ReferenceTG)
        let apps = detail.Fields |> Array.map (fun r -> r.Field.Applicator)

        Html.section [
            prop.className "panel"
            prop.children [
                Html.div [
                    prop.className "section-head"
                    prop.children [
                        Html.div [
                            Html.h2 (
                                if m.Saved then
                                    "Measurement evaluation"
                                else
                                    "Review calculated results"
                            )
                            Html.p (f.MachineName + " / " + f.BeamLabel + " / " + f.Acquisition.MeasurementDate)
                        ]
                        button "Export profiles" false false (fun () -> exportProfiles f)
                    ]
                ]
                Html.div [
                    prop.className "tabs"
                    prop.children [
                        for item in detail.Fields do
                            Html.button [
                                prop.className (if item.Field.Id = f.Id then "selected" else "")
                                prop.disabled m.Busy
                                prop.onClick (fun _ -> dispatch (FieldSelected item.Field.Id))
                                prop.text item.Field.Applicator.Name
                            ]
                    ]
                ]
                Html.div [
                    prop.className "file-meta"
                    prop.children [
                        Html.span (
                            if f.DoseCalibrated then
                                "Relative dose"
                            else
                                "Relative netOD"
                        )
                        Html.span (
                            sprintf
                                "%d-bit × %d · %.0f × %.0f DPI"
                                f.Format.BitsPerChannel
                                f.Format.ChannelCount
                                f.Format.EffectiveDpiX
                                f.Format.EffectiveDpiY
                        )
                        if f.Format.LegacyReasons.Length > 0 then
                            Html.span [
                                prop.className "pill legacy"
                                prop.title (String.concat "; " f.Format.LegacyReasons)
                                prop.text "Legacy"
                            ]
                    ]
                ]
                Html.p [
                    prop.className "muted"
                    prop.text (
                        sprintf
                            "Protocol: %s · depth %.1f mm · anode–cathode: %s · center: %.3f %s"
                            f.Acquisition.ProtocolId
                            f.Acquisition.DepthMm
                            f.Acquisition.AnodeCathodeAxis
                            f.CenterResponse
                            (if f.DoseCalibrated then "Gy" else "netOD")
                    )
                ]
                Html.div [
                    prop.className "evaluation-grid"
                    prop.children [
                        Html.div [
                            filmView detail.Draft apps detail.Draft.Selections f.Applicator.Id false false "" dispatch
                            Html.p [
                                prop.className "muted"
                                prop.text "Green: nominal diameter · dashed: central 80% · cyan: LR/TG axes"
                            ]
                        ]
                        Html.div [
                            profileChart "LR profile" f.Applicator.DiameterMm f.LR.Profile referenceLR
                            profileChart "TG profile" f.Applicator.DiameterMm f.TG.Profile referenceTG
                            Html.p [
                                prop.className "muted"
                                prop.text
                                    "Teal: current measurement · amber dashed: approved reference · green shaded: nominal central 80%."
                            ]
                        ]
                    ]
                ]
                Html.p [
                    prop.className "muted"
                    prop.text (
                        sprintf
                            "Shared reference: %s · red mean %.2f"
                            f.Acquisition.ReferenceSource
                            f.Acquisition.UnexposedRed
                    )
                ]
                resultTable e
                match e.Comparison with
                | Some c -> Html.p ("Effective baseline: " + c.ReferenceDate)
                | None -> Html.p e.ComparisonNote
                match e.Baseline with
                | Some b ->
                    Html.div [
                        prop.className "baseline"
                        prop.children [
                            Html.div [
                                prop.className "section-head"
                                prop.children [
                                    Html.span ("Baseline approved by " + b.ApprovedBy + " on " + b.ApprovedUtc)
                                    if m.Saved then
                                        clearBaselineButton m f.Id dispatch
                                ]
                            ]
                            if m.Saved then
                                validationSlot (feedback (BaselineClear f.Id) m)
                        ]
                    ]
                | None when m.Saved && f.Acquisition.AnodeCathodeAxis <> "Unknown" ->
                    Html.div [
                        prop.className "baseline"
                        prop.children [
                            Html.h3 (
                                if f.DoseCalibrated then
                                    "Designate as baseline"
                                else
                                    "Designate screening baseline"
                            )
                            Html.p
                                "Use only after independently reviewing commissioning or re-established reference measurements. Effective from the measurement date."
                            validatedInput
                                "Approver name"
                                "text"
                                m.Approver
                                (feedback BaselineApprover m)
                                (ApproverChanged >> dispatch)
                            button "Approve baseline" true m.Busy (fun () -> dispatch ApproveBaseline)
                        ]
                    ]
                | None -> Html.none
            ]
        ]