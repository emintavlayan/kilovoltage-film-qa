module ImportView

open System
open Shared
open Feliz
open ClientState
open ViewComponents
open EvaluationView

/// Renders the acquisition metadata and TIFF import form.
let importForm m dispatch =
    let f = m.Form
    let change next = dispatch (FormChanged next)
    let machines = m.Workspace.Machines |> Array.map (fun a -> a.Id, a.Name)

    let beamOptions =
        beams m f.MachineId
        |> Array.map (fun b -> b.Id, sprintf "%d kVp · %s" b.Kvp b.Filter)

    let apps = applicators m f.MachineId f.BeamId

    Html.section [
        prop.className "panel"
        prop.children [
            Html.h2 "Import film scan"
            if machines.Length = 0 then
                Html.div [
                    prop.className "warning"
                    prop.children [
                        Html.p "Register your machine and commissioned energy/filter combinations before importing."
                        button "Configure machines" true false (fun () -> dispatch (Navigate Machines))
                    ]
                ]
            else
                Html.p "Select the machine and beam combination for a TIFF containing one or more circular fields."

                Html.div [
                    prop.className "form-grid"
                    prop.children [
                        select "Machine" f.MachineId machines (fun id ->
                            let next =
                                beams m id
                                |> Array.tryHead
                                |> Option.map (fun b -> b.Id)
                                |> Option.defaultValue ""

                            change { f with MachineId = id; BeamId = next })
                        select "Energy / filter" f.BeamId beamOptions (fun id -> change { f with BeamId = id })
                        input "Measurement date" "date" f.Date (fun v -> change { f with Date = v })
                        input "Operator" "text" f.Operator (fun v -> change { f with Operator = v })
                        input "Depth (mm)" "number" f.Depth (fun v -> change { f with Depth = v })
                        input "Acquisition protocol ID" "text" f.Protocol (fun v -> change { f with Protocol = v })
                        select
                            "Anode–cathode direction"
                            f.Orientation
                            [|
                                "Unknown", "Unknown / screening only"
                                "LR", "LR — horizontal"
                                "TG", "TG — vertical"
                            |]
                            (fun v -> change { f with Orientation = v })
                        input "Unexposed red (optional; otherwise select film ROI)" "number" f.Reference (fun v ->
                            change { f with Reference = v })
                        input "Known DPI override (only if needed)" "number" f.DpiOverride (fun v ->
                            change { f with DpiOverride = v })
                        input "Detection threshold (netOD)" "number" f.Threshold (fun v ->
                            change { f with Threshold = v })
                        input "Calibration ID (if dose-calibrated)" "text" f.CalibrationId (fun v ->
                            change { f with CalibrationId = v })
                    ]
                ]

                checkbox "Radiation field measured at nominal FSD / SSD" f.AtFsd (fun value ->
                    change { f with AtFsd = value })

                Html.div [
                    prop.className "chips"
                    prop.children [
                        Html.span "Commissioned applicators"
                        for a in apps do
                            Html.span [ prop.className "chip"; prop.text a.Name ]
                    ]
                ]

                Html.label [
                    prop.className "control"
                    prop.children [
                        Html.span "Dose calibration · netOD, Gy (one pair per line; leave blank for screening)"
                        Html.textarea [
                            prop.value f.CalibrationText
                            prop.placeholder "0, 0\n0.1, …"
                            prop.onChange (fun v -> change { f with CalibrationText = v })
                        ]
                    ]
                ]

                Html.label [
                    prop.className "control"
                    prop.children [
                        Html.span "Acquisition notes (film lot, scanner, scan time, setup)"
                        Html.textarea [ prop.value f.Notes; prop.onChange (fun v -> change { f with Notes = v }) ]
                    ]
                ]

                Html.label [
                    prop.className "control"
                    prop.children [
                        Html.span "TIFF (current protocol: 48-bit RGB / 300 DPI)"
                        Html.input [
                            prop.type' "file"
                            prop.accept ".tif,.tiff,image/tiff"
                            prop.onChange (fun (e: Browser.Types.Event) ->
                                let file = firstFile e

                                if not (isNull file) then
                                    dispatch (SelectedFile(file, fileName file)))
                        ]
                        if m.FileName <> "" then
                            Html.span [ prop.className "muted"; prop.text m.FileName ]
                    ]
                ]

                button "Upload and detect fields" true (m.Busy || m.File.IsNone || apps.Length = 0) (fun () ->
                    dispatch Upload)
        ]
    ]

/// Shows a separately scanned blank film and lets the reviewer choose its common ROI.
let referenceFilmView (draft: Draft) busy dispatch =
    match draft.ReferenceFilm with
    | None -> Html.none
    | Some reference ->
        let outline =
            match draft.Acquisition.ReferenceRegion with
            | Some(x, y) when draft.Acquisition.ReferenceSource.StartsWith("Dedicated unirradiated TIFF") ->
                let rx = reference.Format.EffectiveDpiX / 25.4
                let ry = reference.Format.EffectiveDpiY / 25.4
                $"<rect x='{svgNum (x - rx)}' y='{svgNum (y - ry)}' width='{svgNum (2.0 * rx)}' height='{svgNum (2.0 * ry)}' stroke='#f5ff7e' stroke-width='2' vector-effect='non-scaling-stroke' fill='none'/>"
            | _ -> ""

        let markup =
            $"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 {reference.Width} {reference.Height}'><image href='{reference.Preview}' width='{reference.Width}' height='{reference.Height}'/>{outline}</svg>"

        Html.div [
            Html.h3 ("Dedicated reference: " + reference.FileName)
            Html.p
                "Select an unirradiated area of the same film lot and scan conditions; do not select the scanner background."
            Html.div [
                prop.className "film interactive"
                prop.dangerouslySetInnerHTML markup
                prop.onClick (fun e ->
                    if not busy then
                        let xy = clickPoint e reference.Width reference.Height
                        dispatch (SetReference(true, xy[0], xy[1])))
            ]
        ]

/// Renders the candidate assignment editor and explicit save approval.
let reviewForm m dispatch (draft: Draft) =
    let apps = applicators m draft.Acquisition.MachineId draft.Acquisition.BeamId

    Html.section [
        prop.className "panel"
        prop.children [
            Html.h2 "Review field centers"
            Html.p (
                $"{draft.FileName} · {draft.Width} × {draft.Height} px · {fmt (25.4 / draft.MmPerPixelX)} × {fmt (25.4 / draft.MmPerPixelY)} DPI"
            )
            Html.p (
                sprintf
                    "%d-bit × %d channels · scale: %s"
                    draft.Format.BitsPerChannel
                    draft.Format.ChannelCount
                    draft.Format.ScaleSource
            )
            if draft.Format.LegacyReasons.Length > 0 then
                Html.div [
                    prop.className "warning"
                    prop.text (
                        "LEGACY / NON-STANDARD ACQUISITION — "
                        + String.concat "; " draft.Format.LegacyReasons
                    )
                ]
            for warning in draft.Warnings do
                Html.div [ prop.className "warning"; prop.text warning ]
            Html.div [
                prop.className "review-grid"
                prop.children [
                    Html.div [
                        filmView draft apps m.Selections [||] m.ActiveApplicator (not m.Busy) m.ReferenceMode dispatch
                        Html.p [
                            prop.className "muted"
                            prop.text (
                                if m.ReferenceMode then
                                    "Click a homogeneous unexposed FILM area (not scanner background); a 2 mm square ROI will be measured."
                                else
                                    "Select an applicator, then click its physical center. Amber: fitted candidate circles."
                            )
                        ]
                        Html.p (
                            sprintf
                                "Shared unexposed red mean: %.2f · %s"
                                draft.Acquisition.UnexposedRed
                                draft.Acquisition.ReferenceSource
                        )
                        Html.label [
                            prop.className "control"
                            prop.children [
                                Html.span "Optional dedicated unirradiated TIFF"
                                Html.input [
                                    prop.type' "file"
                                    prop.accept ".tif,.tiff,image/tiff"
                                    prop.disabled m.Busy
                                    prop.onChange (fun (e: Browser.Types.Event) ->
                                        let file = firstFile e

                                        if not (isNull file) then
                                            dispatch (UploadReference(file, fileName file)))
                                ]
                            ]
                        ]
                        referenceFilmView draft m.Busy dispatch
                        button "Select / replace unexposed ROI" false m.Busy (fun () -> dispatch (ReferenceMode true))
                        if m.ReferenceMode && draft.Acquisition.UnexposedRed > 0.0 then
                            button "Cancel reference selection" false m.Busy (fun () -> dispatch (ReferenceMode false))
                    ]
                    Html.div [
                        for a in apps do
                            let existing = m.Selections |> Array.tryFind (fun s -> s.ApplicatorId = a.Id)

                            Html.div [
                                prop.className (
                                    if m.ActiveApplicator = a.Id then
                                        "assignment active"
                                    else
                                        "assignment"
                                )
                                prop.children [
                                    button
                                        (a.Name + (if existing.IsSome then " · assigned" else " · unassigned"))
                                        false
                                        false
                                        (fun () -> dispatch (SelectApplicator a.Id))
                                    select
                                        "Detected candidate"
                                        ""
                                        (Array.append
                                            [| "", "Choose candidate" |]
                                            (draft.Candidates
                                             |> Array.mapi (fun i c ->
                                                 string i,
                                                 $"{i + 1}: {fmt c.DiameterMm} mm · residual {fmt c.FitResidualMm} mm")))
                                        (fun v ->
                                            match Int32.TryParse v with
                                            | true, i when i >= 0 && i < draft.Candidates.Length ->
                                                let c = draft.Candidates[i]

                                                dispatch (
                                                    Assign {
                                                        ApplicatorId = a.Id
                                                        X = c.X
                                                        Y = c.Y
                                                    }
                                                )
                                            | _ -> ())
                                    match existing with
                                    | Some s ->
                                        Html.div [
                                            prop.className "form-grid"
                                            prop.children [
                                                input "Center X (px)" "number" (string s.X) (fun v ->
                                                    let x = number v in

                                                    if not (Double.IsNaN x) then
                                                        dispatch (Assign { s with X = x }))
                                                input "Center Y (px)" "number" (string s.Y) (fun v ->
                                                    let y = number v in

                                                    if not (Double.IsNaN y) then
                                                        dispatch (Assign { s with Y = y }))
                                            ]
                                        ]

                                        button "Omit field" false false (fun () -> dispatch (Remove a.Id))
                                    | None ->
                                        Html.p [
                                            prop.className "muted"
                                            prop.text "Click the image to assign manually."
                                        ]
                                ]
                            ]
                    ]
                ]
            ]
            Html.div [
                prop.className "actions"
                prop.children [
                    button
                        "Calculate review"
                        true
                        (m.Busy || m.Selections.Length = 0 || draft.Acquisition.UnexposedRed = 0.0)
                        (fun () -> dispatch ReviewFields)
                    button "Discard draft" false m.Busy (fun () -> dispatch Discard)
                ]
            ]
            if m.Selections.Length <> apps.Length then
                Html.p [
                    prop.className "warning"
                    prop.text "Partial import: omitted applicators will not be recorded as measured."
                ]
            match m.Review with
            | Some detail ->
                evaluationView m dispatch detail

                checkbox
                    "I have verified the centers, field assignments, acquisition metadata and calculated profiles."
                    m.Confirmed
                    (Confirm >> dispatch)

                button "Approve and save scan" true (m.Busy || not m.Confirmed) (fun () -> dispatch Save)
            | None -> Html.none
        ]
    ]