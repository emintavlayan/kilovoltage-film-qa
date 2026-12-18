module ImportView

open System
open Shared
open Feliz
open ClientState
open ViewComponents

/// Renders the shared acquisition metadata and multi-file selection.
let importForm m dispatch =
    let f = m.Form
    let change next = dispatch (FormChanged next)
    let err target = feedback target m

    let field target label kind value change =
        validatedInput label kind value (err target) change

    let choice target label value options change =
        validatedSelect label value options (err target) change

    let machines = m.Workspace.Machines |> Array.map (fun a -> a.Id, a.Name)

    let beamOptions =
        beams m f.MachineId
        |> Array.map (fun b -> b.Id, sprintf "%d kVp · %s" b.Kvp b.Filter)

    let files =
        if m.File.IsSome then
            Array.append [| m.FileName |] (m.PendingFiles |> Array.map snd)
        else
            [||]

    let named = files |> Array.exists (HistoricalNaming.tryMeasurement >> Option.isSome)

    Html.section [
        prop.className "panel"
        prop.children [
            Html.h2 "Import film"
            if machines.Length = 0 then
                button "Configure machines" true false (fun () -> dispatch (Navigate Machines))
            else
                Html.div [
                    prop.className "form-grid"
                    prop.children [
                        choice ImportMachine "Machine" f.MachineId machines (fun id ->
                            let next =
                                beams m id
                                |> Array.tryHead
                                |> Option.map (fun b -> b.Id)
                                |> Option.defaultValue ""

                            change { f with MachineId = id; BeamId = next })
                        if not named then
                            choice ImportBeam "Energy / filter" f.BeamId beamOptions (fun id ->
                                change { f with BeamId = id })
                        field ImportDate "Measurement date" "date" f.Date (fun v -> change { f with Date = v })
                        field ImportOperator "Operator" "text" f.Operator (fun v -> change { f with Operator = v })
                        field ImportProtocol "Acquisition protocol ID" "text" f.Protocol (fun v ->
                            change { f with Protocol = v })
                        field ImportDepth "Depth (mm)" "number" f.Depth (fun v -> change { f with Depth = v })
                        field ImportDpi "Known DPI override" "number" f.DpiOverride (fun v ->
                            change { f with DpiOverride = v })
                        select
                            "Anode–cathode direction"
                            f.Orientation
                            [| "Unknown", "Unknown"; "LR", "LR — horizontal"; "TG", "TG — vertical" |]
                            (fun v -> change { f with Orientation = v })
                    ]
                ]

                checkbox "Measured at nominal FSD / SSD" f.AtFsd (fun v -> change { f with AtFsd = v })

                Html.label [
                    prop.className "control file-picker"
                    prop.children [
                        Html.span "Measurement TIFF(s) and optional empty film"
                        Html.input [
                            prop.type' "file"
                            prop.accept ".tif,.tiff,image/tiff"
                            prop.multiple true
                            prop.className (invalidClass (err ImportFiles))
                            prop.custom ("aria-invalid", err ImportFiles <> "")
                            prop.disabled m.Busy
                            prop.onChange (fun (e: Browser.Types.Event) ->
                                let files = selectedFiles e |> Array.map (fun file -> file, fileName file)

                                if files.Length > 0 then
                                    dispatch (SelectedFiles files))
                        ]
                        Html.span [
                            prop.className "muted"
                            prop.text
                                "Select one scan per energy, or multiple named historical TIFFs (e.g. 50kV_2cm016.tif and empty017.tif)."
                        ]
                        validationSlot (err ImportFiles)
                    ]
                ]

                Html.label [
                    prop.className "control folder-picker"
                    prop.children [
                        Html.span "Or select a historical folder"
                        Html.input [
                            prop.type' "file"
                            prop.custom ("webkitdirectory", "")
                            prop.multiple true
                            prop.className (invalidClass (err ImportFiles))
                            prop.custom ("aria-invalid", err ImportFiles <> "")
                            prop.disabled m.Busy
                            prop.onChange (fun (e: Browser.Types.Event) ->
                                let files = selectedFiles e |> Array.map (fun file -> file, fileName file)

                                if files.Length > 0 then
                                    dispatch (SelectedFiles files))
                        ]
                    ]
                ]

                if files.Length > 0 then
                    Html.div [
                        prop.className "batch-list"
                        prop.children [
                            Html.strong (
                                sprintf "%d measurement TIFF%s" files.Length (if files.Length = 1 then "" else "s")
                            )
                            match m.BlankFile with
                            | Some(_, name) -> Html.p ("Shared reference: " + name)
                            | None ->
                                Html.p [
                                    prop.className "muted"
                                    prop.text "Reference: choose an unexposed film area during review."
                                ]
                            for name in files do
                                Html.div [
                                    prop.className "batch-row"
                                    prop.children [
                                        Html.span name
                                        match historicalIdentity m.Workspace f.MachineId name with
                                        | Ok(beam, app) ->
                                            Html.span (sprintf "%d kVp · %s · %s" beam.Kvp beam.Filter app.Name)
                                        | Error _ when files.Length = 1 && not named -> Html.span "Selected beam"
                                        | Error _ ->
                                            Html.span [ prop.className "muted"; prop.text "Unrecognized filename" ]
                                    ]
                                ]
                        ]
                    ]

                Html.details [
                    Html.summary [
                        prop.className (
                            if
                                [ ImportReference; ImportThreshold; ImportCalibrationId; ImportCalibration ]
                                |> List.exists (fun target -> err target <> "")
                            then
                                "summary-invalid"
                            else
                                ""
                        )
                        prop.text "Scan and calibration options"
                    ]
                    Html.div [
                        prop.className "form-grid"
                        prop.children [
                            field ImportReference "Unexposed red mean (optional)" "number" f.Reference (fun v ->
                                change { f with Reference = v })
                            field ImportThreshold "Detection threshold (netOD)" "number" f.Threshold (fun v ->
                                change { f with Threshold = v })
                            field ImportCalibrationId "Calibration ID" "text" f.CalibrationId (fun v ->
                                change { f with CalibrationId = v })
                        ]
                    ]
                    Html.label [
                        prop.className "control"
                        prop.children [
                            Html.span "Dose calibration · netOD, Gy (one pair per line)"
                            Html.textarea [
                                prop.value f.CalibrationText
                                prop.className (invalidClass (err ImportCalibration))
                                prop.custom ("aria-invalid", err ImportCalibration <> "")
                                prop.placeholder "0, 0\n0.1, …"
                                prop.onChange (fun v -> change { f with CalibrationText = v })
                            ]
                            validationSlot (err ImportCalibration)
                        ]
                    ]
                    Html.label [
                        prop.className "control"
                        prop.children [
                            Html.span "Acquisition notes"
                            Html.textarea [ prop.value f.Notes; prop.onChange (fun v -> change { f with Notes = v }) ]
                        ]
                    ]
                ]

                Html.div [
                    prop.className "actions"
                    prop.children [
                        button
                            (if m.BatchTotal > 1 then
                                 "Start historical import"
                             else
                                 "Open TIFF")
                            true
                            (m.Busy || machines.Length = 0)
                            (fun () -> dispatch Upload)
                        if m.File.IsSome then
                            if m.BatchDone > 0 && m.PendingFiles.Length > 0 then
                                button "Skip this TIFF" false m.Busy (fun () -> dispatch SkipFile)

                            button "Clear selection" false m.Busy (fun () -> dispatch CancelQueue)
                    ]
                ]
        ]
    ]

/// Shows the blank film for selecting a common reference point.
let referenceFilmView (draft: Draft) busy message dispatch =
    match draft.ReferenceFilm with
    | None -> Html.none
    | Some reference ->
        let outline =
            match draft.Acquisition.ReferenceRegion with
            | Some(x, y) when draft.Acquisition.ReferenceSource.StartsWith("Dedicated unirradiated TIFF") ->
                let rx, ry =
                    reference.Format.EffectiveDpiX / 25.4, reference.Format.EffectiveDpiY / 25.4

                $"<rect x='{svgNum (x - rx)}' y='{svgNum (y - ry)}' width='{svgNum (2.0 * rx)}' height='{svgNum (2.0 * ry)}' stroke='#f5ff7e' stroke-width='2' vector-effect='non-scaling-stroke' fill='none'/>"
            | _ -> ""

        let markup =
            $"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 {reference.Width} {reference.Height}'><image href='{reference.Preview}' width='{reference.Width}' height='{reference.Height}'/>{outline}</svg>"

        Html.div [
            prop.className "reference-preview"
            prop.children [
                Html.p ("Click unexposed film on " + reference.FileName)
                Html.div [
                    prop.className ("film interactive" + invalidClass message)
                    prop.custom ("aria-invalid", message <> "")
                    prop.dangerouslySetInnerHTML markup
                    prop.onClick (fun e ->
                        if not busy then
                            let xy = clickPoint e reference.Width reference.Height
                            dispatch (SetReference(true, xy[0], xy[1])))
                ]
                validationSlot message
            ]
        ]

/// Shows one stable applicator selector and the current automatically fitted centre.
let private fieldEditor m dispatch (apps: Applicator array) =
    let selection =
        m.Selections |> Array.tryFind (fun s -> s.ApplicatorId = m.ActiveApplicator)

    Html.div [
        Html.div [
            prop.className "tabs compact-tabs"
            prop.children [
                for a in apps do
                    let assigned = m.Selections |> Array.exists (fun s -> s.ApplicatorId = a.Id)

                    Html.button [
                        prop.className (
                            if m.ActiveApplicator = a.Id && not m.ReferenceMode then
                                "selected"
                            else
                                ""
                        )
                        prop.disabled m.Busy
                        prop.text (a.Name + (if assigned then " ✓" else ""))
                        prop.onClick (fun _ -> dispatch (SelectApplicator a.Id))
                    ]
            ]
        ]
        Html.div [
            prop.className "compact-center fitted-center"
            prop.children [
                Html.span [
                    prop.className "muted"
                    prop.text (
                        if m.Busy && m.Operation = CenterFit then
                            "Fitting circular edge…"
                        else
                            match selection with
                            | Some s -> sprintf "Fitted center: %.1f, %.1f px" s.X s.Y
                            | None -> "No center assigned"
                    )
                ]
                button "Clear center" false (m.Busy || selection.IsNone) (fun () ->
                    dispatch (Remove m.ActiveApplicator))
            ]
        ]
    ]

/// Renders the review workspace with the profiles alongside the selected film.
let reviewForm m dispatch (draft: Draft) =
    let apps = applicators m draft.Acquisition.MachineId draft.Acquisition.BeamId

    let beam =
        beams m draft.Acquisition.MachineId
        |> Array.tryFind (fun b -> b.Id = draft.Acquisition.BeamId)

    let activeResult =
        m.Review
        |> Option.bind (fun r -> r.Fields |> Array.tryFind (fun e -> e.Field.Applicator.Id = m.ActiveApplicator))

    let err target = feedback target m

    let filmError =
        if m.ReferenceMode && not m.ReferenceErrorDedicated then
            err ReferenceRoi
        elif not m.ReferenceMode then
            err CenterFit
        else
            ""

    let referenceError = if m.ReferenceErrorDedicated then err ReferenceRoi else ""

    let header =
        match beam with
        | Some b -> sprintf "%d kVp · %s" b.Kvp b.Filter
        | None -> ""

    Html.section [
        prop.className "panel"
        prop.children [
            Html.div [
                prop.className "section-head"
                prop.children [
                    Html.div [
                        Html.h2 draft.FileName
                        Html.div [
                            prop.className "file-meta"
                            prop.children [
                                Html.span header
                                Html.span (
                                    sprintf
                                        "%d-bit × %d · %.0f × %.0f DPI"
                                        draft.Format.BitsPerChannel
                                        draft.Format.ChannelCount
                                        draft.Format.EffectiveDpiX
                                        draft.Format.EffectiveDpiY
                                )
                                if draft.Format.LegacyReasons.Length > 0 then
                                    Html.span [
                                        prop.className "pill legacy"
                                        prop.title (String.concat "; " draft.Format.LegacyReasons)
                                        prop.text "Legacy"
                                    ]
                            ]
                        ]
                    ]
                    if m.BatchTotal > 1 then
                        Html.span [
                            prop.className "batch-count"
                            prop.text (sprintf "%d / %d TIFFs" (m.BatchDone + 1) m.BatchTotal)
                        ]
                ]
            ]
            Html.div [
                prop.className "review-grid"
                prop.children [
                    Html.div [
                        fieldEditor m dispatch apps
                        Html.div [
                            prop.className "actions film-tools"
                            prop.children [
                                button "Find center" (not m.ReferenceMode) m.Busy (fun () ->
                                    dispatch (ReferenceMode false))
                                button "Reference ROI" m.ReferenceMode m.Busy (fun () -> dispatch (ReferenceMode true))
                            ]
                        ]
                        filmView
                            draft
                            apps
                            m.Selections
                            m.ActiveApplicator
                            (not m.Busy)
                            m.ReferenceMode
                            filmError
                            dispatch
                        Html.div [
                            prop.className "film-feedback"
                            prop.children [
                                validationSlot (if filmError <> "" then filmError else "")
                                Html.div [
                                    prop.className "film-hint"
                                    prop.text (
                                        if m.ReferenceMode then
                                            "Click homogeneous unirradiated film."
                                        else
                                            "Click approximately inside the field center to refit."
                                    )
                                ]
                            ]
                        ]
                        Html.div [
                            prop.className "reference-status"
                            prop.children [
                                Html.strong "Reference"
                                if draft.Acquisition.UnexposedRed > 0.0 then
                                    Html.span (
                                        sprintf
                                            "%.1f · %s"
                                            draft.Acquisition.UnexposedRed
                                            draft.Acquisition.ReferenceSource
                                    )
                                else
                                    Html.span "Not selected"
                                match draft.ReferenceFilm with
                                | Some r ->
                                    Html.span [
                                        prop.className "muted"
                                        prop.text (
                                            sprintf
                                                "%d-bit × %d · %.0f × %.0f DPI"
                                                r.Format.BitsPerChannel
                                                r.Format.ChannelCount
                                                r.Format.EffectiveDpiX
                                                r.Format.EffectiveDpiY
                                        )
                                    ]

                                    if r.Format.LegacyReasons.Length > 0 then
                                        Html.span [
                                            prop.className "pill legacy"
                                            prop.title (String.concat "; " r.Format.LegacyReasons)
                                            prop.text "Legacy reference"
                                        ]
                                | None -> Html.none
                            ]
                        ]
                        Html.label [
                            prop.className "control"
                            prop.children [
                                Html.span "Dedicated unirradiated TIFF"
                                Html.input [
                                    prop.type' "file"
                                    prop.accept ".tif,.tiff,image/tiff"
                                    prop.className (invalidClass (err ReferenceFile))
                                    prop.custom ("aria-invalid", err ReferenceFile <> "")
                                    prop.disabled m.Busy
                                    prop.onChange (fun (e: Browser.Types.Event) ->
                                        let file = firstFile e

                                        if not (isNull file) then
                                            dispatch (UploadReference(file, fileName file)))
                                ]
                                validationSlot (err ReferenceFile)
                            ]
                        ]
                        if draft.Acquisition.UnexposedRed = 0.0 || m.ReferenceMode then
                            referenceFilmView draft m.Busy referenceError dispatch
                        else
                            match draft.ReferenceFilm with
                            | Some _ ->
                                Html.details [
                                    Html.summary "Show reference TIFF"
                                    referenceFilmView draft m.Busy referenceError dispatch
                                ]
                            | None -> Html.none
                    ]
                    Html.div [
                        Html.div [
                            prop.className "section-head profile-header"
                            prop.children [
                                Html.h3 (
                                    match activeResult with
                                    | Some e ->
                                        e.Field.Applicator.Name
                                        + (if e.Field.DoseCalibrated then
                                               " · Relative dose"
                                           else
                                               " · Relative netOD")
                                    | None ->
                                        apps
                                        |> Array.tryFind (fun a -> a.Id = m.ActiveApplicator)
                                        |> Option.map (fun a -> a.Name + " · Profiles")
                                        |> Option.defaultValue "Profiles"
                                )
                                button "Export profiles" false activeResult.IsNone (fun () ->
                                    activeResult |> Option.iter (fun e -> exportProfiles e.Field))
                            ]
                        ]
                        match activeResult with
                        | Some e ->
                            let f = e.Field

                            profileChart
                                "LR · horizontal"
                                f.Applicator.DiameterMm
                                f.LR.Profile
                                (e.Comparison |> Option.map (fun c -> c.ReferenceLR))

                            profileChart
                                "TG · vertical"
                                f.Applicator.DiameterMm
                                f.TG.Profile
                                (e.Comparison |> Option.map (fun c -> c.ReferenceTG))
                        | None ->
                            let message =
                                if m.Busy then
                                    "Calculating…"
                                elif draft.Acquisition.UnexposedRed = 0.0 then
                                    "Select the unirradiated reference."
                                else
                                    "Fit the field center."

                            emptyProfileChart "LR · horizontal" message
                            emptyProfileChart "TG · vertical" message
                        Html.div [
                            prop.className "actions"
                            prop.children [
                                actionButton
                                    "Calculate profiles"
                                    false
                                    (m.Busy || m.Selections.Length = 0 || draft.Acquisition.UnexposedRed = 0.0)
                                    (err Profiles)
                                    (fun () -> dispatch ReviewFields)
                                actionButton
                                    (if m.PendingFiles.Length > 0 then
                                         "Save & next TIFF"
                                     else
                                         "Save measurement")
                                    true
                                    (m.Busy || m.Review.IsNone)
                                    (err SaveMeasurement)
                                    (fun () -> dispatch Save)
                                actionButton
                                    (if m.PendingFiles.Length > 0 then "Skip TIFF" else "Discard")
                                    false
                                    m.Busy
                                    (err DiscardMeasurement)
                                    (fun () -> dispatch Discard)
                            ]
                        ]
                        validationSlot (
                            [ err Profiles; err SaveMeasurement; err DiscardMeasurement ]
                            |> List.tryFind ((<>) "")
                            |> Option.defaultValue ""
                        )
                    ]
                ]
            ]
            match activeResult with
            | Some e -> resultTable e
            | None -> Html.none
        ]
    ]