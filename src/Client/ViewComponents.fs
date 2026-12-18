module ViewComponents

open System
open Shared
open Feliz
open ClientState

/// Reserves two lines for a field's validation text even when the value is valid.
let validationSlot (message: string) =
    Html.div [
        prop.className "validation-slot"
        prop.custom ("aria-live", "polite")
        prop.title message
        prop.text message
    ]

/// Marks a control invalid while retaining its normal dimensions.
let invalidClass (message: string) =
    if message = "" then "" else " is-invalid"

/// Creates a labeled input with non-shifting validation underneath it.
let validatedInput (label: string) (kind: string) (value: string) (message: string) (change: string -> unit) =
    Html.label [
        prop.className "control validated-control"
        prop.children [
            Html.span label
            Html.input [
                prop.type' kind
                prop.value value
                prop.onChange change
                prop.className (invalidClass message)
                prop.custom ("aria-invalid", message <> "")
            ]
            validationSlot message
        ]
    ]

/// Creates a labeled text input without an editable validation requirement.
let input (label: string) (kind: string) (value: string) (change: string -> unit) =
    Html.label [
        prop.className "control"
        prop.children [
            Html.span label
            Html.input [ prop.type' kind; prop.value value; prop.onChange change ]
        ]
    ]

/// Creates a select with non-shifting validation underneath it.
let validatedSelect
    (label: string)
    (value: string)
    (options: (string * string) array)
    (message: string)
    (change: string -> unit)
    =
    Html.label [
        prop.className "control validated-control"
        prop.children [
            Html.span label
            Html.select [
                prop.value value
                prop.onChange change
                prop.className (invalidClass message)
                prop.custom ("aria-invalid", message <> "")
                prop.children [
                    for id, name in options do
                        Html.option [ prop.value id; prop.text name ]
                ]
            ]
            validationSlot message
        ]
    ]

/// Creates a labeled select for nonvalidated filtering controls.
let select (label: string) (value: string) (options: (string * string) array) (change: string -> unit) =
    Html.label [
        prop.className "control"
        prop.children [
            Html.span label
            Html.select [
                prop.value value
                prop.onChange change
                prop.children [
                    for id, name in options do
                        Html.option [ prop.value id; prop.text name ]
                ]
            ]
        ]
    ]

/// Creates an action button with an optional invalid outline.
let actionButton (label: string) primary disabled (message: string) action =
    Html.button [
        prop.className ((if primary then "primary" else "secondary") + invalidClass message)
        prop.disabled disabled
        prop.custom ("aria-invalid", message <> "")
        prop.title message
        prop.onClick (fun _ -> action ())
        prop.text label
    ]

/// Creates a standard action button with disabled state.
let button label primary disabled action =
    actionButton label primary disabled "" action

/// Requests explicit confirmation before modifying saved history.
let confirmHistoryChange (message: string) action =
    if Browser.Dom.window.confirm message then
        action ()

/// Clears a baseline assignment without deleting the measurement.
let clearBaselineButton (m: Model) fieldId dispatch =
    actionButton "Clear baseline" false m.Busy (feedback (BaselineClear fieldId) m) (fun () ->
        confirmHistoryChange
            "Clear this baseline designation? The measurement stays in History and affected comparisons are recalculated."
            (fun () -> dispatch (ClearBaseline fieldId)))

/// Renders a checkbox with explicit label.
let checkbox (label: string) (value: bool) (change: bool -> unit) =
    Html.label [
        prop.className "check"
        prop.children [
            Html.input [ prop.type' "checkbox"; prop.isChecked value; prop.onCheckedChange change ]
            Html.span label
        ]
    ]

/// Escapes a CSV string cell.
let csvCell (value: string) =
    "\"" + value.Replace("\"", "\"\"") + "\""

/// Exports all numerical metrics and measurement identity from the visible history.
let exportMetrics (evaluations: Evaluation array) =
    let header =
        "measurement_date,machine,beam,applicator,protocol,depth_mm,reference_source,unexposed_red,calibration_id,algorithm,is_dose,bits_per_channel,channels,dpi_x,dpi_y,scale_source,legacy_reasons,lr_homogeneity_pct,tg_homogeneity_pct,lr_size_mm,tg_size_mm,lr_flatness_pct,tg_flatness_pct,lr_symmetry_pp,tg_symmetry_pp,lr_left_penumbra_mm,lr_right_penumbra_mm,tg_left_penumbra_mm,tg_right_penumbra_mm,baseline_date,lr_baseline_difference_pp,tg_baseline_difference_pp"

    let rows =
        evaluations
        |> Array.map (fun e ->
            let f = e.Field

            let baseline =
                match e.Comparison with
                | Some c -> [ csvCell c.ReferenceDate; string c.LRMaxDifference; string c.TGMaxDifference ]
                | None -> [ ""; ""; "" ]

            String.concat
                ","
                ([
                    f.Acquisition.MeasurementDate
                    csvCell f.MachineName
                    csvCell f.BeamLabel
                    csvCell f.Applicator.Name
                    csvCell f.Acquisition.ProtocolId
                    string f.Acquisition.DepthMm
                    csvCell f.Acquisition.ReferenceSource
                    string f.Acquisition.UnexposedRed
                    csvCell f.Acquisition.CalibrationId
                    f.AlgorithmVersion
                    string f.DoseCalibrated
                    string f.Format.BitsPerChannel
                    string f.Format.ChannelCount
                    string f.Format.EffectiveDpiX
                    string f.Format.EffectiveDpiY
                    csvCell f.Format.ScaleSource
                    csvCell (String.concat "; " f.Format.LegacyReasons)
                 ]
                 @ ([
                     f.LR.HomogeneityPercent
                     f.TG.HomogeneityPercent
                     f.LR.DiameterMm
                     f.TG.DiameterMm
                     f.LR.FlatnessPercent
                     f.TG.FlatnessPercent
                     f.LR.SymmetryPercent
                     f.TG.SymmetryPercent
                     f.LR.LeftPenumbraMm
                     f.LR.RightPenumbraMm
                     f.TG.LeftPenumbraMm
                     f.TG.RightPenumbraMm
                    ]
                    |> List.map string)
                 @ baseline))

    downloadCsv "kvqa-metrics.csv" (String.concat "\n" (Array.append [| header |] rows))

/// Exports the complete sampled profiles for one irradiation.
let exportProfiles (field: FieldResult) =
    let lines =
        Array.append
            (field.LR.Profile |> Array.map (fun p -> $"LR,{p.PositionMm},{p.Percent}"))
            (field.TG.Profile |> Array.map (fun p -> $"TG,{p.PositionMm},{p.Percent}"))

    downloadCsv
        ($"kvqa-{field.Id}-profiles.csv")
        (String.concat "\n" (Array.append [| "axis,position_mm,normalized_percent" |] lines))

/// Renders the selected nominal applicator, central 80% region and the two profile axes.
let filmView
    (draft: Draft)
    (apps: Applicator array)
    (selections: FieldSelection array)
    active
    editable
    referenceMode
    message
    dispatch
    =
    /// Draws a physical circular field in the original possibly anisotropic pixel grid.
    let ellipse x y rx ry color dashed =
        let dash = if dashed then "stroke-dasharray='8 6'" else ""
        $"<ellipse cx='{svgNum x}' cy='{svgNum y}' rx='{svgNum rx}' ry='{svgNum ry}' stroke='{color}' stroke-width='2' vector-effect='non-scaling-stroke' fill='none' {dash}/>"

    /// Draws the horizontal and vertical profile axes.
    let lines x y rx ry =
        $"<path d='M {svgNum (x - rx)} {svgNum y} H {svgNum (x + rx)} M {svgNum x} {svgNum (y - ry)} V {svgNum (y + ry)}' stroke='#4fd1ff' stroke-width='1.5' vector-effect='non-scaling-stroke' fill='none'/>"

    let overlays =
        [|
            match draft.Acquisition.ReferenceRegion with
            | Some(x, y) when
                referenceMode
                && draft.Acquisition.ReferenceSource = "Unexposed region in measurement TIFF"
                ->
                let rx, ry = 1.0 / draft.MmPerPixelX, 1.0 / draft.MmPerPixelY

                yield
                    $"<rect x='{svgNum (x - rx)}' y='{svgNum (y - ry)}' width='{svgNum (2.0 * rx)}' height='{svgNum (2.0 * ry)}' stroke='#f5ff7e' stroke-width='2' vector-effect='non-scaling-stroke' fill='none'/>"
            | _ -> ()
            if not referenceMode then
                for selection in selections do
                    match apps |> Array.tryFind (fun a -> a.Id = selection.ApplicatorId) with
                    | None -> ()
                    | Some a ->
                        let rx, ry =
                            a.DiameterMm / 2.0 / draft.MmPerPixelX, a.DiameterMm / 2.0 / draft.MmPerPixelY

                        let color =
                            if active = selection.ApplicatorId then
                                "#36f1bf"
                            else
                                "#e1fbff"

                        yield ellipse selection.X selection.Y rx ry color false

                        if active = selection.ApplicatorId then
                            yield ellipse selection.X selection.Y (0.8 * rx) (0.8 * ry) color true
                            yield lines selection.X selection.Y rx ry
        |]
        |> String.concat ""

    let markup =
        $"<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 {draft.Width} {draft.Height}'><image href='{draft.Preview}' width='{draft.Width}' height='{draft.Height}'/>{overlays}</svg>"

    Html.div [
        prop.className ((if editable then "film interactive" else "film") + invalidClass message)
        prop.custom ("aria-invalid", message <> "")
        prop.dangerouslySetInnerHTML markup
        if editable then
            prop.onClick (fun e ->
                let xy = clickPoint e draft.Width draft.Height

                if referenceMode then
                    dispatch (SetReference(false, xy[0], xy[1]))
                elif active <> "" then
                    dispatch (RefineCenter(active, xy[0], xy[1])))
    ]

/// Draws a central profile with threshold guides, region shading and optional baseline.
let profileChart (label: string) nominal (profile: ProfilePoint array) (reference: ProfilePoint array option) =
    let all = Array.append profile (reference |> Option.defaultValue [||])
    let xmin = all |> Array.minBy (fun p -> p.PositionMm) |> (fun p -> p.PositionMm)
    let xmax = all |> Array.maxBy (fun p -> p.PositionMm) |> (fun p -> p.PositionMm)

    let ymax =
        max 115.0 (all |> Array.map (fun p -> p.Percent) |> Array.max |> (fun n -> n * 1.05))

    let xp x =
        48.0 + (x - xmin) / (xmax - xmin) * 490.0

    let yp y = 208.0 - y / ymax * 184.0

    let poly points color dash =
        let coords =
            points
            |> Array.map (fun (p: ProfilePoint) -> svgNum (xp p.PositionMm) + "," + svgNum (yp p.Percent))
            |> String.concat " "

        $"<polyline points='{coords}' stroke='{color}' stroke-width='2.2' fill='none' {dash}/>"

    let guides =
        [|
            for y in [ 0; 20; 50; 80; 100 ] do
                yield
                    $"<path d='M48 {svgNum (yp (float y))}H538' stroke='#cbd5e1' stroke-dasharray='3 4'/><text x='39' y='{svgNum (yp (float y) + 4.0)}' text-anchor='end'>{y}</text>"
            for x in [ -nominal / 2.0; 0.0; nominal / 2.0 ] do
                yield $"<text x='{svgNum (xp x)}' y='226' text-anchor='middle'>{fmt x}</text>"
        |]
        |> String.concat ""

    let refLine =
        reference
        |> Option.map (fun p -> poly p "#a46319" "stroke-dasharray='7 5'")
        |> Option.defaultValue ""

    let line = poly profile "#006f83" ""

    let markup =
        $"<svg viewBox='0 0 560 250' xmlns='http://www.w3.org/2000/svg' font-size='10' fill='#46586c'><rect x='{svgNum (xp (-nominal * 0.4))}' y='24' width='{svgNum (xp (nominal * 0.4) - xp (-nominal * 0.4))}' height='184' fill='#dff4ef'/>{guides}<path d='M48 24V208H538' stroke='#687e93' fill='none'/>{refLine}{line}<text x='290' y='244' text-anchor='middle'>Position (mm)</text><text x='8' y='15'>%%</text></svg>"

    Html.div [
        prop.className "chart"
        prop.children [
            Html.h3 label
            Html.div [ prop.className "profile-plot"; prop.dangerouslySetInnerHTML markup ]
        ]
    ]

/// Reserves the exact profile chart area while a calculation is unavailable or running.
let emptyProfileChart (label: string) (message: string) =
    Html.div [
        prop.className "chart"
        prop.children [
            Html.h3 label
            Html.div [ prop.className "profile-plot empty-plot"; prop.text message ]
        ]
    ]

/// Returns a provisional result status without presenting screening as clinical compliance.
let status applicable passes =
    if not applicable then "SCREENING", "neutral"
    elif passes then "WITHIN LIMIT", "ok"
    else "OUTSIDE LIMIT", "bad"

/// Renders an individual metric row.
let metric (title: string) (lr: string) (tg: string) (tolerance: string) applicable passes =
    let label, cls = status applicable passes

    Html.tr [
        Html.td title
        Html.td lr
        Html.td tg
        Html.td tolerance
        Html.td [
            prop.children [ Html.span [ prop.className ("pill " + cls); prop.text label ] ]
        ]
    ]

/// Presents guideline-related metrics first, then optional descriptors.
let resultTable (e: Evaluation) =
    let f = e.Field
    let lr, tg = f.LR, f.TG

    let uniform =
        Policy.canGradeUniformity f && f.Acquisition.AnodeCathodeAxis <> "Unknown"

    let size = Policy.canGradeFieldSize f
    let h = Policy.homogeneityLimitPercent
    let d = Policy.fieldSizeLimitMm
    let pp = Policy.constancyLimitPercentagePoints

    Html.div [
        Html.h3 "MPPG 18.a-related checks"
        Html.p [
            prop.className "muted"
            prop.text (
                if f.MppgAnnualProfile then
                    "Minimum annual profile combination (lowest kVp and largest registered applicator for this beam)."
                else
                    "Additional profile combination; annual field-size check still applies."
            )
        ]
        Html.table [
            Html.thead [
                Html.tr [
                    for name in [ "Metric"; "LR"; "TG"; "Limit"; "Assessment" ] do
                        Html.th name
                ]
            ]
            Html.tbody [
                metric
                    "Uniformity (central 80%)"
                    (fmt lr.HomogeneityPercent + " %")
                    (fmt tg.HomogeneityPercent + " %")
                    "≤ 10%"
                    uniform
                    (max lr.HomogeneityPercent tg.HomogeneityPercent <= h)
                metric
                    "Field diameter at 50%"
                    (fmt lr.DiameterMm + " mm")
                    (fmt tg.DiameterMm + " mm")
                    "± 2 mm"
                    size
                    (max (abs (lr.DiameterMm - f.Applicator.DiameterMm)) (abs (tg.DiameterMm - f.Applicator.DiameterMm))
                     <= d)
                match e.Comparison with
                | Some c ->
                    metric
                        "Baseline profile constancy"
                        (fmt c.LRMaxDifference + " pp")
                        (fmt c.TGMaxDifference + " pp")
                        "≤ 5 pp"
                        (uniform && not c.ReferenceLegacy)
                        (max c.LRMaxDifference c.TGMaxDifference <= pp)
                | None ->
                    Html.tr [
                        Html.td "Baseline profile constancy"
                        Html.td "—"
                        Html.td "—"
                        Html.td "≤ 5 pp"
                        Html.td [ prop.className "muted"; prop.text e.ComparisonNote ]
                    ]
            ]
        ]
        Html.h3 "Supplementary metrics"
        Html.table [
            Html.thead [ Html.tr [ Html.th "Metric"; Html.th "LR"; Html.th "TG" ] ]
            Html.tbody [
                Html.tr [
                    Html.td "Flatness (%)"
                    Html.td (fmt lr.FlatnessPercent)
                    Html.td (fmt tg.FlatnessPercent)
                ]
                Html.tr [
                    Html.td "Symmetry (pp)"
                    Html.td (fmt lr.SymmetryPercent)
                    Html.td (fmt tg.SymmetryPercent)
                ]
                Html.tr [
                    Html.td "20–80% penumbra, negative / positive (mm)"
                    Html.td (fmt lr.LeftPenumbraMm + " / " + fmt lr.RightPenumbraMm)
                    Html.td (fmt tg.LeftPenumbraMm + " / " + fmt tg.RightPenumbraMm)
                ]
            ]
        ]
    ]