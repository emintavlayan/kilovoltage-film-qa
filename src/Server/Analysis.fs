module Analysis

open System
open Shared
open FsToolkit.ErrorHandling
open FilmImage

/// Checks that calibration is either absent or strictly monotone and zero-anchored.
let validateCalibration (points: CalibrationPoint array) =
    if points.Length = 0 then
        Ok()
    else
        result {
            do!
                Result.requireTrue
                    "Calibration needs at least two finite, increasing points beginning at (0,0)."
                    (points.Length >= 2
                     && points[0].NetOd = 0.0
                     && points[0].DoseGy = 0.0
                     && Array.forall
                         (fun (p: CalibrationPoint) -> Double.IsFinite p.NetOd && Double.IsFinite p.DoseGy)
                         points)

            do!
                Result.requireTrue
                    "Calibration points must strictly increase in optical density and dose."
                    (points
                     |> Array.pairwise
                     |> Array.forall (fun (a, b) -> a.NetOd < b.NetOd && a.DoseGy < b.DoseGy))
        }

/// Converts net optical density to calibrated dose without extrapolation.
let response (points: CalibrationPoint array) od =
    if not (Double.IsFinite od) then
        nan
    elif od <= 0.0 then
        0.0
    elif points.Length = 0 then
        od
    else
        match
            points
            |> Array.pairwise
            |> Array.tryFind (fun (a, b) -> od >= a.NetOd && od <= b.NetOd)
        with
        | Some(a, b) -> a.DoseGy + (od - a.NetOd) * (b.DoseGy - a.DoseGy) / (b.NetOd - a.NetOd)
        | None -> nan

/// Finds the first outward threshold crossing with linear interpolation.
let crossing (threshold: float) (outward: ProfilePoint array) =
    outward
    |> Array.pairwise
    |> Array.tryPick (fun (a, b) ->
        if a.Percent >= threshold && b.Percent < threshold then
            Some(
                a.PositionMm
                + (threshold - a.Percent) * (b.PositionMm - a.PositionMm)
                  / (b.Percent - a.Percent)
            )
        else
            None)

/// Computes normalized profile metrics from both sides of the reviewed center.
let metrics diameter (profile: ProfilePoint array) : Result<AxisMetrics, string> = result {
    do!
        Result.requireTrue
            "Profile must include an odd number of finite samples."
            (profile.Length >= 3
             && profile.Length % 2 = 1
             && Array.forall (fun p -> Double.IsFinite p.Percent) profile)

    let middle = profile.Length / 2

    do!
        Result.requireTrue
            "Profile does not cover the full central 80% region."
            (profile[0].PositionMm <= -diameter * Policy.centralFraction / 2.0 + 1e-8
             && profile[profile.Length - 1].PositionMm
                >= diameter * Policy.centralFraction / 2.0 - 1e-8)

    let left = profile[..middle] |> Array.rev
    let right = profile[middle..]

    let threshold side value =
        crossing value side
        |> Result.requireSome (
            "Missing "
            + string value
            + "% crossing; field may be cropped or incorrectly centered."
        )

    let! l50 = threshold left 50.0
    let! r50 = threshold right 50.0
    let! l20 = threshold left 20.0
    let! r20 = threshold right 20.0
    let! l80 = threshold left 80.0
    let! r80 = threshold right 80.0
    do! Result.requireTrue "Inconsistent edge crossings." (l20 <= l50 && l50 <= l80 && r80 <= r50 && r50 <= r20)

    do!
        Result.requireTrue
            "Profile rises above 50% again beyond a field edge; check adjacent fields and center."
            (left |> Array.forall (fun p -> p.PositionMm >= l50 || p.Percent < 50.0))

    do!
        Result.requireTrue
            "Profile rises above 50% again beyond a field edge; check adjacent fields and center."
            (right |> Array.forall (fun p -> p.PositionMm <= r50 || p.Percent < 50.0))

    let central =
        profile
        |> Array.filter (fun p -> abs p.PositionMm <= diameter * Policy.centralFraction / 2.0 + 1e-8)

    let maxDose = central |> Array.maxBy (fun p -> p.Percent) |> (fun p -> p.Percent)
    let minDose = central |> Array.minBy (fun p -> p.Percent) |> (fun p -> p.Percent)

    let symmetry =
        [|
            for i in 0..middle do
                let r, l = profile[middle + i], profile[middle - i]

                if r.PositionMm <= diameter * Policy.centralFraction / 2.0 + 1e-8 then
                    yield abs (r.Percent - l.Percent)
        |]
        |> Array.max

    return {
        Profile = profile
        HomogeneityPercent = central |> Array.map (fun p -> abs (p.Percent - 100.0)) |> Array.max
        DiameterMm = r50 - l50
        FlatnessPercent = 100.0 * (maxDose - minDose) / (maxDose + minDose)
        SymmetryPercent = symmetry
        LeftPenumbraMm = l80 - l20
        RightPenumbraMm = r20 - r80
    }
}

/// Extracts a fixed 0.1 mm grid with a 1 mm wide averaging strip.
let profile (image: Image) (acq: Acquisition) (field: FieldSelection) diameter horizontal =
    let count = int (ceil (diameter * 0.72 / 0.1))

    let strip =
        max 1 (int (ceil (0.5 / (if horizontal then image.MmPerPixelY else image.MmPerPixelX))))

    let values = [|
        for i in -count .. count do
            let pos = float i * 0.1

            let mean =
                [|
                    for j in -strip .. strip do
                        let perpendicular = 0.5 * float j / float strip

                        let x, y =
                            if horizontal then
                                field.X + pos / image.MmPerPixelX, field.Y + perpendicular / image.MmPerPixelY
                            else
                                field.X + perpendicular / image.MmPerPixelX, field.Y + pos / image.MmPerPixelY

                        yield sample image x y |> netOd acq.UnexposedRed |> response acq.Calibration
                |]
                |> Array.average

            yield pos, mean
    |]

    let center = snd values[count]

    result {
        do!
            Result.requireTrue
                "Invalid center response. Check the center, reference and calibration."
                (Double.IsFinite center && center > 0.0)

        // Old scans may end just beyond the field rather than at the full requested profile length.
        // Keep only contiguous finite samples on both sides; metrics still require every edge crossing.
        let mutable extent = 0

        while extent < count
              && Double.IsFinite(snd values[count - extent - 1])
              && Double.IsFinite(snd values[count + extent + 1]) do
            extent <- extent + 1

        let points =
            values[count - extent .. count + extent]
            |> Array.map (fun (pos, v) -> {
                PositionMm = pos
                Percent = 100.0 * v / center
            })

        let! measured = metrics diameter points
        return center, measured
    }

/// Analyzes both scanner axes at the explicitly reviewed field center.
let analyze image (acq: Acquisition) (selection: FieldSelection) (applicator: Applicator) = result {
    do!
        Result.requireTrue
            "Invalid center coordinates."
            (Double.IsFinite selection.X
             && Double.IsFinite selection.Y
             && selection.X > 0.0
             && selection.Y > 0.0
             && selection.X < float image.Width
             && selection.Y < float image.Height)

    let! centerLR, lr = profile image acq selection applicator.DiameterMm true
    let! centerTG, tg = profile image acq selection applicator.DiameterMm false
    return (centerLR + centerTG) / 2.0, lr, tg
}

/// Computes the maximum absolute difference in central normalized profile values.
let difference diameter (current: ProfilePoint array) (reference: ProfilePoint array) =
    let central points =
        points
        |> Array.filter (fun p -> abs p.PositionMm <= Policy.centralFraction * diameter / 2.0 + 1e-8)

    let current, reference = central current, central reference

    if
        current.Length = 0
        || current.Length <> reference.Length
        || Array.exists2 (fun a b -> abs (a.PositionMm - b.PositionMm) > 1e-8) current reference
    then
        None
    else
        Array.map2 (fun a b -> abs (a.Percent - b.Percent)) current reference
        |> Array.max
        |> Some