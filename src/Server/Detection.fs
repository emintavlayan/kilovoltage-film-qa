module Detection

open System
open System.Collections.Generic
open Shared
open FilmImage

/// Finds above-threshold connected regions on a coarse physical grid.
let candidates (image: Image) (acquisition: Acquisition) =
    let step = max 1 (int (round (0.25 / min image.MmPerPixelX image.MmPerPixelY)))
    let width, height = image.Width / step, image.Height / step

    let mask =
        Array.init (width * height) (fun i ->
            let x, y = i % width * step, i / width * step
            let od = netOd acquisition.UnexposedRed (float image.Red[y * image.Width + x])
            Double.IsFinite od && od >= acquisition.DetectionNetOd)

    let original = Array.copy mask
    let queue = Queue<int>()
    let components = ResizeArray<Candidate>()

    for i in 0 .. mask.Length - 1 do
        if mask[i] then
            mask[i] <- false
            queue.Enqueue i
            let mutable count, minX, minY, maxX, maxY = 0, width, height, 0, 0
            let edge = ResizeArray<float * float>()

            while queue.Count > 0 do
                let p = queue.Dequeue()
                let x, y = p % width, p / width
                count <- count + 1
                minX <- min minX x
                minY <- min minY y
                maxX <- max maxX x
                maxY <- max maxY y
                let neighbors = [ x - 1, y; x + 1, y; x, y - 1; x, y + 1 ]

                if
                    neighbors
                    |> List.exists (fun (nx, ny) ->
                        nx < 0 || nx >= width || ny < 0 || ny >= height || not original[ny * width + nx])
                then
                    edge.Add(float x * float step * image.MmPerPixelX, float y * float step * image.MmPerPixelY)

                for nx, ny in neighbors do
                    if nx >= 0 && nx < width && ny >= 0 && ny < height then
                        let j = ny * width + nx

                        if mask[j] then
                            mask[j] <- false
                            queue.Enqueue j

            let dx = float (maxX - minX + 1) * float step * image.MmPerPixelX
            let dy = float (maxY - minY + 1) * float step * image.MmPerPixelY
            let area = float count * float (step * step) * image.MmPerPixelX * image.MmPerPixelY
            let diameter = 2.0 * sqrt (area / Math.PI)
            let shape = min dx dy / max dx dy
            let occupancy = area / (dx * dy)

            if
                diameter >= 8.0
                && shape >= 0.55
                && occupancy >= 0.45
                && occupancy <= 0.93
                && minX > 0
                && minY > 0
                && maxX < width - 1
                && maxY < height - 1
            then
                let mx = edge |> Seq.averageBy fst
                let my = edge |> Seq.averageBy snd
                let points = edge |> Seq.map (fun (x, y) -> x - mx, y - my) |> Seq.toArray
                let sxx = points |> Array.sumBy (fun (x, _) -> x * x)
                let syy = points |> Array.sumBy (fun (_, y) -> y * y)
                let sxy = points |> Array.sumBy (fun (x, y) -> x * y)
                let bx = points |> Array.sumBy (fun (x, y) -> x * (x * x + y * y) / 2.0)
                let by = points |> Array.sumBy (fun (x, y) -> y * (x * x + y * y) / 2.0)
                let determinant = sxx * syy - sxy * sxy

                if determinant > 1e-8 then
                    let cx = (bx * syy - by * sxy) / determinant
                    let cy = (by * sxx - bx * sxy) / determinant

                    let radii =
                        points
                        |> Array.map (fun (x, y) -> sqrt ((x - cx) * (x - cx) + (y - cy) * (y - cy)))

                    let radius = Array.average radii

                    let residual =
                        sqrt (radii |> Array.averageBy (fun r -> (r - radius) * (r - radius)))

                    components.Add {
                        X = (mx + cx) / image.MmPerPixelX
                        Y = (my + cy) / image.MmPerPixelY
                        DiameterMm = 2.0 * radius
                        Circularity = shape
                        FitResidualMm = residual
                    }

    components
    |> Seq.sortByDescending (fun c -> c.DiameterMm)
    |> Seq.truncate 40
    |> Seq.toArray

/// Matches the closest physical diameter first, without reusing a candidate or applicator.
let propose (applicators: Applicator array) (candidates: Candidate array) =
    let mutable assigned = Set.empty
    let mutable used = Set.empty

    [|
        for app in applicators do
            for index, candidate in Array.indexed candidates do
                let error = abs (candidate.DiameterMm - app.DiameterMm)

                if error <= 0.35 * app.DiameterMm then
                    yield error, index, app, candidate
    |]
    |> Array.sortBy (fun (error, _, _, candidate) -> error, candidate.FitResidualMm)
    |> Array.choose (fun (_, index, app, candidate) ->
        if Set.contains app.Id assigned || Set.contains index used then
            None
        else
            assigned <- Set.add app.Id assigned
            used <- Set.add index used

            Some {
                ApplicatorId = app.Id
                X = candidate.X
                Y = candidate.Y
            })

/// Finds geometry-only candidates before a dosimetric reference has been selected.
let geometricCandidates (image: Image) (acq: Acquisition) (apps: Applicator array) =
    // Sample the central image, excluding hard saturation; several percentiles accommodate film margins.
    let step = max 1 (int (sqrt (float image.Red.Length / 20000.0)))

    let values =
        [|
            for y in image.Height / 10 .. step .. image.Height * 9 / 10 do
                for x in image.Width / 10 .. step .. image.Width * 9 / 10 do
                    let v = image.Red[y * image.Width + x]

                    if v > 0us && v < 65535us then
                        yield float v
        |]
        |> Array.sort

    if values.Length = 0 then
        [||]
    else
        let referenceLevels =
            [| 0.5; 0.65; 0.8; 0.9 |]
            |> Array.map (fun q -> values[int (q * float (values.Length - 1))])
            |> Array.distinct

        let candidates =
            [|
                for level in referenceLevels do
                    yield! candidates image { acq with UnexposedRed = level }
            |]
            |> Array.filter (fun c ->
                c.Circularity >= 0.8
                && c.FitResidualMm <= 0.055 * c.DiameterMm
                && apps
                   |> Array.exists (fun a -> abs (c.DiameterMm - a.DiameterMm) <= 0.35 * a.DiameterMm))
            |> Array.sortBy (fun c ->
                (apps |> Array.map (fun a -> abs (c.DiameterMm - a.DiameterMm)) |> Array.min)
                + 2.0 * c.FitResidualMm)
        // Different thresholds can describe the same physical exposure; retain only the best fit.
        candidates
        |> Array.fold
            (fun (selected: Candidate list) c ->
                let overlaps =
                    selected
                    |> List.exists (fun a ->
                        let dx = (a.X - c.X) * image.MmPerPixelX
                        let dy = (a.Y - c.Y) * image.MmPerPixelY
                        sqrt (dx * dx + dy * dy) < 0.3 * min a.DiameterMm c.DiameterMm)

                if overlaps then selected else c :: selected)
            []
        |> List.rev
        |> List.toArray

/// Refines coarse seed locations using local contrast edges, never displaying coarse thresholds as measured geometry.
let refinedCandidates (image: Image) (acq: Acquisition) (apps: Applicator array) =
    if apps.Length = 0 then
        [||]
    else
        let coarse = geometricCandidates image acq apps

        let fromReference =
            if acq.UnexposedRed > 0.0 then
                candidates image acq
            else
                [||]

        let seeds = Array.append coarse fromReference

        let fitted = [|
            for app in apps do
                let appropriate =
                    seeds
                    |> Array.filter (fun seed -> abs (seed.DiameterMm - app.DiameterMm) <= 0.55 * app.DiameterMm)
                    |> Array.sortBy (fun seed -> abs (seed.DiameterMm - app.DiameterMm) + seed.FitResidualMm)
                    |> Array.truncate 12

                if apps.Length = 1 then
                    // Individually scanned films are often approximately centred in the TIFF.
                    match
                        CircleRefinement.refine
                            image
                            app.DiameterMm
                            (float image.Width / 2.0)
                            (float image.Height / 2.0)
                    with
                    | Ok c -> yield c
                    | Error _ -> ()

                for seed in appropriate do
                    match CircleRefinement.refine image app.DiameterMm seed.X seed.Y with
                    | Ok c -> yield c
                    | Error _ -> ()
        |]

        fitted
        |> Array.sortBy (fun c ->
            (apps |> Array.map (fun a -> abs (c.DiameterMm - a.DiameterMm)) |> Array.min)
            + 2.0 * c.FitResidualMm
            + 3.0 * (1.0 - c.Circularity))
        |> Array.fold
            (fun (selected: Candidate list) candidate ->
                if
                    selected
                    |> List.exists (fun prior ->
                        let dx = (prior.X - candidate.X) * image.MmPerPixelX
                        let dy = (prior.Y - candidate.Y) * image.MmPerPixelY
                        sqrt (dx * dx + dy * dy) < 0.45 * min prior.DiameterMm candidate.DiameterMm)
                then
                    selected
                else
                    candidate :: selected)
            []
        |> List.rev
        |> List.toArray