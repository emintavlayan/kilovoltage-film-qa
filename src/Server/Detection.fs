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

/// Proposes one unique candidate per applicator by approximate threshold diameter.
let propose (applicators: Applicator array) (candidates: Candidate array) =
    let mutable available = candidates |> Array.toList

    applicators
    |> Array.sortByDescending (fun a -> a.DiameterMm)
    |> Array.choose (fun a ->
        match available |> List.sortBy (fun c -> abs (c.DiameterMm - a.DiameterMm)) with
        | candidate :: _ when abs (candidate.DiameterMm - a.DiameterMm) <= 0.35 * a.DiameterMm ->
            available <- available |> List.filter ((<>) candidate)

            Some {
                ApplicatorId = a.Id
                X = candidate.X
                Y = candidate.Y
            }
        | _ -> None)