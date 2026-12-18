module CircleRefinement

open System
open Shared
open FilmImage

/// Represents a circle in physical millimetres, independent of pixel aspect ratio.
type private Circle = { X: float; Y: float; Radius: float }

/// Represents one possible outward film-contrast edge on a radial ray.
type private Edge = {
    X: float
    Y: float
    Contrast: float
    Ray: int
}

let private rayCount = 64

/// Measures the Euclidean distance in the physical image plane.
let private distance x y x' y' =
    sqrt ((x - x') ** 2.0 + (y - y') ** 2.0)

/// Measures an edge's distance from a fitted circumference.
let private residual (circle: Circle) (edge: Edge) =
    abs (distance circle.X circle.Y edge.X edge.Y - circle.Radius)

/// Fits a free-radius circle to edge points by centred least squares.
let private fit (points: Edge array) =
    if points.Length < 3 then
        None
    else
        let mx = points |> Array.averageBy (fun p -> p.X)
        let my = points |> Array.averageBy (fun p -> p.Y)
        let xy = points |> Array.map (fun p -> p.X - mx, p.Y - my)
        let xx = xy |> Array.sumBy (fun (x, _) -> x * x)
        let yy = xy |> Array.sumBy (fun (_, y) -> y * y)
        let xySum = xy |> Array.sumBy (fun (x, y) -> x * y)
        let bx = xy |> Array.sumBy (fun (x, y) -> x * (x * x + y * y) / 2.0)
        let by = xy |> Array.sumBy (fun (x, y) -> y * (x * x + y * y) / 2.0)
        let determinant = xx * yy - xySum * xySum

        if determinant <= 1e-8 then
            None
        else
            let x = (bx * yy - by * xySum) / determinant + mx
            let y = (by * xx - bx * xySum) / determinant + my
            let radius = points |> Array.averageBy (fun p -> distance x y p.X p.Y)
            Some { X = x; Y = y; Radius = radius }

/// Grows rays from a seed and finds outward red-channel transitions near the expected circumference.
let private radialEdges (image: Image) (circle: Circle) searchWidth =
    let step = max 0.18 (0.5 * min image.MmPerPixelX image.MmPerPixelY)
    let halfWindow = max 0.7 (1.5 * max image.MmPerPixelX image.MmPerPixelY)
    let lower = max halfWindow (circle.Radius - searchWidth)
    let upper = circle.Radius + searchWidth

    [|
        for ray in 0 .. rayCount - 1 do
            let angle = 2.0 * Math.PI * float ray / float rayCount
            let dx, dy = cos angle, sin angle

            /// Samples source red intensity at physical distance along one ray.
            let red r =
                FilmImage.sample
                    image
                    ((circle.X + r * dx) / image.MmPerPixelX)
                    ((circle.Y + r * dy) / image.MmPerPixelY)

            let sampleRadii = [| lower..step..upper |]

            let gradients =
                sampleRadii
                |> Array.map (fun r ->
                    let inside, outside = red (r - halfWindow), red (r + halfWindow)

                    if
                        Double.IsFinite inside
                        && Double.IsFinite outside
                        && inside > 0.0
                        && outside > inside
                    then
                        log10 (outside / inside)
                    else
                        0.0)

            let peaks =
                [|
                    for i in 1 .. gradients.Length - 2 do
                        let strength = gradients[i]

                        if
                            strength >= 0.018
                            && strength >= gradients[i - 1]
                            && strength >= gradients[i + 1]
                        then
                            // Use the entire local gradient lobe, not an arbitrary sample on a flat gradient plateau.
                            let mutable left, right = i, i
                            let bound = max 1 (int (ceil (3.0 / step)))

                            while left > max 0 (i - bound) && gradients[left - 1] >= 0.6 * strength do
                                left <- left - 1

                            while right < min (gradients.Length - 1) (i + bound)
                                  && gradients[right + 1] >= 0.6 * strength do
                                right <- right + 1

                            let weights = gradients[left..right]

                            let radius =
                                (Array.zip sampleRadii[left..right] weights |> Array.sumBy (fun (r, w) -> r * w))
                                / Array.sum weights

                            let score = strength / (1.0 + 1.5 * abs (radius - circle.Radius) / circle.Radius)
                            yield score, radius, strength
                |]
                |> Array.sortByDescending (fun (score, _, _) -> score)
                |> Array.fold
                    (fun (selected: (float * float * float) list) edge ->
                        let _, radius, _ = edge

                        if
                            selected.Length >= 3
                            || selected |> List.exists (fun (_, r, _) -> abs (r - radius) < max 1.2 halfWindow)
                        then
                            selected
                        else
                            edge :: selected)
                    []
                |> List.toArray

            yield
                peaks
                |> Array.map (fun (_, r, contrast) -> {
                    X = circle.X + dx * r
                    Y = circle.Y + dy * r
                    Contrast = contrast
                    Ray = ray
                })
    |]

/// Selects at most one consistent edge per ray for a proposed physical circle.
let private inliers tolerance circle (rays: Edge array array) =
    rays
    |> Array.choose (fun edges ->
        edges
        |> Array.sortBy (residual circle)
        |> Array.tryHead
        |> Option.filter (fun point -> residual circle point <= tolerance))

/// Checks angular support in each quadrant rather than accepting a short fitted arc.
let private supported (points: Edge array) =
    points.Length >= 44
    && [| 0..3 |]
       |> Array.forall (fun q ->
           points |> Array.filter (fun p -> p.Ray / (rayCount / 4) = q) |> Array.length
           >= 8)

/// Refines an approximate interior click into a free-radius contrast-edge circle.
let refine (image: Image) nominalDiameter seedX seedY : Result<Candidate, string> =
    let radius = nominalDiameter / 2.0

    let seed = {
        X = seedX * image.MmPerPixelX
        Y = seedY * image.MmPerPixelY
        Radius = radius
    }

    let failure =
        Error "No consistent circular edge found. Click nearer the center of the dark field."

    if
        not (Double.IsFinite seedX && Double.IsFinite seedY && Double.IsFinite radius)
        || radius <= 0.0
        || seedX < 0.0
        || seedY < 0.0
        || seedX >= float image.Width
        || seedY >= float image.Height
    then
        failure
    else
        let pixel = max image.MmPerPixelX image.MmPerPixelY
        let tolerance = max (max 0.65 (1.6 * pixel)) (0.035 * radius)
        let rays = radialEdges image seed (0.48 * radius)

        /// Limits search displacement and scale without imposing the nominal radius on the fit.
        let plausible (c: Circle) =
            c.Radius >= 0.76 * radius
            && c.Radius <= 1.24 * radius
            && distance seed.X seed.Y c.X c.Y <= 0.45 * radius
            && c.X > 0.0
            && c.Y > 0.0
            && c.X < float image.Width * image.MmPerPixelX
            && c.Y < float image.Height * image.MmPerPixelY
        // Deterministic three-ray consensus: wide angular spacing rejects short arcs and markings.
        let hypotheses = [|
            for ray in 0..2 .. rayCount - 1 do
                for a in rays[ray] do
                    for b in rays[(ray + 21) % rayCount] do
                        for c in rays[(ray + 42) % rayCount] do
                            match fit [| a; b; c |] with
                            | Some fitted when plausible fitted -> yield fitted
                            | _ -> ()
        |]

        let best =
            hypotheses
            |> Array.choose (fun circle ->
                let points = inliers tolerance circle rays

                if supported points then
                    let meanResidual = points |> Array.averageBy (residual circle)
                    let meanContrast = points |> Array.averageBy (fun p -> p.Contrast)
                    // Prefer complete, coherent and high-contrast boundaries near the named scale.
                    let score =
                        float points.Length
                        - 4.0 * meanResidual / tolerance
                        - 12.0 * abs (circle.Radius - radius) / radius
                        + 8.0 * min 0.3 meanContrast

                    Some(score, points)
                else
                    None)
            |> Array.sortByDescending fst
            |> Array.tryHead

        match best |> Option.bind (snd >> fit) with
        | None -> failure
        | Some first ->
            // Re-grow around the fitted centre to improve angular sampling and reject isolated peaks.
            /// Repeats radial sampling and fitting around the estimated center.
            let rec improve iterations circle =
                if iterations = 0 then
                    Some circle
                else
                    let rays = radialEdges image circle (max (2.5 * tolerance) (0.18 * radius))
                    let points = inliers tolerance circle rays

                    if supported points then
                        match fit points with
                        | Some fitted when plausible fitted -> improve (iterations - 1) fitted
                        | _ -> None
                    else
                        None

            match improve 2 first with
            | None -> failure
            | Some circle ->
                let points =
                    radialEdges image circle (max (2.5 * tolerance) (0.18 * radius))
                    |> inliers tolerance circle

                if not (supported points && plausible circle) then
                    failure
                else
                    let rms = sqrt (points |> Array.averageBy (fun p -> (residual circle p) ** 2.0))

                    if rms > max (max 0.5 (1.2 * pixel)) (0.028 * radius) then
                        failure
                    else
                        Ok {
                            X = circle.X / image.MmPerPixelX
                            Y = circle.Y / image.MmPerPixelY
                            DiameterMm = 2.0 * circle.Radius
                            Circularity = float points.Length / float rayCount
                            FitResidualMm = rms
                        }