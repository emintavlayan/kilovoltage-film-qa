namespace Shared

open System
open System.Text.RegularExpressions

/// Interprets the filename conventions used by individually scanned historical films.
module HistoricalNaming =
    /// Identifies a TIFF by either historical or current extension.
    let isTiff (name: string) =
        name.EndsWith(".tif", StringComparison.OrdinalIgnoreCase)
        || name.EndsWith(".tiff", StringComparison.OrdinalIgnoreCase)

    /// Identifies a dedicated unirradiated film by its filename prefix.
    let isBlank (name: string) =
        isTiff name
        && Regex.IsMatch(name, @"^(empty|blank|unirradiated|unexposed)(?:[\s_\-0-9.]|$)", RegexOptions.IgnoreCase)

    /// Extracts nominal energy and diameter from names such as 50kV_2cm016.tif.
    let tryMeasurement (name: string) =
        let m =
            Regex.Match(name, @"^(\d+)\s*kVp?[ _-]+(\d+(?:\.\d+)?)\s*(cm|mm)[ _-]*\d*\.tiff?$", RegexOptions.IgnoreCase)

        if m.Success then
            match Int32.TryParse m.Groups[1].Value, Double.TryParse m.Groups[2].Value with
            | (true, kvp), (true, diameter) ->
                Some(
                    kvp,
                    diameter
                    * (if m.Groups[3].Value.ToLowerInvariant() = "cm" then
                           10.0
                       else
                           1.0)
                )
            | _ -> None
        else
            None

    /// Resolves an individually named field against the selected machine, without guessing between filters.
    let resolve (machine: Machine) (name: string) =
        match tryMeasurement name with
        | None -> Error("Unrecognized measurement filename: " + name)
        | Some(kvp, diameter) ->
            let matches = [|
                for beam in machine.Beams do
                    if beam.Kvp = kvp then
                        for app in beam.Applicators do
                            if abs (app.DiameterMm - diameter) < 0.001 then
                                yield beam, app
            |]

            match matches with
            | [| beam, app |] -> Ok(beam, app)
            | _ -> Error("No unique configured energy and applicator for " + name)