module Client.Tests

open Xunit

/// Checks optional dose calibration parsing.
[<Fact>]
let ``Blank calibration means screening`` () =
    match ClientState.calibration "" with
    | Ok points -> Assert.Empty points
    | Error e -> failwith e

/// Checks multiple calibration point rows.
[<Fact>]
let ``Calibration rows parse into dose and optical density`` () =
    match ClientState.calibration "0, 0\n0.1, 1\n0.2, 2" with
    | Ok points ->
        Assert.Equal(3, points.Length)
        Assert.Equal(0.1, points[1].NetOd)
        Assert.Equal(1.0, points[1].DoseGy)
    | Error e -> failwith e

/// Rejects invalid calibration values before API calls.
[<Fact>]
let ``Malformed calibration is rejected`` () =
    match ClientState.calibration "0, x" with
    | Error _ -> ()
    | Ok _ -> failwith "Invalid calibration accepted"

/// Creates valid editable acquisition metadata without a browser dependency.
let private validImport: ClientState.ImportForm = {
    MachineId = "m"
    BeamId = "b"
    Date = "2024-12-23"
    Operator = "physicist"
    Depth = "0"
    AtFsd = true
    Protocol = "annual"
    Reference = ""
    DpiOverride = ""
    CalibrationId = ""
    CalibrationText = ""
    Threshold = "0.05"
    Orientation = "LR"
    Notes = ""
}

/// Ensures invalid depth, DPI and empty operator are attributed to their own field.
[<Fact>]
let ``Acquisition validation is field-specific and clears when corrected`` () =
    let errors =
        ClientState.validateImport "2026-12-18" {
            validImport with
                Depth = "-3"
                DpiOverride = "0"
                Operator = ""
        }

    Assert.Equal(3, errors.Count)
    Assert.True(errors.ContainsKey ClientState.ImportDepth)
    Assert.True(errors.ContainsKey ClientState.ImportDpi)
    Assert.True(errors.ContainsKey ClientState.ImportOperator)
    Assert.Empty(ClientState.validateImport "2026-12-18" validImport)

/// Ensures duplicate applicators and invalid energy have different validation targets.
[<Fact>]
let ``Catalog validation identifies the exact invalid inputs`` () =
    let errors =
        ClientState.validateCatalog {
            MachineId = ""
            Name = "XStrahl100"
            Kvp = "999"
            Filter = "F2"
            Diameters = "20,20"
        }

    Assert.Equal(2, errors.Count)
    Assert.True(errors.ContainsKey ClientState.CatalogEnergy)
    Assert.True(errors.ContainsKey ClientState.CatalogDiameters)