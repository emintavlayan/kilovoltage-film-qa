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